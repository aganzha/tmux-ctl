;;; tmux-ctl.el --- Connect to tmux sessions from Emacs via vterm -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Aleksey Ganzha

;; Author: Aleksey Ganzha <aganzha@yandex.ru>
;; URL https://github.com/aganzha/tmux-ctl
;; Version: 0.1.3
;; Package-Requires: ((emacs "30.2"))
;; Keywords: convenience, processes, tmux

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;; Keywords: convenience, processes, tmux

;;; Commentary:
;; Provides `tmux-ctl', which lists active tmux sessions in the
;; minibuffer (plain `completing-read' -- works with vertico, selectrum
;; or the default completion UI) and attaches to the chosen one in a
;; dedicated vterm buffer.  Reuses an existing buffer if the session
;; is already attached.
;;
;; Also provides `tmux-ctl-new-session' which creates a new
;; *detached* tmux session -- it lives independently of Emacs and can
;; be reattached later (e.g. via `tmux-ctl' or plain `tmux attach').

;;; Code:

(declare-function eat-term-process "eat" (term))
(declare-function eat-term-send-string "eat" (term string))
(declare-function vterm "vterm" (&optional buffer-name))
(declare-function vterm-send-string "vterm" (string &optional paste-p))

(defvar embark-keymap-alist)

(defgroup tmux-ctl nil
  "Control tmux sessions from Emacs."
  :group 'convenience)

(defcustom tmux-ctl-terminal 'vterm
  "Terminal emulator command used to attach to tmux sessions.

Must be a symbol naming an interactive Emacs command which, when
called in the current buffer, opens a terminal there and whose
buffers accept `vterm-send-string'-style functions.  The default
is `vterm'.  Alternatives: `eat', or any wrapper you wrote around
e.g. eat/eshell -- as long as it starts a terminal in the current
buffer and can receive keystrokes via the same API."
  :type '(choice (const :tag "vterm" vterm)
                 (const :tag "eat" eat)
                 (function :tag "Custom command"))
  :group 'tmux-ctl)

(defcustom tmux-ctl-buffer-prefix "-*-vterm-tmux-"
  "Prefix for terminal buffers created by `tmux-ctl'.
Full buffer name is PREFIX + session name + \" tmux:...\" + \"-*-\".
This must be a unique prefix (leading and closing \"-*-\" markers are
added by `tmux-ctl--buffer-name'), and it must not collide
with regular file-visiting buffers."
  :type 'string
  :group 'tmux-ctl)

(defcustom tmux-ctl-prompt "tmux window: "
  "Minibuffer prompt."
  :type 'string
  :group 'tmux-ctl)

(defcustom tmux-ctl-category 'tmux-ctl
  "Completion category for `tmux-ctl' candidates.
Used by marginalia and embark to dispatch annotators/actions."
  :type 'symbol
  :group 'tmux-ctl)

(defcustom tmux-ctl-last-line-width 80
  "Max width of the last-line column in `tmux-ctl' candidates."
  :type 'integer
  :group 'tmux-ctl)

(defun tmux-ctl--last-line (session)
  "Return the last non-empty line of output in SESSION, truncated."
  (let* ((out (shell-command-to-string
               (format "tmux capture-pane -p -t %s 2>/dev/null" session)))
         (line (or (car (last (split-string out "\n" t))) "")))
    (if (> (length line) tmux-ctl-last-line-width)
        (concat (substring line 0 (- tmux-ctl-last-line-width 3)) "...")
      line)))


(defcustom tmux-ctl-format "#{session_name}:#{window_index}:#{window_name}:#{pane_current_path}"
  "Format for: tmux -F format for list-windows."
  :type 'string
  :group 'tmux-ctl)

(defvar tmux-ctl--alist nil
  "Alist of (display-string . (target . window-name)).")

(defun tmux-ctl--make-candidate (line)
  "Return structure suitable to further operation:
\(display-string . (session:window . window-name)
by extrating from LINE"
 (when (string-match "^\\([^:]*\\):\\([0-9]+\\):\\([^:]*\\):\\(.*\\)$" line)
   (let* ((session (match-string 1 line))
          (winidx  (match-string 2 line))
          (wname   (match-string 3 line))
          (path    (match-string 4 line))
          (target  (format "%s:%s" session winidx))
          (last    (tmux-ctl--last-line target))
          (display (format "%-8s  %-30s  %s"
                           wname path last)))
     (cons (propertize display 'tmux-ctl--target target) (cons target wname))))
 )

(defun tmux-ctl--windows ()
  "Return an alist of (display-string . tmux-target) for all tmux windows."
  (let ((output (shell-command-to-string
                 "tmux list-windows -a -F '#{session_name}:#{window_index}:#{window_name}:#{pane_current_path}' 2>/dev/null")))
    (when (string-empty-p output)
      (error "No tmux server running or no windows found"))
    (delq nil
          (mapcar
           #'tmux-ctl--make-candidate
           (split-string output "\n" t)))))

(defun tmux-ctl--buffer-name (tmux-window)
  "Compose buffer name from WINDOW-NAME."
  (format "-*-%s%s tmux:%s-*-" tmux-ctl-buffer-prefix (cdr tmux-window) (car tmux-window)))

(defun tmux-ctl--create-terminal (bufname)
  "Create the configured terminal (`tmux-ctl-terminal') as BUFNAME."
  (cond
   ((eq tmux-ctl-terminal 'vterm)
    (let ((vterm-buffer-name bufname))
      (vterm bufname)))
   (t
    ;; eat and similar commands create their buffer themselves
    (funcall tmux-ctl-terminal)
    (rename-buffer bufname t))))

(defun tmux-ctl--send-string (bufname str)
  "Send STR as keystrokes into the terminal buffer BUFNAME."
  (with-current-buffer bufname
    (cond
     ((eq tmux-ctl-terminal 'vterm)
      (vterm-send-string str))
     ((fboundp 'eat-term-send-string)
      (goto-char (point-max))
      (eat-term-send-string (eat-term-process) str))
     (t
      (error "Don't know how to send keystrokes to %s" tmux-ctl-terminal)))))

(defun tmux-ctl--attach (tmux-window)
  "Attach to TMUX-WINDOW in a dedicated terminal buffer."
  (let* ((bufname (tmux-ctl--buffer-name tmux-window))
         (buf     (get-buffer bufname)))
    (if (and buf (buffer-live-p buf))
        (switch-to-buffer buf)
      (tmux-ctl--create-terminal bufname)
      ;; terminals need a moment to start the shell before they can
      ;; receive input; sending immediately loses the command
      (run-at-time
       0.5 nil
       (lambda ()
         (when (buffer-live-p (get-buffer bufname))
           (tmux-ctl--send-string
            bufname
            (format "tmux attach -t %s\n" (car tmux-window)))))))))

(defvar tmux-ctl--last-preview nil
  "Buffer name currently shown by the preview, or nil.")

(defun tmux-ctl--preview-display ()
  "Display the terminal buffer of the current minibuffer candidate, if it exists.
Runs from `post-command-hook' while `tmux-ctl' is active."
  (when (minibufferp (current-buffer))
    (let* ((entry (assoc (minibuffer-contents) tmux-ctl--alist))
           (bufname (and entry (tmux-ctl--buffer-name (cdr entry)))))
      (when (and bufname (get-buffer bufname)
                 (not (equal bufname tmux-ctl--last-preview)))
        (setq tmux-ctl--last-preview bufname)
        (display-buffer bufname)))))

(defun tmux-ctl--teardown-preview ()
  "Remove the preview hook from the minibuffer."
  (remove-hook 'post-command-hook #'tmux-ctl--preview-display t))

(defun tmux-ctl--setup-preview ()
  "Install the preview hooks in the minibuffer."
  (setq tmux-ctl--last-preview nil)
  (add-hook 'post-command-hook #'tmux-ctl--preview-display nil t)
  (add-hook 'minibuffer-exit-hook #'tmux-ctl--teardown-preview nil t))

(defun tmux-ctl--completion-table (cands)
  "Return a completion table for candidate strings CANDS
with completion category `tmux-ctl-category'."
  (lambda (str pred action)
    (if (eq action 'metadata)
        `(metadata (category . ,tmux-ctl-category))
      (complete-with-action action cands str pred))))

;;;###autoload
(defun tmux-ctl-new-session (&optional _target detach)
  "Create a new tmux session and immediately attach to it in a terminal.

The session is created detached with =tmux new-session -d= -- it
lives independently of Emacs and survives Emacs exiting -- and is
then attached in a dedicated terminal buffer.  With non-nil prefix
arg DETACH, do NOT attach: just create the session.
_TARGET accepts the embark candidate (ignored): the command is
also usable as an embark action on `tmux-ctl' candidates."
  (interactive "P")
  (tmux-ctl--new-session (not detach)))

(defun tmux-ctl--new-session (&optional do-attach)
  "Create a new detached tmux session; DO-ATTACH non-nil attaches to it."
  ;; NOTE: when fired as an embark action, embark runs the command right
  ;; after its own minibuffer setup with a pre-filled minibuffer and a
  ;; post-command-hook; a prompt opened in that state gets killed
  ;; instantly by that hook and returns the leftover text (the embark
  ;; target).  So instead of prompting, always schedule at top level.
  (run-at-time 0 nil #'tmux-ctl--new-session-at-top do-attach))

(defun tmux-ctl--new-session-at-top (&optional do-attach)
  "Prompt for a name and create a new tmux session, optionally attaching."
  (let* ((name (read-from-minibuffer "New tmux session name: ")))
    (setq name (string-trim name))
    (when (string-empty-p name)
      (user-error "Session name must not be empty"))
    ;; guard against junk sneaking in (e.g. a prefilled nested minibuffer):
    ;; a tmux session name must be a simple token
    (unless (string-match-p "\\`[A-Za-z0-9_.-]+\\'" name)
      (user-error "Session name must contain only letters, digits, '.', '_' or '-'. Got: %S" name))
    (when (member name (split-string
                        (shell-command-to-string
                         "tmux list-sessions -F '#{session_name}' 2>/dev/null")
                        "\n" t))
      (user-error "Session %s already exists" name))
    (shell-command
     (format "tmux new-session -d -s %s"
             (shell-quote-argument name)))
    ;; name the initial window after the session, so that window-based
    ;; buffer names (`tmux-ctl--buffer-name') look right
    (shell-command
     (format "tmux rename-window -t %s %s"
             (shell-quote-argument (concat name ":0"))
             (shell-quote-argument name)))
    (message "Created tmux session %s" name)
    ;; always attach right away -- a just-created detached session with
    ;; no client makes little sense; C-u keeps it detached instead
    (when do-attach
      (let* ((wname (string-trim
                     (shell-command-to-string
                      (format "tmux list-windows -t %s -F '#{window_name}'"
                              (shell-quote-argument name)))))
             (target (concat name ":0")))
        (tmux-ctl--attach (cons target wname))))))


;;;###autoload
(defun tmux-ctl ()
  "Select a tmux window and attach to it in a terminal buffer."
  (interactive)
  (let ((sessions (tmux-ctl--windows)))
    (setq tmux-ctl--alist sessions)
    (when-let ((choice
                (minibuffer-with-setup-hook #'tmux-ctl--setup-preview
                  (completing-read
                   tmux-ctl-prompt
                   (tmux-ctl--completion-table (mapcar #'car sessions))
                   nil t nil
                   'tmux-ctl-history))))
      (when-let ((entry (assoc choice sessions)))
        (tmux-ctl--attach (cdr entry))))))


(defvar tmux-ctl-map
  (let ((map (make-sparse-keymap)))
    (define-key map "r" #'tmux-ctl-rename-window)
    (define-key map "n" #'tmux-ctl-new-session)
    (define-key map "k" #'tmux-ctl-kill-session)
    map)
  "Keymap for `tmux-ctl' embark actions.")


(defun tmux-ctl-kill-session (target)
  "Kill the tmux session of the window TARGET (embark action).

TARGET is the display string of a `tmux-ctl' candidate; the
session is extracted from its tmux target `session:window'.
Asks for confirmation first, then refreshes the candidate list."
  (interactive "sSession to kill: ")
  (let* ((entry (or (assoc target tmux-ctl--alist)
                    (user-error "No such tmux window: %s" target)))
         (session (car (split-string (car (cdr entry)) ":" t)))
         (wname (cdr (cdr entry))))
    (when (yes-or-no-p (format "Kill tmux session %s (window %s)? " session wname))
      (shell-command
       (format "tmux kill-session -t %s"
               (shell-quote-argument session)))
      (run-at-time 0 nil #'tmux-ctl))))


(defun tmux-ctl-rename-window (target)
  "Rename the tmux window TARGET, then refresh the candidate list.

TARGET is the display string of the tmux window candidate, as
selected in the minibuffer."
  (interactive "sWindow to rename: ")
  (let* ((entry (or (assoc target tmux-ctl--alist)
                    (user-error "No such tmux window: %s" target)))
         (new (read-string (format "New name for %s: " target)))
         (tgt (car (cdr entry))))
    (shell-command
     (format "tmux rename-window -t %s %s"
             (shell-quote-argument tgt)
             (shell-quote-argument new)))
    (run-at-time 0 nil #'tmux-ctl)))


(with-eval-after-load 'embark
  (add-to-list 'embark-keymap-alist
               (cons tmux-ctl-category 'tmux-ctl-map)))

(provide 'tmux-ctl)
;;; tmux-ctl.el ends here
