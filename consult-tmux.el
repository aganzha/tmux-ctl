;;; consult-tmux.el --- Connect to tmux sessions from Emacs via vterm -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Aleksey Ganzha

;; Author: Aleksey Ganzha <aganzha@yandex.ru>
;; URL https://github.com/aganzha/consult-tmux
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.2") (vterm "0.0.1"))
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
;; Provides `consult-tmux', which lists active tmux sessions in the
;; minibuffer (plain `completing-read' -- works with vertico, selectrum
;; or the default completion UI) and attaches to the chosen one in a
;; dedicated vterm buffer.  Reuses an existing buffer if the session
;; is already attached.
;;
;; Also provides `consult-tmux-new-session' which creates a new
;; *detached* tmux session -- it lives independently of Emacs and can
;; be reattached later (e.g. via `consult-tmux' or plain `tmux attach').

;;; Code:

(defgroup consult-tmux nil
  "Connect to tmux sessions via consult."
  :group 'convenience)

(defcustom consult-tmux-terminal 'vterm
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
  :group 'consult-tmux)

(defcustom consult-tmux-buffer-prefix "-*-vterm-tmux-"
  "Prefix for terminal buffers created by `consult-tmux'.
Full buffer name is PREFIX + session name + \" tmux:...\" + \"-*-\".
This must be a unique prefix (leading and closing \"-*-\" markers are
added by `consult-tmux--buffer-name'), and it must not collide
with regular file-visiting buffers."
  :type 'string
  :group 'consult-tmux)

(defcustom consult-tmux-prompt "tmux window: "
  "Minibuffer prompt."
  :type 'string
  :group 'consult-tmux)

(defcustom consult-tmux-category 'consult-tmux
  "Completion category for `consult-tmux' candidates.
Used by marginalia and embark to dispatch annotators/actions."
  :type 'symbol
  :group 'consult-tmux)

(defcustom consult-tmux-last-line-width 80
  "Max width of the last-line column in `consult-tmux' candidates."
  :type 'integer
  :group 'consult-tmux)

(defun consult-tmux--last-line (session)
  "Return the last non-empty line of output in SESSION, truncated."
  (let* ((out (shell-command-to-string
               (format "tmux capture-pane -p -t %s 2>/dev/null" session)))
         (line (or (car (last (split-string out "\n" t))) "")))
    (if (> (length line) consult-tmux-last-line-width)
        (concat (substring line 0 (- consult-tmux-last-line-width 3)) "...")
      line)))


(defcustom consult-tmux-format "#{session_name}:#{window_index}:#{window_name}:#{pane_current_path}"
  "Format for: tmux -F format for list-windows.")

(defvar consult-tmux--alist nil
  "Alist of (display-string . (target . window-name)).")

(defun consult-tmux--make-candidate (line)
  "Return structure suitable to further operation:
\(display-string . (session:window . window-name)
by extrating from LINE"
 (when (string-match "^\\([^:]*\\):\\([0-9]+\\):\\([^:]*\\):\\(.*\\)$" line)
   (let* ((session (match-string 1 line))
          (winidx  (match-string 2 line))
          (wname   (match-string 3 line))
          (path    (match-string 4 line))
          (target  (format "%s:%s" session winidx))
          (last    (consult-tmux--last-line target))
          (display (format "%-8s  %-30s  %s"
                           wname path last)))
     (cons (propertize display 'consult-tmux--target target) (cons target wname))))
 )

(defun consult-tmux--windows ()
  "Return an alist of (display-string . tmux-target) for all tmux windows."
  (let ((output (shell-command-to-string
                 "tmux list-windows -a -F '#{session_name}:#{window_index}:#{window_name}:#{pane_current_path}' 2>/dev/null")))
    (when (string-empty-p output)
      (error "No tmux server running or no windows found"))
    (delq nil
          (mapcar
           #'consult-tmux--make-candidate
           (split-string output "\n" t)))))

(defun consult-tmux--buffer-name (tmux-window)
  "Compose buffer name from WINDOW-NAME."
  (format "-*-%s%s tmux:%s-*-" consult-tmux-buffer-prefix (cdr tmux-window) (car tmux-window)))

(defun consult-tmux--create-terminal (bufname)
  "Create the configured terminal (`consult-tmux-terminal') as BUFNAME."
  (cond
   ((eq consult-tmux-terminal 'vterm)
    (let ((vterm-buffer-name bufname))
      (vterm bufname)))
   (t
    ;; eat and similar commands create their buffer themselves
    (funcall consult-tmux-terminal)
    (rename-buffer bufname t))))

(defun consult-tmux--send-string (bufname str)
  "Send STR as keystrokes into the terminal buffer BUFNAME."
  (with-current-buffer bufname
    (cond
     ((eq consult-tmux-terminal 'vterm)
      (vterm-send-string str))
     ((fboundp 'eat-term-send-string)
      (goto-char (point-max))
      (eat-term-send-string (eat-term-process) str))
     (t
      (error "Don't know how to send keystrokes to %s" consult-tmux-terminal)))))

(defun consult-tmux--attach (tmux-window)
  "Attach to TMUX-WINDOW in a dedicated terminal buffer."
  (let* ((bufname (consult-tmux--buffer-name tmux-window))
         (buf     (get-buffer bufname)))
    (if (and buf (buffer-live-p buf))
        (switch-to-buffer buf)
      (consult-tmux--create-terminal bufname)
      ;; terminals need a moment to start the shell before they can
      ;; receive input; sending immediately loses the command
      (run-at-time
       0.5 nil
       (lambda ()
         (when (buffer-live-p (get-buffer bufname))
           (consult-tmux--send-string
            bufname
            (format "tmux attach -t %s\n" (car tmux-window)))))))))

(defvar consult-tmux--last-preview nil
  "Buffer name currently shown by the preview, or nil.")

(defun consult-tmux--preview-display ()
  "Display the vterm buffer of the current minibuffer candidate, if it exists.
Runs from `post-command-hook' while `consult-tmux' is active."
  (when (minibufferp (current-buffer))
    (let* ((entry (assoc (minibuffer-contents) consult-tmux--alist))
           (bufname (and entry (consult-tmux--buffer-name (cdr entry)))))
      (when (and bufname (get-buffer bufname)
                 (not (equal bufname consult-tmux--last-preview)))
        (setq consult-tmux--last-preview bufname)
        (display-buffer bufname)))))

(defun consult-tmux--teardown-preview ()
  "Remove the preview hook from the minibuffer."
  (remove-hook 'post-command-hook #'consult-tmux--preview-display t))

(defun consult-tmux--setup-preview ()
  "Install the preview hooks in the minibuffer."
  (setq consult-tmux--last-preview nil)
  (add-hook 'post-command-hook #'consult-tmux--preview-display nil t)
  (add-hook 'minibuffer-exit-hook #'consult-tmux--teardown-preview nil t))

(defun consult-tmux--completion-table (cands)
  "Return a completion table for candidate strings CANDS
with completion category `consult-tmux-category'."
  (lambda (str pred action)
    (if (eq action 'metadata)
        `(metadata (category . ,consult-tmux-category))
      (complete-with-action action cands str pred))))

;;;###autoload
(defun consult-tmux-new-session (&optional _target detach)
  "Create a new tmux session and immediately attach to it in vterm.

The session is created detached with =tmux new-session -d= -- it
lives independently of Emacs and survives Emacs exiting -- and is
then attached in a dedicated vterm buffer.  With non-nil prefix
arg DETACH, do NOT attach: just create the session.
_TARGET accepts the embark candidate (ignored): the command is
also usable as an embark action on `consult-tmux' candidates."
  (interactive "P")
  (consult-tmux--new-session (not detach)))

(defun consult-tmux--new-session (&optional do-attach)
  "Create a new detached tmux session; DO-ATTACH non-nil attaches to it."
  ;; NOTE: when fired as an embark action, embark runs the command right
  ;; after its own minibuffer setup with a pre-filled minibuffer and a
  ;; post-command-hook; a prompt opened in that state gets killed
  ;; instantly by that hook and returns the leftover text (the embark
  ;; target).  So instead of prompting, always schedule at top level.
  (run-at-time 0 nil #'consult-tmux--new-session-at-top do-attach))

(defun consult-tmux--new-session-at-top (&optional do-attach)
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
    ;; buffer names (`consult-tmux--buffer-name') look right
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
        (consult-tmux--attach (cons target wname))))))


;;;###autoload
(defun consult-tmux ()
  "Select a tmux window and attach to it in a vterm buffer."
  (interactive)
  (let ((sessions (consult-tmux--windows)))
    (setq consult-tmux--alist sessions)
    (when-let ((choice
                (minibuffer-with-setup-hook #'consult-tmux--setup-preview
                  (completing-read
                   consult-tmux-prompt
                   (consult-tmux--completion-table (mapcar #'car sessions))
                   nil t nil
                   'consult-tmux-history))))
      (when-let ((entry (assoc choice sessions)))
        (consult-tmux--attach (cdr entry))))))


(defvar consult-tmux-map
  (let ((map (make-sparse-keymap)))
    (define-key map "r" #'consult-tmux-rename-window)
    (define-key map "n" #'consult-tmux-new-session)
    (define-key map "k" #'consult-tmux-kill-session)
    map)
  "Keymap for `consult-tmux' embark actions.")


(defun consult-tmux-kill-session (target)
  "Kill the tmux session of the window TARGET (embark action).

TARGET is the display string of a `consult-tmux' candidate; the
session is extracted from its tmux target 'session:window'.
Asks for confirmation first, then refreshes the candidate list."
  (interactive "sSession to kill: ")
  (let* ((entry (or (assoc target consult-tmux--alist)
                    (user-error "No such tmux window: %s" target)))
         (session (car (split-string (car (cdr entry)) ":" t)))
         (wname (cdr (cdr entry))))
    (when (yes-or-no-p (format "Kill tmux session %s (window %s)? " session wname))
      (shell-command
       (format "tmux kill-session -t %s"
               (shell-quote-argument session)))
      (run-at-time 0 nil #'consult-tmux))))


(defun consult-tmux-rename-window (target)
  "Rename the tmux window TARGET, then refresh the candidate list.

TARGET is the display string of the tmux window candidate, as
selected in the minibuffer."
  (interactive "sWindow to rename: ")
  (let* ((entry (or (assoc target consult-tmux--alist)
                    (user-error "No such tmux window: %s" target)))
         (new (read-string (format "New name for %s: " target)))
         (tgt (car (cdr entry))))
    (shell-command
     (format "tmux rename-window -t %s %s"
             (shell-quote-argument tgt)
             (shell-quote-argument new)))
    (run-at-time 0 nil #'consult-tmux)))


(with-eval-after-load 'embark
  (add-to-list 'embark-keymap-alist
               (cons consult-tmux-category 'consult-tmux-map)))

(provide 'consult-tmux)
;;; consult-tmux.el ends here
