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

(require 'vterm)

(defgroup consult-tmux nil
  "Connect to tmux sessions via consult."
  :group 'convenience)

(defcustom consult-tmux-buffer-prefix "*vterm-tmux-"
  "Prefix for vterm buffers created by `consult-tmux'.
Full buffer name is PREFIX + session name + \"*\"."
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

(defun consult-tmux--attach (tmux-window)
  "Attach to TMUX-WINDOW in a dedicated vterm buffer."
  (let* ((bufname (consult-tmux--buffer-name tmux-window))
         (buf     (get-buffer bufname)))
    (if (and buf (buffer-live-p buf))
        (switch-to-buffer buf)
      (let ((vterm-buffer-name bufname))
        (vterm bufname))
      (with-current-buffer bufname
        (vterm-send-string (format "tmux attach -t %s\n" (car tmux-window)))))))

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
(defun consult-tmux-new-session (&optional attach)
  "Create a new *detached* tmux session.

The session starts with =tmux new-session -d= and lives
completely independently of Emacs.  With non-nil prefix arg
ATTACH, immediately attach to it in a vterm buffer."
  (interactive "P")
  (let* ((name (read-string "New tmux session name: ")))
    (when (string-empty-p name)
      (user-error "Session name must not be empty"))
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
    (when attach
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
    map)
  "Keymap for `consult-tmux' embark actions.")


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
    (when (fboundp 'vertico-exit)
      (vertico-exit))
    (consult-tmux)))


(with-eval-after-load 'embark
  (add-to-list 'embark-keymap-alist
               (cons consult-tmux-category 'consult-tmux-map)))

(provide 'consult-tmux)
;;; consult-tmux.el ends here
