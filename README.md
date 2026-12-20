Simple package to create, attach and kill tmux sessions from Emacs.

Tmux sessions are displayed as completion candidates in minibuffer. 

Vertico makes it good looking.

There are embark actions to manipulate session. 

Switching to session with your favorite terminal is just pressing `enter` in that list.

```elisp
(use-package tmux-ctl
  :vc (:url "https://github.com/aganzha/tmux-ctl")
  :bind ("C-c x" . tmux-ctl)
  :custom (tmux-ctl-terminal 'vterm))
```
