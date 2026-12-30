;; -*- lexical-binding: t; -*-

(defun my-jump-dwim ()
  "In insert mode, activate completions, otherwise jump to char timer"
  (interactive)
  (if (eq evil-state 'insert)
      (completion-at-point)
    (avy-goto-char-timer)))

