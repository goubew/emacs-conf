;; -*- lexical-binding: t; -*-

(defun my-eglot-capf-setup ()
  (setq-local completion-at-point-functions
              (cons #'tempel-expand
                    (remove #'tempel-expand completion-at-point-functions))))
