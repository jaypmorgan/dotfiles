;;; -*- lexical-binding: t; -*-
(cl-defmacro morg-keysbinding (&body body)
  (dolist (k body)
    (eval `(global-set-key (kbd ,(car k)) ',(cadr k)))))

(morg-keysbinding
 ("C-]" join-line)
 ("C-o" insert-line-below)
 ("C-S-o" insert-line-above)
 ("M-o" other-window)
 ("C-c l ;" rsync-upload-current-project))

(if (eq system-type 'darwin)
    (global-set-key (kbd "M-3") '(lambda () (interactive) (insert "#"))))


;; use evil-mode (vim) for editing files
(use-package evil
  :demand t
  :ensure t
  :init
  (setq evil-undo-system 'undo-redo     ; makes C-r redo work (Emacs 28+)
        evil-disable-insert-state-bindings t ; keep Emacs Keys (C-a, C-e, C-k) in insert mode
        display-line-numbers-type 'relative)
  
  :config
   ;; only use evil in file buffers.
   (add-hook 'find-file-hook #'evil-local-mode)
   (add-hook 'find-file-hook #'display-line-numbers-mode))
