;;; init-rust.el -*- lexical-binding: t; -*-

(use-package rust-ts-mode
  :ensure nil
  :mode ("\\.rs\\'" . rust-ts-mode))

(provide 'init-rust)
