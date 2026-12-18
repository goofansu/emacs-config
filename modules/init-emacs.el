;;; init-emacs.el -*- lexical-binding: t; -*-

;; Better defaults
(require 'init-better-defaults)

;; Visualization
(require 'init-ui)
(require 'init-ux)

;; Interaction
(require 'init-minibuffer)
(require 'init-completion)
(require 'init-modeline)

;; Operation
(require 'init-movement-utils)
(require 'init-editing-utils)

(provide 'init-emacs)
