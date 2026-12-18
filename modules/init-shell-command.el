;;; init-shell-command.el -*- lexical-binding: t; -*-

(use-package dwim-shell-command
  :pin melpa
  :bind
  (([remap shell-command] . dwim-shell-command)
   :map dired-mode-map
   ([remap dired-do-async-shell-command] . dwim-shell-command)
   ([remap dired-do-shell-command] . dwim-shell-command)
   ([remap dired-smart-shell-command] . dwim-shell-command)))

(provide 'init-shell-command)
