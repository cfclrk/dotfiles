;;; init.el -- My emacs setup  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;; Copied directly from https://github.com/progfolio/elpaca
(load (expand-file-name "init-elpaca.el" user-emacs-directory))

(elpaca elpaca-use-package
  ;; Install use-package support
  (elpaca-use-package-mode)
  (setq use-package-always-ensure t)

  ;; Use SSH for cloning repos
  (setq elpaca-recipe-functions
        (lambda (recipe) '(:protocol ssh))))

(elpaca-wait)

;;; Editor General
;;  ----------------------------------------------------------------------------

;; ⌘ as Meta and ⌥ as Super on MacOS
(when (eq system-type 'darwin)
  (setq mac-command-modifier 'meta
        mac-option-modifier 'super
        mac-function-modifier 'hyper))

;; Take focus when launched from a terminal (e.g. as emacsclient's
;; ALTERNATE_EDITOR)
(when (eq window-system 'ns)
  (add-hook 'window-setup-hook
            (lambda () (select-frame-set-input-focus (selected-frame)))))

(tool-bar-mode -1)
(blink-cursor-mode -1)
(global-auto-revert-mode t)
(scroll-bar-mode -1)
(global-hl-line-mode 1)

;; Keep customizations outside of init.el
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(add-hook 'elpaca-after-init-hook
          (lambda () (load custom-file 'noerror)))

(setq inhibit-splash-screen t ;; Do not show the welcome page
      make-backup-files nil)  ;; Do not save ~ backup files

;; Set the default font to Roboto Mono
(set-face-attribute 'default nil
                    :family "Roboto Mono"
                    :weight 'normal
                    :height 140)

;;; Packages/Modes
;;  ----------------------------------------------------------------------------

;;; init.el ends here
