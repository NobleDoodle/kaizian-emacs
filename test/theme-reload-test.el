;;; theme-reload-test.el --- Theme reload tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'server)

;;; Code:

(declare-function kaizian-apply-theme "../config/kaizian")

(defconst kaizian-test-root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name)))))

(defun kaizian-test-write-colors (file background foreground)
  "Write a complete generated palette to FILE using BACKGROUND and FOREGROUND."
  (with-temp-file file
    (insert ";;; -*- lexical-binding: t -*-\n")
    (dolist (variable '(kaizian-color-accent kaizian-color-cursor
                        kaizian-color-sel-fg kaizian-color-sel-bg
                        kaizian-color-black kaizian-color-red
                        kaizian-color-green kaizian-color-yellow
                        kaizian-color-blue kaizian-color-magenta
                        kaizian-color-cyan kaizian-color-white
                        kaizian-color-bright-black kaizian-color-bright-red
                        kaizian-color-bright-green kaizian-color-bright-yellow
                        kaizian-color-bright-blue kaizian-color-bright-magenta
                        kaizian-color-bright-cyan kaizian-color-bright-white))
      (prin1 `(setq ,variable "#778899") (current-buffer))
      (insert "\n"))
    (prin1 `(setq kaizian-color-bg ,background
                  kaizian-color-fg ,foreground)
           (current-buffer))
    (insert "\n(provide 'kaizian-colors)\n")))

(ert-deftest kaizian-theme-reload-keeps-incoming-default-colors ()
  (let* ((home (make-temp-file "kaizian-emacs-test-" t))
         (process-environment (copy-sequence process-environment))
         (default-directory kaizian-test-root)
         (user-emacs-directory (expand-file-name ".config/emacs/" home))
         (state (expand-file-name ".local/state/kaizian/current/" home))
         (theme-directory (expand-file-name "theme/" state))
         (colors-file (expand-file-name "kaizian-colors.el" theme-directory))
         (theme-file (expand-file-name "themes/kaizian-theme.el"
                                       user-emacs-directory))
         (new-background "#223344")
         (new-foreground "#ddeeff")
         observed)
    (unwind-protect
        (progn
          (setenv "HOME" home)
          (make-directory theme-directory t)
          (make-directory (file-name-directory theme-file) t)
          (copy-file (expand-file-name "config/themes/kaizian-theme.el"
                                      kaizian-test-root)
                     theme-file)
          (kaizian-test-write-colors colors-file "#111111" "#eeeeee")
          (with-temp-file (expand-file-name "theme.name" state)
            (insert "first\n"))
          (cl-letf (((symbol-function 'server-running-p) (lambda () t))
                    ((symbol-function 'server-start) #'ignore)
                    ((symbol-function 'executable-find) (lambda (_name) nil)))
            (load (expand-file-name "config/kaizian.el" kaizian-test-root)
                  nil 'nomessage))
          (kaizian-test-write-colors colors-file new-background new-foreground)
          (cl-labels ((capture (theme)
                        (when (eq theme 'kaizian)
                          (setq observed
                                (list (face-attribute 'default :background nil t)
                                      (face-attribute 'default :foreground nil t)
                                      (frame-parameter nil 'background-color)
                                      (frame-parameter nil 'foreground-color))))))
            (advice-add 'disable-theme :after #'capture)
            (unwind-protect (kaizian-apply-theme)
              (advice-remove 'disable-theme #'capture)))
          (should (equal observed
                         (list new-background new-foreground
                               new-background new-foreground))))
      (delete-directory home t))))

;;; theme-reload-test.el ends here
