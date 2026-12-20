;;; texinfmt-fix.el --- keep list items apart in texinfmt  -*- lexical-binding: t -*-

;; Since Emacs 28, texinfmt fills its item marker lines (starting
;; with \b) together with the item text, which joins list items.
;; Treat the marker lines as paragraph separators.
(add-hook 'texinfo-mode-hook
          (lambda ()
            (setq-local fill-paragraph-function nil)
            (setq-local paragraph-separate
                        (concat "\b.*$\\|" paragraph-separate))
            (setq-local paragraph-start
                        (concat "\b.*$\\|" paragraph-start))))

;;; texinfmt-fix.el ends here
