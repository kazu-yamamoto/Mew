;;; texinfmt-fix.el --- work around texinfmt problems  -*- lexical-binding: t -*-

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

;; Info-tagify writes character positions, but the standalone info
;; reader takes them as byte offsets.  Rewrite them as bytes.
(advice-add 'Info-tagify :after
            (lambda (&rest _)
              (save-excursion
                (goto-char (point-max))
                (when (search-backward "\nTag table:\n" nil t)
                  (while (re-search-forward "\177\\([0-9]+\\)$" nil t)
                    (replace-match
                     (number-to-string
                      (position-bytes (string-to-number (match-string 1))))
                     t t nil 1))))))

;;; texinfmt-fix.el ends here
