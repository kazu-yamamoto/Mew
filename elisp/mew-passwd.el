;;; -*- lexical-binding: t; -*-
;;; mew-passwd.el

;; Author:  Mew developing team
;; Created: May 23, 2006

;;; Code:

(eval-when-compile
  (declare-function auth-source-delete "auth-source.el")
  (declare-function auth-source-forget+ "auth-source.el")
  (declare-function mew-debug "mew.el")
  (declare-function mew-file-get-size "mew-func.el")
  (declare-function mew-let-user-read "mew-func.el")
  (declare-function mew-make-temp-name "mew-func.el")
  (declare-function mew-timer "mew-env.el")
  (declare-function mew-timing "mew-func.el")
  (declare-function mew-warn "mew-func.el")
  (declare-function mew-which-exec "mew-func.el"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Variables
;;;

(defvar mew-prog-passwd "gpg")
(defvar mew-passwd-file ".mew-passwd.gpg")
(defvar mew-passwd-cipher "AES")
(defvar mew-passwd-repeat 3)

(defvar mew-passwd-load-args (list "-d")
  "arguments of `mew-prog-passwd' to load master password file")
(defvar mew-passwd-save-args (list "-c" "--cipher-algo" mew-passwd-cipher)
  "arguments of `mew-prog-passwd' to save master password file")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Internal variables
;;;

(defvar mew-passwd-encryption-name "GPG Encryption")
(defvar mew-passwd-decryption-name "GPG Decryption")

(defvar mew-passwd-master nil
  "This variable is basically a string of master password.
For symmetric key encryption, this is used both for encryption (saving)
and decryption (loading). However, for asymmetric key encryption, this
is used only for decryption (loading). After loading passwords,
this variable is set to t.")
(defvar mew-passwd-alist nil)
(defvar mew-passwd-timer-id nil)
(defvar mew-passwd-loading nil
  "Non-nil while the password file is loaded.
Filters of other connections run while the master password is read,
so another load could start inside this one.")
(defvar mew-passwd-agent-hack nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; External functions
;;;

(defun mew-passwd-token-p (key val)
  ;; OAuth2 tokens are hash tables, which auth-source cannot store.
  ;; They are kept in mew-passwd-alist even with auth-source.
  (or (hash-table-p val)
      (hash-table-p (nth 1 (assoc key mew-passwd-alist)))))

(defun mew-passwd-get-passwd (key)
  (cond
   ((and (mew-passwd-use-auth-source-p) (not (mew-passwd-token-p key nil)))
    (mew-passwd-auth-source-get-passwd key))
   (t (nth 1 (assoc key mew-passwd-alist)))))

(defun mew-passwd-forget-passwd (key)
  "Forget the password of KEY which the server refused.
Of an OAuth2 token, only the access token is forgotten unless it was
just obtained, so that the refresh token gets a new one next time."
  (let ((val (nth 1 (assoc key mew-passwd-alist))))
    (if (and (hash-table-p val) (not (gethash :fresh val)))
	(let ((token (copy-hash-table val)))
	  (remhash :access_token token)
	  (remhash :expire token)
	  (mew-passwd-set-passwd key token))
      (mew-passwd-set-passwd key nil))))

(defun mew-passwd-set-passwd (key val)
  (cond
   ((and (mew-passwd-use-auth-source-p) (not (mew-passwd-token-p key val)))
    (mew-passwd-auth-source-set-passwd key val))
   (t (if (assoc key mew-passwd-alist)
	  (setcar (nthcdr 1 (assoc key mew-passwd-alist)) val)
	(setq mew-passwd-alist (cons (list key val 0) mew-passwd-alist))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Functions for auth-source backend
;;;

(autoload 'auth-source-search "auth-source")

;; Declared, not required, so that the let below is a dynamic binding
;; even when this file is compiled with lexical-binding.
(defvar epg-pinentry-mode)

(defun mew-passwd-use-auth-source-p ()
  (eq mew-master-passwd-type 'auth-source))

(defun mew-passwd-auth-source-parse-key (key)
  (let ((st (split-string key "[@:]")))
    (list :user (nth 0 st)
	  :host (nth 1 st)
	  :port (nth 2 st))))

;;; XXX epg-pinentry-mode is set to 'loopback to avoid GUI pinentry
;;; window.  This might not be a recommended way but it works.
;;;
;;; XXX when the backend is an encrypted file and an wrong passphrase
;;; is provided, a password prompt will be displayed.  This may be
;;; confusing.
(defun mew-passwd-auth-source-get-passwd (key)
  (let* ((epg-pinentry-mode 'loopback)
	 (slist (mew-passwd-auth-source-parse-key key))
	 found)
    (cond
     ((member key mew-pgp-list)
      ;; Never get GnuPG passphrase.  Rely on gpg-agent for caching.
      (setq found nil))
     (t
      (condition-case nil
	  (setq found (apply #'auth-source-search (nconc slist)))
	(error
	 (setq found nil)))))
    (if found
	(let ((secret (plist-get (nth 0 found) :secret)))
	  (if (functionp secret)
	      (funcall secret)
	    secret))
      nil)))

(defun mew-passwd-auth-source-set-passwd (key val)
  (cond
   ((member key mew-pgp-list)
    ;; Never store GnuPG passphrase.  Rely on gpg-agent for caching.
    )
   (val
    ;; Authenticated successfully.
    (let* ((epg-pinentry-mode 'loopback)
	   (slist (mew-passwd-auth-source-parse-key key))
	   (entry (apply #'auth-source-search
			 (append slist (list
					:secret val :create t))))
	   (save-function (plist-get (nth 0 entry) :save-function)))
      (when (functionp save-function)
	(funcall save-function))))
   (t
    ;; Authentication failed.
    ;;
    ;; XXX: removal of the wrong password is not supported by any
    ;;      backends (i.e. auth-source-delete is noop).
    (let* ((epg-pinentry-mode 'loopback)
	   (slist (mew-passwd-auth-source-parse-key key))
	   (entry (apply #'auth-source-delete (nconc slist)))
	   (save-function (plist-get (nth 0 entry) :save-function)))
      (when (functionp save-function)
	(funcall save-function))
      (message "Wrong password is stored.  Please remove it manually.")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Functions
;;;

(defun mew-passwd-get-counter (key)
  (nth 2 (assoc key mew-passwd-alist)))

(defun mew-passwd-set-counter (key val)
  (if (assoc key mew-passwd-alist)
      (setcar (nthcdr 2 (assoc key mew-passwd-alist)) val)))

(defun mew-passwd-get-keys ()
  (mapcar 'car mew-passwd-alist))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; GPG version
;;;

(defun mew-passwd-gpg-version ()
  (when (mew-which-exec mew-prog-passwd)
    (with-temp-buffer
      (call-process mew-prog-passwd nil t nil "--version")
      (goto-char (point-min))
      (re-search-forward "(GnuPG) " nil t)
      (if (looking-at "\\([0-9]+\\)\\.\\([0-9]+\\)")
	  (list
	   (string-to-number (match-string 1))
	   (string-to-number (match-string 2)))))))

(defun mew-passwd-check-agent-hack ()
  (let ((ver (mew-passwd-gpg-version)))
    (when ver
      (let ((major (nth 0 ver))
	    (minor (nth 1 ver)))
	(cond
	 ((= major 1) nil)
	 ((= major 2) (>= minor 1))
	 (t t))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Setup and cleanup
;;;

(defun mew-passwd-setup ()
  (when (and mew-use-cached-passwd (not mew-use-master-passwd))
    (if mew-passwd-timer-id (cancel-timer mew-passwd-timer-id))
    (setq mew-passwd-timer-id
	  (mew-timer (* mew-passwd-timer-unit 60) 'mew-passwd-timer))))

(defun mew-passwd-setup-master ()
  (cond
   ((mew-passwd-use-auth-source-p)
    ;;; do nothing
    )
   (t
    (when (and (not mew-passwd-master) mew-use-master-passwd
	       (not mew-passwd-loading))
      (setq mew-passwd-agent-hack (mew-passwd-check-agent-hack))
      (let ((file (expand-file-name mew-passwd-file mew-conf-path))
	    (mew-passwd-loading t))
	(if (file-exists-p file)
	    (setq mew-passwd-alist (mew-passwd-load))
	  (mew-passwd-read-master-passwd)))
      (add-hook 'kill-emacs-hook 'mew-passwd-clean-up)))))

(defun mew-passwd-clean-up ()
  (remove-hook 'kill-emacs-hook 'mew-passwd-clean-up)
  (setq mew-passwd-master nil)
  (when (and mew-use-cached-passwd (not mew-use-master-passwd))
    (setq mew-passwd-alist nil)
    (if mew-passwd-timer-id (cancel-timer mew-passwd-timer-id))
    (setq mew-passwd-timer-id nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Timer
;;;

(defun mew-passwd-timer ()
  (let ((keys (mew-passwd-get-keys)))
    (dolist (key keys)
      (if (< (mew-passwd-get-counter key) mew-passwd-lifetime)
	  (mew-passwd-set-counter key (1+ (mew-passwd-get-counter key)))
	;; time out
	(mew-passwd-set-passwd key nil)
	(mew-passwd-set-counter key 0)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Input
;;;

(defun mew-passwd-loading-p ()
  "Non-nil if the password file is being loaded.  Tell the user then."
  (when mew-passwd-loading
    (message "The master password is being asked.  Try again later")
    t))

(defun mew-input-passwd (prompt key)
  (cond
   ((not (and key (or mew-use-cached-passwd mew-use-master-passwd)))
    (mew-read-passwd prompt))
   ;; The passwords are not there yet, and the minibuffer is in use.
   ((mew-passwd-loading-p)
    "")
   (t
    (mew-passwd-setup-master)
    (if (stringp (mew-passwd-get-passwd key))
	(progn
	  (mew-timing)
	  (if mew-passwd-reset-timer (mew-passwd-set-counter key 0))
	  (mew-passwd-get-passwd key))
      (let ((pass (mew-read-passwd prompt)))
	(mew-passwd-set-passwd key pass)
	(mew-passwd-set-counter key 0)
	(when mew-passwd-master
	  (mew-passwd-save))
	pass)))))

(defun mew-read-passwd (prompt)
  (let (;; A process filter sets inhibit-quit to t to prevent quitting.
	;; Set inhibit-quit to nil so that C-g can be used
	(inhibit-quit nil))
    (condition-case nil
	(read-passwd prompt)
      ;; If read-passwd causes an error, let's return "" so that
      ;; the password process will safely fail.
      (quit "")
      (error ""))))

(defun mew-passwd-read-passwd (prompt &optional encrypt-p)
  (if mew-passwd-master
      (progn
	(mew-timing)
	mew-passwd-master)
    (let ((pass (mew-read-passwd prompt)))
      (unless encrypt-p (setq mew-passwd-master pass))
      pass)))

(defun mew-passwd-read-master-passwd ()
  (catch 'loop
    (while t
      (let ((pass (mew-passwd-read-passwd2)))
	(when pass
	  (setq mew-passwd-master pass)
	  (throw 'loop nil))))))

(defun mew-passwd-read-passwd2 ()
  (let ((pass1 (mew-read-passwd "New master password: "))
	(pass2 (mew-read-passwd "New master password again: ")))
    (if (string= pass1 pass2)
	pass1
      nil)))

(defun mew-passwd-change ()
  "Change the master password."
  (interactive)
  (setq mew-passwd-master nil)
  (mew-passwd-read-master-passwd)
  (mew-passwd-save)
  (message "Master password changed and passwords are saved"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Load and save
;;;

(defun mew-passwd-rendezvous (pro)
  "Wait until gpg of PRO is done, whatever happens to other gpg."
  (condition-case nil
      (let ((inhibit-quit nil))
	;; JUST-THIS-ONE of accept-process-output is t in both loops:
	;; otherwise, filters of other connections could call
	;; mew-passwd-save inside another mew-passwd-save.

	;; Emacs puts off the sentinel while output of other processes
	;; is left unread, so check whether gpg is alive, too.
	(while (and (not (process-get pro 'mew-passwd-done))
		    (process-live-p pro))
	  (accept-process-output pro 0.1 nil t))
	;; the rest of the output
	(while (accept-process-output pro 0 nil t)))
    (quit nil)))

(defun mew-passwd-load ()
  (let* ((process-connection-type mew-connection-type2)
	 (file (expand-file-name mew-passwd-file mew-conf-path))
	 (tfile (mew-make-temp-name "gpg-load"))
	 (args (mew-passwd-adjust-args (append
					mew-passwd-load-args
					(list "--yes" "--output" tfile file))))
	 (N mew-passwd-repeat)
	 pwds pro)
    (unwind-protect
	(with-temp-buffer
	  (catch 'loop
	    (dotimes (_i N) ;; prevent byte-compile warning
	      (when mew-passwd-agent-hack (mew-passwd-clear-passphrase file))
	      ;; gpg writes the passwords in plain text to tfile.
	      (setq pro (with-file-modes #o600
			  (apply 'mew-start-process-lang
				 mew-passwd-decryption-name
				 (current-buffer)
				 mew-prog-passwd
				 args)))
	      (set-process-filter   pro 'mew-passwd-filter)
	      (set-process-sentinel pro 'mew-passwd-sentinel)
	      (mew-passwd-rendezvous pro)
	      (if (process-get pro 'mew-passwd-refused) (throw 'loop nil))
	      (if (file-exists-p tfile)
		  (unless mew-passwd-master
		    (setq mew-passwd-master t)) ;; load success but master password isn't cached
		(setq mew-passwd-master nil)) ;; load fail
	      (when mew-passwd-master
		(let ((coding-system-for-read 'undecided))
		  (insert-file-contents tfile))
		(condition-case nil
		    (setq pwds (read (current-buffer)))
		  (error ()))
		(throw 'loop nil)))
	    (message "Master password is wrong!")
	    (mew-let-user-read)))
      (mew-passwd-delete-file tfile))
    pwds))

(defun mew-passwd-save ()
  (let* ((process-connection-type mew-connection-type2)
	 (file (expand-file-name mew-passwd-file mew-conf-path))
	 (tfile (mew-make-temp-name "gpg-save"))
	 (args (mew-passwd-adjust-args (append
					mew-passwd-save-args
					(list "--yes" "--output" file tfile))))
	 (N mew-passwd-repeat)
	 pro)
    (if (file-exists-p file)
	(rename-file file (concat file mew-backup-suffix) 'override))
    (unwind-protect
	(with-temp-buffer
	  (pp mew-passwd-alist (current-buffer))
	  ;; The passwords in plain text until gpg has encrypted them.
	  (with-file-modes #o600
	    (write-region (point-min) (point-max) tfile nil 'no-msg))
	  (catch 'loop
	    (dotimes (_i N) ;; prevent byte-compile warning
	      (setq pro (apply
			 'mew-start-process-lang
			 mew-passwd-encryption-name
			 (current-buffer)
			 mew-prog-passwd
			 args))
	      (set-process-filter   pro 'mew-passwd-filter)
	      (set-process-sentinel pro 'mew-passwd-sentinel)
	      (mew-passwd-rendezvous pro)
	      (if (or (file-exists-p file) (process-get pro 'mew-passwd-refused))
		  (throw 'loop nil)))
	    (message "Master password is wrong! Passwords not saved")
	    (mew-let-user-read)))
      ;; There is no backup the first time; the plain text must go anyway.
      (let ((backup (concat file mew-backup-suffix)))
	(if (and (not (file-exists-p file)) (file-exists-p backup))
	    (rename-file backup file)))
      (mew-passwd-delete-file tfile))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Filter and sentinel
;;;

(defun mew-passwd-filter (process string)
  (mew-passwd-debug "passwd filter" string)
  (let* ((name (process-name process))
	 (regex (concat "^" (regexp-quote mew-passwd-encryption-name)))
	 (encrypt-p (string-match regex name)))
    (with-current-buffer (process-buffer process)
      (cond
       ((string-match "invalid passphrase" string)
	(mew-warn "Master password mismatch!")
	(setq mew-passwd-master nil))
       ;; gpg-agent is told "no-allow-loopback-pinentry": trying
       ;; again or asking for the master password again is useless.
       ((string-match "Not supported" string)
	(unless (process-get process 'mew-passwd-refused)
	  (mew-warn "GnuPG refused loopback pinentry, see mew-use-pgp-loopback-pinentry")
	  (process-put process 'mew-passwd-refused t)))
       ((and (string-match "[bB]ad \\(?:session \\)?key" string)
	     (not (process-get process 'mew-passwd-refused)))
	(mew-warn "Master password is wrong!")
	(setq mew-passwd-master nil))
       ((string-match "Enter passphrase:" string)
	(process-send-string process (mew-passwd-read-passwd (if encrypt-p "New master password: " "Master password: ") encrypt-p))
	(process-send-string process "\n"))
       ((string-match "Repeat passphrase:" string)
	(process-send-string process (mew-passwd-read-passwd "New master password again: "))
	(process-send-string process "\n"))
       ((string-match "exiting" string)
	(process-put process 'mew-passwd-done t))))))

(defun mew-passwd-sentinel (process _event)
  (process-put process 'mew-passwd-done t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Sub functions
;;;

(defun mew-passwd-delete-file (file)
  (when (file-exists-p file)
    (with-temp-buffer
      (let ((coding-system-for-write 'binary)
	    (size (mew-file-get-size file)))
	(dotimes (_i size) ;; prevent byte-compile warning
	  (insert 0))
	(write-region (point-min) (point-max) file nil 'no-msg)))
    (delete-file file)))

(defun mew-passwd-get-cache-id (file)
  (with-temp-buffer
    (apply 'call-process mew-prog-passwd nil t nil (mew-passwd-adjust-args (list "--list-packets" "--passphrase" "" file)))
    (goto-char (point-min))
    (when (re-search-forward "salt \\([^ ,]+\\)," nil t)
      (concat "S" (match-string 1)))))

(defun mew-passwd-clear-passphrase (file)
  (when (file-exists-p file)
    (let ((cache-id (mew-passwd-get-cache-id file)))
      (when cache-id
	(with-temp-buffer
	  (insert "CLEAR_PASSPHRASE " cache-id "\n")
	  (call-process-region (point-min) (point-max) "gpg-connect-agent"))))))

(defvar mew-use-pgp-loopback-pinentry) ;; mew-pgp.el

(defun mew-passwd-adjust-args (args)
  (if (and mew-passwd-agent-hack mew-use-pgp-loopback-pinentry)
      ;; password is asked just once when encrypting
      (cons "--pinentry-mode" (cons "loopback" args))
    args))

(defun mew-passwd-debug (label string)
  (when (mew-debug 'passwd-debug)
    (with-current-buffer (get-buffer-create mew-buffer-debug)
      (goto-char (point-max))
      (insert (format "\n<%s>\n%s\n" label string)))))

(provide 'mew-passwd)

;;; Copyright Notice:

;; Copyright (C) 1996-2023 Mew developing team.
;; All rights reserved.

;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions
;; are met:
;;
;; 1. Redistributions of source code must retain the above copyright
;;    notice, this list of conditions and the following disclaimer.
;; 2. Redistributions in binary form must reproduce the above copyright
;;    notice, this list of conditions and the following disclaimer in the
;;    documentation and/or other materials provided with the distribution.
;; 3. Neither the name of the team nor the names of its contributors
;;    may be used to endorse or promote products derived from this software
;;    without specific prior written permission.
;;
;; THIS SOFTWARE IS PROVIDED BY THE TEAM AND CONTRIBUTORS ``AS IS'' AND
;; ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
;; IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
;; PURPOSE ARE DISCLAIMED.  IN NO EVENT SHALL THE TEAM OR CONTRIBUTORS BE
;; LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
;; CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
;; SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR
;; BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY,
;; WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE
;; OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN
;; IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

;;; mew-passwd.el ends here
