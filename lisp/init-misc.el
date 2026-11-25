;;; init-misc.el --- miscellaneous settings -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:


;; misc config - yet to be placed in separate files

;; Org-roam does not resolve symbolic links, and this option makes Emacs
;; resolve them on every find-file/save.  Measured: 0.19 ms locally vs 12 ms per
;; call on a /mnt (Windows drive) path.  Backlinks now go through org-node, so
;; leave truename resolution off and opt back in per directory if needed.
(setq find-file-visit-truename nil)

(defun my/open-init-file()
  "open init.el."
  (interactive)
  (find-file (symbol-value 'user-init-file)))

(fset 'yes-or-no-p 'y-or-n-p) ; use 'y/n' instead of 'yes/no'

(setq confirm-kill-emacs
      ;; prevent mis-operation
      (lambda (prompt) (y-or-n-p-with-timeout "Whether to quit Emacs:" 10 "y")))

;; to prevent kill and yank commands from accessing the clipboard
(setq x-select-enable-clipboard nil)






(defun my-monitor-clipboard-and-write-to-file (output-file-path x-seconds)
  "Monitor system clipboard and write new content to the specified file."
  (defun my-clipboard-monitor-task ()
    ;; The shared directory is recreated on every tick (one local stat), so
    ;; this doubles as the self-healing point for the cross-OS directory.
    (when (my--ensure-directory (file-name-directory output-file-path))
      (condition-case err
	  (let ((current-clipboard
		 (or (x-get-selection 'CLIPBOARD) "")))
	    (unless (equal current-clipboard my-clipboard-text)
	      (let ((coding-system-for-write 'utf-8))
		(with-temp-file output-file-path
		  (insert current-clipboard)))
	      ;; Mark as sent only after the write succeeded, so a failed write
	      ;; is retried on the next tick.
	      (setq my-clipboard-text current-clipboard)))
	(error
	 (my--warn-once "clipboard write failed: %s"
			(error-message-string err))))))

  (setq my-clipboard-text nil)
  (my-schedule-task-every-x-secs x-seconds 'my-clipboard-monitor-task))
;; Call the function with the desired output file path
;; (my-monitor-clipboard-and-write-to-file "c:/x-clipboard.txt" 1)

(defun my-monitor-kill-and-write-to-file (register-name output-file-path x-seconds)
  "Monitor the specified kill ring for changes and write its content to a specified file.

Example usage:
(my-monitor-kill-and-write-to-file ?0 \"c:/emacs-clipboard.txt\" 1)

Version: 2023
Updated: 2024-04-24"
  (defun my-kill-monitor-task ()
    (condition-case err
	(let ((current-contents (get-register register-name)))
	  (unless (equal current-contents my-previous-kill-contents)
	    (when (my--ensure-directory (file-name-directory output-file-path))
	      (let ((coding-system-for-write 'utf-8))
		(with-temp-file output-file-path
		  (insert current-contents)))
	      ;; Mark as sent only after the write succeeded.
	      (setq my-previous-kill-contents current-contents))))
      (error
       (my--warn-once "kill write failed: %s" (error-message-string err)))))

  (setq my-previous-kill-contents "")
  (let ((task-name (concat "my-kill-monitor-task_from-"
			   (string register-name)
			   "-to-"
			   (my-remove-file-suffix (file-name-nondirectory output-file-path)))))
    (fset (intern task-name) #'my-kill-monitor-task)
    (my-schedule-task-every-x-secs x-seconds (intern task-name))))
;; (current-kill 0)
;; (get-register ?0)
;; (my-monitor-kill-and-write-to-file ?0 "c:/emacs-clipboard.txt" 1)


(defun my-remove-file-suffix (filename)
  "Remove the file suffix from FILENAME."
  (if (string-match "\\(.*\\)\\..*" filename)
      (match-string 1 filename)
    filename))
;; (my-remove-file-suffix "abc.txt")
;; (file-name-nondirectory "/temp/abc.txt")

(defun my-monitor-file-and-copy-to-register (file-path register-name x-seconds)
  "Monitor the specified file for changes and copy its content to a specified register.

Example usage:
(my-monitor-file-and-copy-to-register \"c:/x-clipboard.txt\" ?a 1)

Updated: 2024-04-24
Updated: 2026-10-27 stat-gate the file read on mtime change to avoid a full read of the drvfs/9p file on every tick"
  (let ((previous-contents-alist ()))

    (defun my-file-monitor-task ()
      (let* ((base-filename
		(my-remove-file-suffix (file-name-nondirectory file-path)))
	      (attrs (file-attributes file-path))
	      (current-stat (cons (file-attribute-modification-time attrs)
				  (file-attribute-size attrs)))
	      (previous-entry (assoc base-filename previous-contents-alist))
	      ;; A full read of a drvfs/9p path is slow, a stat is cheap, and
	      ;; inotify is silent on the 9p mount, so poll. Gate on the
	      ;; (mtime . size) pair: one stat already yields both, and size
	      ;; covers same-mtime same-length in-place writes.
	      (changed-p (or (not previous-entry)
			     (not (equal current-stat
					 (cddr previous-entry))))))
	(when (and changed-p (file-readable-p file-path))
	  (let ((current-contents
		 (with-temp-buffer
		   (let ((coding-system-for-read 'utf-8))
		     (insert-file-contents file-path))
		   (buffer-string))))
	    (unless (equal current-contents (cadr previous-entry))
	      (set-register register-name current-contents)
	      (setq previous-contents-alist
		    (cons (cons base-filename
				(cons current-contents current-stat))
			  (delq (assoc base-filename previous-contents-alist)
				previous-contents-alist))))))))

    (let ((task-name (concat "my-file-monitor-task_from-"
			     (my-remove-file-suffix (file-name-nondirectory file-path))
			     "-to-"
			     (string register-name))))
      (fset (intern task-name) #'my-file-monitor-task)
      (my-schedule-task-every-x-secs x-seconds (intern task-name)))))
;; Example usage:
;; (my-monitor-file-and-copy-to-register "c:/x-clipboard.txt" ?a 1)
;; (my-monitor-file-and-copy-to-register "c:/emacs-clipboard.txt" ?b 1)
;; Testing:
;; (get-register ?a)
;; (get-register ?b)
;; (w32-set-clipboard-data "Your content goes here")

(defun my-monitor-file-and-copy-to-w32-clipboard (file-path x-seconds)
  "Monitor the specified file for changes and copy its content to Windows clipboard.

Example usage:
(my-monitor-file-and-copy-to-w32-clipboard \"c:/emacs-clipboard.txt\" 1)

Version: 2023
Updated: 2024-04-24
Updated: 2026-10-27 stat-gate the file read on mtime change to avoid a full read of the drvfs/9p file on every tick"
  (if *is-win*
      (let ((previous-contents-alist ()))

	(defun my-w32-file-monitor-task ()
	  (let* ((base-filename
		  (my-remove-file-suffix (file-name-nondirectory file-path)))
		 (attrs (file-attributes file-path))
		 (current-stat
		  (cons (file-attribute-modification-time attrs)
			(file-attribute-size attrs)))
		 (previous-entry (assoc base-filename previous-contents-alist))
		 ;; A full read of a drvfs/9p path is slow, a single stat is
		 ;; cheap, and inotify is silent on the 9p mount, so poll. Gate
		 ;; on the (mtime . size) pair from one stat; size covers a
		 ;; same-mtime same-length in-place rewrite.
		 (changed-p (or (not previous-entry)
				(not (equal current-stat
					     (cddr previous-entry))))))
	    (when (and changed-p (file-readable-p file-path))
	      (let ((current-contents
		     (with-temp-buffer
		       (let ((coding-system-for-read 'utf-8))
			 (insert-file-contents file-path))
		       (buffer-string))))
		(unless (equal current-contents (cadr previous-entry))
		  (w32-set-clipboard-data current-contents)
		  (setq previous-contents-alist
			(cons (cons base-filename
				    (cons current-contents current-stat))
			      (delq (assoc base-filename previous-contents-alist)
				    previous-contents-alist))))))))

	(let ((task-name (concat "my-w32-file-monitor-task_from-"
				 (my-remove-file-suffix (file-name-nondirectory file-path))
				 "-to-w32-clipboard")))
	  (fset (intern task-name) #'my-w32-file-monitor-task)
	  (my-schedule-task-every-x-secs x-seconds (intern task-name))))
    (message "Only Windows system is supported.")))

;; (my-monitor-file-and-copy-to-w32-clipboard "c:/emacs-clipboard.txt" 1)





;; via https://emacs.stackexchange.com/questions/13080/reloading-directory-local-variables
(defun my/reload-dir-locals-for-current-buffer ()
  "Reload dir locals for the current buffer"
  (interactive)
  (let ((enable-local-variables :all))
    (hack-dir-local-variables-non-file-buffer)))

(defun my/reload-dir-locals-for-all-buffer-in-this-directory ()
  "For every buffer with the same `default-directory` as the
current buffer's, reload dir-locals."
  (interactive)
  (let ((dir default-directory))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
	(when (equal default-directory dir))
	(my/reload-dir-locals-for-current-buffer)))))

(add-hook 'emacs-lisp-mode-hook
	  (defun enable-autoreload-for-dir-locals ()
	    (when (and (buffer-file-name)
		       (equal dir-locals-file
			      (file-name-nondirectory (buffer-file-name))))
	      (add-hook 'after-save-hook
			'my/reload-dir-locals-for-all-buffer-in-this-directory
			nil t))))

(defun eh-org-clean-space (text backend info)
  "Remove the space between chinese characters during exporting
to HTML files."
  ;; https://github.com/hick/emacs-chinese#%E4%B8%AD%E6%96%87%E6%96%AD%E8%A1%8C
  (when (org-export-derived-backend-p backend 'html)
    (let ((regexp "[[:multibyte:]]")
	  (string text))
      ;; Org converts line-break with space by default, remove this as this is
      ;; not necessary for chinese characters
      (setq string
	    (replace-regexp-in-string
	     (format "\\(%s\\) *\n *\\(%s\\)" regexp regexp)
	     "\\1\\2" string))
;;      ;; remove the space before the bold
;;      (setq string
;;	    (replace-regexp-in-string
;;	     (format "\\(%s\\) +\\(<\\)" regexp)
;;	     "\\1\\2" string))
;;      ;; remove the space after the bold
;;      (setq string
;;	    (replace-regexp-in-string
;;	     (format "\\(>\\) +\\(%s\\)" regexp)
;;	     "\\1\\2" string))
      string))
  )
(with-eval-after-load 'ox
  (add-to-list 'org-export-filter-paragraph-functions 'eh-org-clean-space)
  )












(provide 'init-misc)

;; Local Variables:
;; coding: utf-8
;; End:
;;; init-misc.el ends here
