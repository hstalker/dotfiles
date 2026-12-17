;;; hgs-core.el --- Core Emacs primitives -*- lexical-binding: t; -*-

;;; Commentary:

;; Provides fundamentals to be used across the configuration

;;; Code:

(defgroup personal nil
  "Core settings for our personal configuration."
  :prefix "hgs-"
  :group 'local
  :version "26.1")

(defconst hgs-has-dynamic-module-support
  (and (functionp 'module-load)
       (not (null module-file-suffix))))

(defconst hgs-is-mac (eq system-type 'darwin))
(defconst hgs-is-linux (eq system-type 'gnu/linux))
(defconst hgs-is-bsd
  (or hgs-is-mac
      (eq system-type 'berkeley-unix)))
(defconst hgs-is-windows
  (memq system-type
        '(cygwin windows-nt ms-dos)))

(defcustom hgs-user-directory
  (file-name-as-directory (if hgs-is-windows
                              (getenv "USERPROFILE")
                            (getenv "HOME")))
  "User's home directory (absolute path)."
  :type 'directory
  :group 'personal)

(defcustom hgs-config-directory
  (file-name-as-directory
   (or (getenv "XDG_CONFIG_HOME")
       (concat hgs-user-directory ".config")))
  "XDG directory specification's config directory."
  :type 'directory
  :group 'personal)

(defcustom hgs-emacs-config-directory
  (file-name-as-directory (concat hgs-config-directory "emacs"))
  "Emacs config directory."
  :type 'directory
  :group 'personal)

(defcustom hgs-cache-directory
  (file-name-as-directory
   (or (getenv "XDG_CACHE_HOME")
       (concat hgs-user-directory ".cache")))
  "XDG directory specification's cache directory."
  :type 'directory
  :group 'personal)

(defcustom hgs-emacs-cache-directory
  (file-name-as-directory (concat hgs-cache-directory "emacs"))
  "Emacs cache directory."
  :type 'directory
  :group 'personal)

(defcustom hgs-data-directory
  (file-name-as-directory
   (or (getenv "XDG_DATA_HOME")
       (concat hgs-user-directory ".local/share")))
  "XDG directory specification's data directory."
  :type 'directory
  :group 'personal)

(defcustom hgs-emacs-data-directory
  (file-name-as-directory (concat hgs-data-directory "emacs"))
  "Emacs data directory."
  :type 'directory
  :group 'personal)

(defcustom hgs-state-directory
  (file-name-as-directory
   (or (getenv "XDG_STATE_HOME")
       (concat hgs-user-directory ".local/state")))
  "XDG directory specification's state directory."
  :type 'directory
  :group 'personal)

(defcustom hgs-emacs-state-directory
  (file-name-as-directory (concat hgs-state-directory "emacs"))
  "Emacs state directory."
  :type 'directory
  :group 'personal)

(defcustom hgs-project-directory
  (file-name-as-directory
   (concat (file-name-as-directory hgs-user-directory) "project"))
  "Directory in which our user's projects should be found by default."
  :type 'directory
  :group 'personal)

(defcustom hgs-documents-directory
  (file-name-as-directory
   (or (getenv "XDG_DOCUMENTS_DIR")
       (concat hgs-user-directory "Documents")))
  "Directory in which our user's documents should be placed."
  :type 'directory
  :group 'personal)

(defcustom hgs-org-directory
  (file-name-as-directory
   (concat (file-name-as-directory hgs-documents-directory) "org"))
  "Directory in which our user's org files should be placed."
  :type 'directory
  :group 'personal)

(defcustom hgs-frame-customization-hook
  '()
  "Customizes the frame appearance of any Emacs.
These hook function take the frame being created as an argument."
  :type 'hook
  :group 'personal)

(defcustom hgs-frame-customization-tui-hook
  '()
  "Customizes the frame appearance of terminal Emacs.
These hook function take the frame being created as an argument."
  :type 'hook
  :group 'personal)

(defcustom hgs-frame-customization-gui-hook
  '()
  "Customizes the frame appearance of graphical Emacs.
These hook function take the frame being created as an argument."
  :type 'hook
  :group 'personal)

(defun hgs-setup-tls ()
  "Setup up TLS settings to be more secure.
Emacs is basically a giant insecure Lisp REPL. Better security
cannot hurt. Ideally this should be run before we do *anything*
else significant - especially downloading packages."
  ;; We must assume not even use-package is available

  (with-eval-after-load 'gnutls
    ;; gnutls - Built-in feature for Emacs TLS support
    (when (and (fboundp #'gnutls-available-p)
               (gnutls-available-p))
      (customize-set-variable 'gnutls-verify-error t)
      (customize-set-variable 'gnutls-min-prime-bits 3072
                              "Use a stronger min DH prime size.")
      (customize-set-variable
       'gnutls-algorithm-priority
       (concat "SECURE192:+SECURE128:-VERS-ALL"
               (when (>= libgnutls-version 30605) ":+VERS-TLS1.3")
               ":+VERS-TLS1.2")
       "Use a stronger default list of cipher algorithms.")))

  (with-eval-after-load 'tls
    ;; tls - Legacy built-in Emacs TLS support using external programs
    (customize-set-variable 'tls-checktrust t "Only accept trusted certs.")
    (customize-set-variable
     'tls-program
     '("openssl s_client -connect %h:%p -CAfile %t -min_protocol TLSv1.2 \
-verify_return_error -verify_hostname %h -nbio -ign_eof"
       "gnutls-cli -p %p --dh-bits=3072 --ocsp -x509cafile=%t --strict-tofu \
--priority='SECURE192:+SECURE128:-VERS-ALL:+VERS-TLS1.3:+VERS-TLS1.2' %h"
       ;; If all else fails...
       "gnutls-cli -p %p %h")
     "Prefer openssl, only fall back to gnutls-cli if we have no choice.")))

;; Run frame customization hooks all in one place
(defun hgs--new-frame-setup (&optional frame)
  "Configure the given `FRAME' using user-configured hooks.
Should be attached to 'after-make-frame-functions' hook."
  (let ((frame-setup-progress
         (make-progress-reporter "Configuring new frame"))
        (this-frame
         (or frame (selected-frame))))
    (with-selected-frame this-frame
      (run-hook-with-args 'hgs-frame-customization-hook this-frame)

      (if (display-graphic-p)
          (progn
            (message "Detected graphics display")
            (run-hook-with-args 'hgs-frame-customization-gui-hook this-frame))
        (progn
          (message "Detected terminal display")
          (run-hook-with-args 'hgs-frame-customization-tui-hook this-frame))))
    (progress-reporter-done frame-setup-progress)))

(defun hgs-enable-new-frame-setup ()
  "Set up hooks for 'hgs--new-frame-setup' that run for all new frames.
Frame configuration is an utter mess in Emacs, and is both poorly
understood and documented. NOTE: There is still a minor bug here
that causes the hook to be run twice upon initial frame."
  ;; Needed for configuring 2nd frame onward
  (add-hook 'after-make-frame-functions #'hgs--new-frame-setup)
  (if (daemonp)
      (when (version<= "27.0" emacs-version)
        ;; Needed for configuring initial client frame
        (add-hook 'server-after-make-frame-hook #'hgs--new-frame-setup))
    ;; Needed for configuring initial frame
    (add-hook 'window-setup-hook #'hgs--new-frame-setup)))

(provide 'hgs-core)

;; Local Variables:
;; mode: emacs-lisp
;; coding: utf-8-unix
;; fill-column: 80
;; require-final-newline: t
;; End:

;;; hgs-core.el ends here
