;;; stub.el --- Stub initialization -*-lexical-binding: t-*- ;; --*-no-byte-compile: t ;; *-Emacs-Lisp-*-

(let* ((home  (concat (getenv "HOME") "/"))
       (early (concat home "early-init.el"))
       (emacs (concat home ".emacs.el")))
  (load-file early)
  (load-file emacs))

(defun message--with-timestamp (format-string &rest args)
  "Add FORMAT-STRING timestamp (using ARGS) to `*Messages*' buffer."
  (when (and (>   (length  format-string) 0)
             (not (string= format-string " ")))
    (let ((deactivate-mark nil))
      (save-mark-and-excursion
        (with-current-buffer "*Messages*"
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (when (not (bolp)) (newline))
            (insert (format-time-string "[%T.%3N] " (current-time)))))))))

(advice-add 'message :before 'message--with-timestamp)

(message "Configuring from stub.el...")

;;
(enable-theme 'honeywell)

(defvar tjf:default/package-initialize nil
  "Package initialization guard.")

(unless tjf:default/package-initialize
  (setq package-archives (list
                          '("melpa"        . "https://melpa.org/packages/")
                          '("melpa-stable" . "https://stable.melpa.org/packages/")
						  '("non-gnu"      . "https://github.com/elpa-mirrors/nongnu/packages/")
						  '("elpa"         . "https://github.com/elpa-mirrors/elpa/packages/")))
  (package-initialize)
  (setq package-archive-priorities '(("elpa"         . -1)
                                     ("gnu"          . -1)
									 ("non-gnu"      . 20)
									 ("melpa-stable" . 30)
									 ("melpa"        . 40)))
  (setq tjf:default/package-initialize t))

(global-set-key [kp-multiply] 'dabbrev-expand)

(require 'gnutls)
(add-to-list 'gnutls-trustfiles "/etc/ssl/certs/ca-certificates.crt") ;; Linux/WSL

;; ================================================================================

(use-package cua-base             :ensure nil :demand)

(use-package emacs                :ensure nil
  :custom
  (buffers-menu-max-size           nil)
  (case-fold-search                t)
  (colon-double-space              nil)
  (completion-cycle-threshold      3)
  (create-lockfiles                nil)
  (cursor-type                     '(bar . 2))
  (disabled-command-function       nil)
  (echo-keystrokes                 0.25)
  (fast-but-imprecise-scrolling    t)
  (font-lock-maximum-decoration    t)
  (fill-column                     8192)
  (gnutls-min-prime-bits           nil)
  (imenu-sort-function             'imenu--sort-by-name)
  (initial-scratch-message         nil)
  (line-spacing                    0)
  (mode-require-final-newline      nil)
  (mouse-drag-copy-region          t)
  (mouse-wheel-scroll-amount       '(1 ((shift) . 5) ((meta)) ((control))))
  (mouse-yank-at-point             t)
  (scroll-bar-mode                 'right)
  (sentence-end-double-space       nil)
  (sentence-end-without-period     nil)
  (use-hard-newlines               nil)
  (tab-always-indent               'complete)
  (warning-suppress-log-types      '((files missing-lexbind-cookie)))
  (which-func-modes                '(emacs-lisp-mode c-mode c++-mode cperl-mode python-mode diff-mode))
  (x-underline-at-descent-line     t)
  :config
  (set-language-environment    'utf-8)
  (set-default-coding-systems  'utf-8)
  (set-terminal-coding-system  'utf-8)
  (set-selection-coding-system 'utf-8)
  (prefer-coding-system        'utf-8))
