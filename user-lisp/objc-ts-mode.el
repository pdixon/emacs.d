;;; objc-ts-mode.el --- tree-sitter support for Objective C -*- lexical-binding: t -*-

;; Copyright (C) since 2026 Phillip Dixon

;; Author: Phillip Dixon <phil@dixon.gen.nz>
;; Keywords: objc languages tree-sitter

;; This file is not part of GNU Emacs

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Code:

(require 'treesit)
(require 'c-ts-common)
(require 'c-ts-mode)
(treesit-declare-unavailable-functions)

(add-to-list
 'treesit-language-source-alist
 '(objc "https://github.com/tree-sitter-grammars/tree-sitter-objc"
     :commit "181a81b8f23a2d593e7ab4259981f50122909fda")
 t)

;;;###autoload
(when (boundp 'treesit-major-mode-remap-alist)
  (add-to-list 'treesit-major-mode-remap-alist
               '(objc-mode . objc-ts-mode)))

;;;###autoload
;; (define-derived-mode objc-ts-mode c-ts-base-mode "ObjC"
;;   "Major mode for editing Objective-C, powered by tree-sitter"
;;   (when (treesit-ensure-installed 'objc)
;;     (let ((primary-parser (treesit-parser-create 'objc)))
;;       ;; Syntax
;;       (setq-local syntax-propertize-function
;;                   #'c-ts-mode--syntax-propertize)

;;       ;; Indent
;;       (setq-local treesit-simple-indent-rules
;;                   (if (functionp c-ts-mode-indent-style)
;;                       (funcall c-ts-mode-indent-style)
;;                     (c-ts-mode--simple-indent-rules
;;                      'c c-ts-mode-indent-style)))

;;       ;; Font-lock
;;       (setq-local treesit-font-lock-settings
;;                   (c-ts-mode--font-lock-settings 'c))

;;       (treesit-major-mode-setup)

;;       ;; Inject doxygen parser for comment.
;;       (when (and c-ts-mode-enable-doxygen
;;                  (treesit-ensure-installed 'doxygen))
;;         (setq-local treesit-primary-parser primary-parser)
;;         (setq-local treesit-font-lock-settings
;;                     (append
;;                      treesit-font-lock-settings
;;                      c-ts-mode-doxygen-comment-font-lock-settings))
;;         (setq-local treesit-range-settings
;;                     (treesit-range-rules
;;                      :embed 'doxygen
;;                      :host 'objc
;;                      :local t
;;                      `(((comment) @cap
;;                         (:match
;;                          ,c-ts-mode--doxygen-comment-regex @cap)))))))))

;; (derived-mode-add-parents 'objc-ts-mode '(objc-mode))

(define-treesit-generic-mode objc-ts-mode
  "Major mode for editing Objective-C, powered by tree-sitter"
  :lang 'objc
  :parent #'prog-mode
  )


(provide 'objc-ts-mode)

;;; objc-ts-mode.el ends here
