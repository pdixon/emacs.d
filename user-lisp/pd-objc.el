;;; pd-objc.el --- summary -*- lexical-binding: t -*-

;; Copyright (C) since 2026 Phillip Dixon

;; Author: Phillip Dixon <phil@dixon.gen.nz>
;; Keywords:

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

;;;###autoload
(defun pd-objc-magic-mode-matcher ()
  ""
  (and (string= (file-name-extension buffer-file-name) "h")
       (re-search-forward
        "@\\(import\\|interface\\|class\\|protocol\\)"
        magic-mode-regexp-match-limit
        :no-error)))

;;;###autoload
(add-to-list 'magic-mode-alist '(pd-objc-magic-mode-matcher . objc-mode))

(provide 'pd-objc)
;;; pd-objc.el ends here
