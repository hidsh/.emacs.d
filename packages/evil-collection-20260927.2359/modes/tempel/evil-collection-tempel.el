;;; evil-collection-tempel.el --- Bindings for `tempel' -*- lexical-binding: t -*-

;; Copyright (C) 2026 James Nguyen

;; Author: hidsh <hidsh@gmail.com>
;; Maintainer: hidsh <hidsh@gmail.com>
;; URL: https://github.com/emacs-evil/evil-collection
;; Version: 0.0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: evil, emacs, tools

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

;;; Commentary:
;;; Bindings for `tempel'.

;;; Code:
(require 'evil-collection)
(require 'tempel nil t)

(defconst evil-collection-tempel-maps
  '(evil-collection-tempel-doc-buffer-mode-map))

(defvar tempel--doc-buffer) ;; Internal to `tempel'.

(defvar evil-collection-tempel-doc-buffer-mode-map (make-sparse-keymap))

(define-minor-mode evil-collection-tempel-doc-buffer-mode
  "A minor mode to attach to `tempel-doc-buffer' buffers."
  :group 'evil-collection-tempel-mode
  :keymap evil-collection-tempel-doc-buffer-mode-map
  :lighter nil)

(defun evil-collection-tempel-setup-doc-buffer-mode (&rest _)
  "Set up `evil-collection-tempel-doc-buffer-mode'."
  (with-current-buffer tempel--doc-buffer
    (evil-collection-tempel-doc-buffer-mode +1)
    (evil-normalize-keymaps)))

;;;###autoload
(defun evil-collection-tempel-setup ()
  "Set up `evil' bindings for `tempel'."
  (evil-collection-bind 'evil-collection-tempel-doc-buffer-mode-map
                        'tempel-next 'next-item
                        'tempel-previous 'prev-item)

(provide 'evil-collection-tempel)
;;; evil-collection-tempel.el ends here
