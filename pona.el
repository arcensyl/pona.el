;;; pona.el --- Support for the constructed language Toki Pona -*- lexical-binding: t; -*-

;; Author: Arcensyl <dev@arcensyl.me>
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: language

;; This file is NOT part of GNU Emacs.
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program. If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This package provides support for the constructed language Toki Pona. Its provides an
;; input method and various other utilities for the Sitelen Pona script.

;;; Code:

(require 'cl-lib)
(require 'quail)

;; TODO: Add support for the 'pi' particle.

(defgroup pona nil
  "Support for the constructed language Toki Pona."
  :group 'leim
  :prefix "pona-")

;;;; Character Set

(defconst pona--unicode-start #xF1900
  "The first code-point in Sitelen Pona's Unicode block assigned by USCUR.")

(defconst pona--unicode-end #xF19FF
  "The final code-point in Sitelen Pona's Unicode block assigned by USCUR.")

(defun pona--build-char-vector ()
  "Return a vector for use by the Sitelen Pona character set."
  (let ((vec (make-vector (* 256 2) 0)))
    (dotimes (i 256)
      (aset vec (* i 2) i)
      (aset vec (+ (* i 2) 1) (+ pona--unicode-start i)))
    vec))

(define-charset 'sitelen-pona
  "Sitelen Pona logographic script for Toki Pona.
This is every character in Sitelen Pona's block assigned by USCUR."
  :short-name "Sitelen Pona"
  :long-name  "Sitelen Pona (UCSUR U+F1900..U+F19FF)"
  :code-space [0 255]
  :map        (pona--build-char-vector))

;;;; Word Tables

(defvar pona-core-word-alist '()
  "An alist containing all core Toki Pona words.
Each key is a word written in the Latin script, and the value is a Sitelen Pona glyph.

Populate this list by calling `pona-import-ibus-table'.")

(defcustom pona-user-word-alist '()
  "An alist like `pona-core-word-alist', but for user-defined words.
Each key should a word written in the Latin script, and the value a Sitelen Pona ")

(defun pona--skip-ibus-entry-p (word)
  "Return t if WORD should be skipped when importing an IBus table."
  (or (equal word "[")
      (equal word "]")
      (equal word "_")
      (equal word "pi_")))

;; TODO: Improve the error handling when importing IBus tables.

;;;###autoload
(defun pona-import-ibus-table (file)
  "Import a IBus table, for Toki Pona, from FILE.
This table should map words to their corresponding Sitelen Pona glyph."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))

    (re-search-forward "BEGIN_TABLE\n")

    (setq pona-core-word-alist '())

    (cl-loop until (looking-at "END_TABLE")
             when (re-search-forward "\\([^[:space:]]+\\)\t\\(.\\)" (line-end-position) t)
               for word = (match-string-no-properties 1)
               and glyph = (match-string-no-properties 2)
               unless (pona--skip-ibus-entry-p word)
                 do (push (cons word glyph) pona-core-word-alist)
             do (forward-line)))

  (pona-update-input-method))

;;;; Input Method

(quail-define-package "sitelen-pona" "Toki Pona" "[Pona]" t
                      "Toki Pona input method using the Sitelen Pona script.")

;;;###autoload
(defun pona-update-input-method ()
  "Update the Toki Pona input method to detect any new words.
These words are sourced from `pona-core-word-alist' and `pona-user-word-alist'."
  (interactive)
  (mapcar (lambda (pair) (quail-defrule (car pair) (cdr pair)))
            pona-core-word-alist)

  (mapcar (lambda (pair) (quail-defrule (car pair) (cdr pair)))
          pona-user-word-alist)
  
  (quail-defrule "+" #x0200D) ; zero-width joiner

  (quail-defrule "[" (vector (string #xF1990 #x0200D))) ; open cartouche
  (quail-defrule "]" (vector (string #x0200D #xF1991))) ; close cartouche
  (quail-defrule "=" (vector (string #x0200D #xF1992))) ; extend cartouche
  
  nil)

;;;; Glyph Composition

;; TODO: Review the regex used when composing characters.
;; TODO: Compose characters connected with joiners specific to Toki Pona.

(defun pona--setup-glyph-composition ()
  "Enable glyph composition for Sitelen Pona characters.
Requires a font with appropriate OpenType shaping tables."
  (let* ((sp-range (concat (string pona--unicode-start) "-" (string pona--unicode-end)))
         (zwj (string #x200D))
         (pattern (concat "[" sp-range "]"
                          "\\(?:" zwj "[" sp-range "]\\)+")))
    ;; When two Sitelen Pona characters are connected with a ZWJ, compose them together.
    (set-char-table-range
     composition-function-table
     #x200D
     (nconc
      (list (vector pattern 1 #'compose-gstring-for-graphic))
      ;; This perserves all other composition rules for zero-width joiners.
      (aref composition-function-table #x200D)))))

(pona--setup-glyph-composition)

;;;; Cartouches

;;;###autoload
(defun pona-region-to-cartouche (start end)
  "Enclose the current region in a Sitelen Pona cartouche."
  (interactive "r")
  (let* ((region (buffer-substring start end))
         (cartouche-start (string #xF1990 #x0200D))
         (cartouche-end (string #x0200D #xF1991))
         
         (raw-cartouche-content (cl-loop for char across region
                                         nconcing (list char #x0200D #xF1992)))
         
         (cartouche-content (apply #'string raw-cartouche-content))
         (cartouche (concat cartouche-start cartouche-content cartouche-end)))
    (delete-region start end)
    (insert cartouche)))

;;;###autoload
(defun pona-cartouche-to-region (start end)
  "Remove a Sitelen Pona cartouche from the current region."
  (interactive "r")
  (let* ((cartouche-start (string #xF1990 #x0200D))
         (cartouche-end (string #x0200D #xF1991))
         (cartouche-bridge (string #x0200D #xF1992))
         (pattern (concat "[" cartouche-start "|" cartouche-bridge "|" cartouche-end "]"))
         (inhibit-message t))
    (replace-regexp pattern "" nil start end)))

(provide 'pona)
;;; pona.el ends here
