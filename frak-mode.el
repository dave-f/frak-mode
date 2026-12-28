;;; frak-mode.el --- Trogg's yoyo shows buffer position in mode-line  -*- lexical-binding: t; -*-

;; Author: Dave Footitt
;; Assisted-by: Claude:claude-opus-5-6
;; URL: https://github.com/dave-f/frak-mode
;; Version: 0.1
;; Keywords: convenience, games
;; Package-Requires: ((emacs "24.1"))

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program; see the file COPYING.  If not, write to
;; the Free Software Foundation, Inc., 51 Franklin Street, Fifth
;; Floor, Boston, MA 02110-1301, USA.

;;; Commentary:

;; Frak Mode is an analogue indicator of your position in the buffer.
;; Trogg's yoyo goes from left to right in the mode-line as point moves
;; from the start to the end of the buffer.
;;
;; To activate it, add `(frak-mode 1)' to your init file.  The length of
;; the bar can be changed with the option `frak-bar-length'.
;;
;; Frak Mode is a fork of nyan-mode by Jacek "TeMPOraL" Zlydach, and much
;; of the code comes from there.
;; See: https://github.com/TeMPOraL/nyan-mode

;;; Code:

(defgroup frak nil
  "Customization group for `frak-mode'."
  :group 'frames)

(defun frak-refresh ()
  "Turn `frak-mode' off and on again, if it is enabled."
  (when (featurep 'frak-mode)
    (when (and (boundp 'frak-mode)
               frak-mode)
      (frak-mode -1)
      (frak-mode 1))))

(defcustom frak-bar-length 30
  "Length of the Frak bar in units.
Each unit is equal to an 8px image.  A minimum of 3 units are
required for Frak; smaller values are treated as 3."
  :type '(integer :validate
                  (lambda (widget)
                    (unless (>= (widget-value widget) 3)
                      (widget-put widget :error "Must be at least 3")
                      widget)))
  :set (lambda (sym val)
         (set-default sym val)
         (frak-refresh))
  :group 'frak)

(defconst frak--directory (file-name-directory (or load-file-name buffer-file-name)))
(defconst frak--ends-size 2) ; units taken up by Trogg and the yoyo
(defconst frak--trogg-file (concat frak--directory "img/trogg.xpm"))
(defconst frak--string-file (concat frak--directory "img/string.xpm"))
(defconst frak--outerspace-file (concat frak--directory "img/outerspace.xpm"))
(defconst frak--yoyo-file (concat frak--directory "img/yoyo.xpm"))

(defvar frak-yoyo-image (create-image frak--yoyo-file 'xpm nil :ascent 'center))
(defvar frak-trogg-image (create-image frak--trogg-file 'xpm nil :ascent 'center))

(defvar frak-string-image (create-image frak--string-file 'xpm nil :ascent 'center))
(defvar frak-outerspace-image (create-image frak--outerspace-file 'xpm nil :ascent 'center))

(defun frak-track-length ()
  "Number of units between Trogg and the end of the bar."
  (- (max 3 frak-bar-length) frak--ends-size))

(defun frak-number-of-yoyo-strings ()
  "Number of string units needed to show point's position in the buffer."
  (let ((size (- (point-max) (point-min))))
    (if (zerop size)
        0
      (floor (* (frak-track-length) (- (point) (point-min))) size))))

(defun frak-repeat-image (char image count)
  "Return a string of COUNT CHARs, each displayed as IMAGE."
  ;; Each character needs its own copy of IMAGE: Emacs draws adjacent
  ;; characters whose `display' properties are `eq' as a single image.
  (let ((result ""))
    (dotimes (_ count result)
      (setq result (concat result
                           (propertize (string char)
                                       'display (copy-sequence image)))))))

(defun frak-create ()
  "Return the Frak bar for the current buffer as a propertized string."
  (let ((yoyo-strings (frak-number-of-yoyo-strings)))
    (concat (propertize "[]*" 'display frak-trogg-image)
            (frak-repeat-image ?| frak-string-image yoyo-strings)
            (propertize "[]*" 'display frak-yoyo-image)
            (frak-repeat-image ?- frak-outerspace-image
                               (- (frak-track-length) yoyo-strings)))))

(defvar frak-old-car-mode-line-position nil)

;;;###autoload
(define-minor-mode frak-mode
  "Use Trogg's yoyo to show buffer size and position in mode-line.
The length of the bar is set by the option `frak-bar-length'.

Note: If you turn this mode on then you probably want to turn off
option `scroll-bar-mode'."
  :global t
  :group 'frak
  (if frak-mode
      (progn
        (unless frak-old-car-mode-line-position
          (setq frak-old-car-mode-line-position (car mode-line-position)))
        (setcar mode-line-position '(:eval (list (frak-create)))))
    (when frak-old-car-mode-line-position
      (setcar mode-line-position frak-old-car-mode-line-position)
      (setq frak-old-car-mode-line-position nil))))

(provide 'frak-mode)

;;; frak-mode.el ends here
