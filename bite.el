;;; bite.el --- Byte manipulation library -*- lexical-binding: t -*-

;; Copyright (C) 2026 Peter Urbak

;; Author: Peter Urbak <peter@dragonwasrobot.com>
;; URL: https://github.com/dragonwasrobot/bite.el
;; Version: 0.2.0
;; Package-Requires: ((emacs "30.1") (dash "2.20"))
;; Keywords: lisp

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A utility library for parsing and manipulation bytes either as decimals,
;; hexadecimals or binaries. The main purposes of this library is for rapid
;; prototyping of binary protocol and learning about the representation and
;; manipulation of these fundamental building blocks.

;; The library operates on decimal (base 10), hexadecimal (base 16) and binary
;; (base 2) values represented as elisp integers, strings and lists,
;; respectively, e.g. 32, "20", and \\='(0 0 1 0 0 0 0 0) all represent the same
;; value.

;; The following constraints are placed on the input and output values
;; throughout this library:

;; The standard unit is a byte (8 bits), a value between 0-255, and so if a
;; negative value or a value above 255 is passed to any function it will have
;; its valued truncated silently to the size of one byte, unless a specific
;; memory size is given to the function. The preferred way to produce values
;; above 255 is to use one of the `bite-dec-parse-little-endian' or
;; `bite-dec-parse-big-endian' functions for constructing optionally signed 8, 16,
;; or 32 bit integers from one or more bytes. Finally, bytes can also be parsed
;; as floats with the `bite-dec-parse-32bit-float'.

;; When representing hexadecimal values, the library does not use the common
;; '0x' prefix as this can quickly become noisy when dealing with lists of
;; hexadecimal values. The length of any computed hexadecimal string
;; representation is always divisible by 2 to match a whole set of bytes.

;; Furthermore, the binary list representation has the leftmost bit at index 0
;; in contrast to the traditional indexing of bits in a byte from the right.
;; This choice was made due to readability of the printed result and so please
;; be aware of this when manipulating a binary list using any regular elisp
;; function that isn't part of this library. Computed binary list
;; representations are always divisible by 8 to match a whole set of bytes.

;; Finally, some of the functions in this library are simple wrappers around
;; built-in functions but included here -- often with slight modifications -- for
;; the sake of completeness of the library.

;; For further documentation and example function calls, see:
;; https://github.com/dragonwasrobot/bite.el

;; This library is inspired by https://github.com/magnars/s.el; its test
;; suite (using https://github.com/jorgenschaefer/emacs-buttercup) is located
;; in `tests/bite-test.el'.

;;; Code:

;; Dependencies

(require 'dash) ; Too damn convenient.

;;; Conversion functions

;;;; Dec <-> Hex

(defun bite-dec-to-hex (dec &optional bytes)
  "Return the string representation of the hexadecimal number corresponding to DEC.

The value of DEC gets truncated relative to the total BYTES of
memory. The default value of BYTES is 1 and so DEC must be
between 0 and 255.

A zero is padded onto the left of the result if it has an uneven
length, i.e. 1 becomes 01."
  (declare (pure t) (side-effect-free t))

  (let* ((mem-bytes (if bytes bytes 1))
         (hex-string (format "%X" (bite-dec-truncate dec mem-bytes))))
    (if (= 1 (mod (length hex-string) 2))
        (concat "0" hex-string)
      hex-string)))

(defun bite-hex-to-dec (hex &optional bytes)
  "Parse HEX as a hexadecimal number and return its decimal representation.

The value of HEX gets truncated relative to the total BYTES of
memory. The default value of BYTES is 1 and so HEX must be
between 00 and FF."
  (declare (pure t) (side-effect-free t))

  (let ((mem-bytes (if bytes bytes 1)))
    (bite-dec-truncate (string-to-number hex 16) mem-bytes)))

;;;; Dec <-> Bin

(defun bite-dec-to-bin (dec &optional bytes)
  "Return the binary list representation of the decimal DEC.

The value of DEC gets truncated relative to the total BYTES of
memory. The default value of BYTES is 1 and so DEC must be
between 0 and 255.

One or more zeroes are padded onto the left of the resulting list
if the length is not divisible by 8, i.e. \\='(0 1 1 0 1) becomes
\\='(0 0 0 0 1 1 0 1)."
  (declare (pure t) (side-effect-free t))

  (let* ((mem-bytes (if bytes bytes 1))
         (dec (bite-dec-truncate dec mem-bytes))

         (bin-list ((lambda () (let ((bin '()))
                                 (while (not (= dec 0))
                                   (setq bin (cons (if (= 1 (bite-dec-and dec 1)) 1 0) bin))
                                   (setq dec (ash dec -1)))
                                 bin))))

         (length-mod-8 (mod (length bin-list) 8)))

    (if (or (> length-mod-8 0) (null bin-list))
        (append (make-list (if (> length-mod-8 0)
                               (- 8 length-mod-8)
                             8)
                           0)
                bin-list)
      bin-list)))

(defun bite-bin-to-dec (bin &optional bytes)
  "Parse BIN as a list of bits and return the corresponding decimal number.

The value of BIN gets truncated relative to the total BYTES of
memory. The default value of BYTES is 1 and so BIN must be
between \\='(0 0 0 0 0 0 0 0) and  \\='(1 1 1 1 1 1 1 1)."
  (declare (pure t) (side-effect-free t))

  (let ((mem-bytes (if bytes bytes 1)))
    (--> bin
         (-map #'number-to-string it)
         (mapconcat 'identity it "")
         (bite-dec-truncate (string-to-number it 2) mem-bytes))))

;;;; Hex <-> Bin

(defun bite-hex-to-bin (hex &optional bytes)
  "Return the binary list representation of the hexadecimal HEX.

The value of HEX gets truncated relative to the total BYTES of
memory. The default value of BYTES is 1 and so HEX must be
between 00 and FF.

One or more zeroes are padded onto the left of the resulting list
if the length is not divisible by 8, i.e. \\='(0 1 1 0 1) becomes
\\='(0 0 0 0 1 1 0 1)."
  (declare (pure t) (side-effect-free t))

  (--> hex
       (bite-hex-to-dec it bytes)
       (bite-dec-to-bin it bytes)))

(defun bite-bin-to-hex (bin &optional bytes)
  "Parse BIN as a list of bits and return the hex string representation.

The value of BIN gets truncated relative to the total BYTES of
memory. The default value of BYTES is 1 and so BIN must be
between \\='(0 0 0 0 0 0 0 0) and  \\='(1 1 1 1 1 1 1 1).

A zero is padded onto the left if the result has an uneven
length, i.e. 1 becomes 01."
  (declare (pure t) (side-effect-free t))

  (--> bin
       (bite-bin-to-dec it bytes)
       (bite-dec-to-hex it bytes)))

;;;; Collections

(defun bite-decs-to-hexs (decs &optional bytes)
  "Return the hex string representation of the list of decimals DECS.

The value of each byte in DECS gets truncated relative to the
total BYTES of memory. The default value of BYTES is 1 and so
each element in DECS must be between 0 and 255.

A zero is padded onto the left of each hexadecimal number in the
result list if the individual value has an uneven length, i.e.
1 becomes 01."
  (declare (pure t) (side-effect-free t))

  (--> decs
       (-map (lambda (dec) (bite-dec-to-hex dec bytes)) it)
       (mapconcat 'identity it " ")))

(defun bite-hexs-to-decs (hexs &optional bytes)
  "Parse HEXS as a list of hexadecimal numbers and return corresponding decimals.

The value of each byte in HEXS gets truncated relative to the
total BYTES of memory. The default value of BYTES is 1 and so
each element of HEXS must be between 00 and FF."
  (declare (pure t) (side-effect-free t))

  (--> hexs
       (split-string it " ")
       (-map (lambda (hex) (bite-hex-to-dec hex bytes)) it)))

;;; Byte manipulation

(defun bite-dec-shl (dec n &optional bytes)
  "Shifts decimal DEC N bits to the left, relative to total BYTES of memory.

Omitting BYTES defaults its value to 1 byte of memory."
  (declare (pure t) (side-effect-free t))

  (let ((mem-bytes (if bytes bytes 1)))
    (bite-dec-truncate (ash dec n) mem-bytes)))

(defun bite-dec-shr (dec n &optional bytes)
  "Shifts decimal DEC N bits to the right, relative to total BYTES of memory.

Omitting BYTES defaults its value to 1 byte of memory."
  (declare (pure t) (side-effect-free t))

  (let ((mem-bytes (if bytes bytes 1)))
    (bite-dec-truncate (ash dec (- n)) mem-bytes)))

(defun bite-dec-truncate (dec bytes)
  "Truncates the decimal DEC, relative to total BYTES of memory."
  (declare (pure t) (side-effect-free t))

  (let ((max-value (- (expt 2 (* bytes 8)) 1)))
    (bite-dec-and dec max-value)))

(defun bite-dec-and (&rest decs)
  "Logically ANDs each decimal value of DECS."
  (declare (pure t) (side-effect-free t))

  (apply #'logand decs))

(defun bite-dec-or (&rest decs)
  "Logically ORs each decimal value of DECS."
  (declare (pure t) (side-effect-free t))

  (apply #'logior decs))

(defun bite-dec-xor (&rest decs)
  "Logically XORs each decimal value of DECS."
  (declare (pure t) (side-effect-free t))

  (apply #'logxor decs))

(defun bite-dec-not (dec &optional bytes)
  "Negates the decimal DEC, relative to total BYTES of memory."
  (declare (pure t) (side-effect-free t))

  (--> dec
       (bite-dec-to-bin it bytes)
       (-map (lambda (bit) (if (= bit 1) 0 1)) it)
       (bite-bin-to-dec it bytes)))

(defun bite-hex-shl (hex n &optional bytes)
  "Shifts hexadecimal HEX N bits to the left, relative to total BYTES of memory.

Omitting BYTES defaults its value to 1 byte of memory."
  (declare (pure t) (side-effect-free t))

  (--> hex
       (bite-hex-to-dec it bytes)
       (bite-dec-shl it n bytes)
       (bite-dec-to-hex it bytes)))

(defun bite-hex-shr (hex n &optional bytes)
  "Shifts hexadecimal HEX N bits to the right, relative to total BYTES of memory.

Omitting BYTES defaults its value to 1 byte of memory."
  (declare (pure t) (side-effect-free t))

  (--> hex
       (bite-hex-to-dec it bytes)
       (bite-dec-shr it n bytes)
       (bite-dec-to-hex it bytes)))

(defun bite-hex-and (&rest hexs)
  "Logically ANDs each hexadecimal value of HEXS."
  (declare (pure t) (side-effect-free t))

  (--> hexs
       (-map (lambda (hex) (bite-hex-to-dec hex 4)) it)
       (apply #'bite-dec-and it)
       ((lambda (dec) (bite-dec-to-hex dec 4)) it)))

(defun bite-hex-or (&rest hexs)
  "Logically ORs each hexadecimal value of HEXS."
  (declare (pure t) (side-effect-free t))

  (--> hexs
       (-map (lambda (hex) (bite-hex-to-dec hex 4)) it)
       (apply #'bite-dec-or it)
       ((lambda (dec) (bite-dec-to-hex dec 4)) it)))

(defun bite-hex-xor (&rest hexs)
  "Logically XORs each hexadecimal value of HEXS."
  (declare (pure t) (side-effect-free t))

  (--> hexs
       (-map (lambda (hex) (bite-hex-to-dec hex 4)) it)
       (apply #'bite-dec-xor it)
       ((lambda (dec) (bite-dec-to-hex dec 4)) it)))

(defun bite-hex-not (hex &optional bytes)
  "Negates the hexadecimal HEX, relative to total BYTES of memory."
  (declare (pure t) (side-effect-free t))

  (--> hex
       (bite-hex-to-dec it bytes)
       (bite-dec-not it bytes)
       (bite-dec-to-hex it bytes)))

;;; Byte parsing integers

(defun bite-dec-parse-little-endian (decs &optional bytes signed)
  "Parse a list of decimals DECS as an optionally SIGNED little endian integer.

Each element of DECS should correspond to a single byte with a
integer value between 0 and 255, or it will be truncated.

Parsing is done relative to the total BYTES of memory. The
default value of BYTES is 2, and so DECS will be right-padded
accordingly if less than BYTES in length."
  (declare (pure t) (side-effect-free t))

  (let* ((unsigned-decs (if bytes (bite-right-pad-bytes decs bytes) decs))
         (mem-bytes (if bytes bytes 2))
         (truncated-decs (-map (lambda (dec) (bite-dec-truncate dec 1))
                               (seq-subseq unsigned-decs 0 mem-bytes)))

         (unsigned-dec (cdr (-reduce-from (lambda (acc dec)
                                            (let* ((bits (car acc))
                                                   (acc-result (cdr acc))
                                                   (new-result (bite-dec-shl dec bits mem-bytes)))
                                              (cons (+ 8 bits)
                                                    (+ new-result acc-result))))
                                          (cons 0 0)
                                          truncated-decs)))

         (bytes-count (max (or bytes 0) (length decs)))
         (bytes-max-value (expt 2 (* bytes-count 8))))

    (if (and signed (> unsigned-dec (- (/ bytes-max-value 2) 1)))
        (+ (- bytes-max-value) unsigned-dec)
      unsigned-dec)))

(defun bite-dec-parse-big-endian (decs &optional bytes signed)
  "Parse a list of decimals DECS as an optionally SIGNED big endian integer.

Each element of DECS should correspond to a single byte with a
integer value between 0 and 255, or it will be truncated.

Parsing is done relative to the total BYTES of memory. The
default value of BYTES is 2, and so DECS will be left-padded
accordingly if less than BYTES in length."
  (declare (pure t) (side-effect-free t))

  (let* ((unsigned-decs (if bytes (bite-left-pad-bytes decs bytes) decs))
         (mem-bytes (if bytes bytes 2))
         (truncated-decs (-map (lambda (dec) (bite-dec-truncate dec 1))
                               (seq-subseq unsigned-decs 0 mem-bytes))))

    (bite-dec-parse-little-endian (reverse truncated-decs) bytes signed)))

;;; Byte parsing floats

(defun bite-dec-parse-32bit-float (decs)
  "Parse DECS into a 32-bit floating point according to the IEEE 754 specification.

DECS should be a list of 4 bytes, formatted according to the
https://en.wikipedia.org/wiki/Single-precision_floating-point_format,
where the first bit of the first byte should be the sign bit."
  (declare (pure t) (side-effect-free t))

  (let* ((byte0 (bite-dec-to-bin (nth 0 decs)))
         (byte1 (bite-dec-to-bin (nth 1 decs)))
         (byte2 (bite-dec-to-bin (nth 2 decs)))
         (byte3 (bite-dec-to-bin (nth 3 decs)))

         (sign (nth 0 byte0)) ;; bit 31
         (exponent (bite-bin-to-dec (append (-drop 1 byte0) (seq-subseq byte1 0 1)))) ;; bits 23-30
         (fraction (cdr (-reduce-from (lambda (acc bit)
                                        (let* ((idx (car acc))
                                               (acc (cdr acc))
                                               (value (* bit (expt 2 (- idx)))))
                                          (cons (+ 1 idx) (+ acc value))))
                                      (cons 1 0)
                                      (append (-drop 1 byte1) byte2 byte3))))) ;; bits 0-22

    (cond
     ((and (eq exponent 255) (= fraction 0)) (* (expt -1 sign) 1.0e+INF))
     ((and (eq exponent 255) (> fraction 0)) (* (expt -1 sign) 0.0e+NaN))
     ((and (eq exponent 0) (= fraction 0)) (* (expt -1 sign) 0.0))
     ((eq exponent 0) (* (expt -1 sign) (expt 2 -126) fraction)) ; subnormal, no implicit leading 1

     (t (* (expt -1 sign)
           (expt 2 (- exponent 127))
           (+ 1 fraction))))))

;;; Misc

(defun bite-left-pad-bytes (decs bytes)
  "Left pad a list of decimals DECS, relative to total BYTES of memory."
  (declare (pure t) (side-effect-free t))

  (if (< (length decs) bytes)
      (append (make-list (- bytes (length decs)) 0) decs)
    decs))

(defun bite-right-pad-bytes (decs bytes)
  "Right pad a list of decimals DECS, relative to total BYTES of memory."
  (declare (pure t) (side-effect-free t))

  (if (< (length decs) bytes)
      (append decs (make-list (- bytes (length decs)) 0))
    decs))

(defun bite-sign-bit-set? (dec)
  "Return t if DEC has its sign bit set, nil otherwise."
  (declare (pure t) (side-effect-free t))

  (eq 128 (bite-dec-and 128 dec)))

(defun bite-set-sign-bit (dec bit)
  "Set sign bit of DEC to BIT."
  (declare (pure t) (side-effect-free t))

  (if (eq bit 1)
      (bite-dec-or 128 dec)
    (--> dec (bite-dec-shl it 1) (bite-dec-shr it 1))))

(provide 'bite)

;;; bite.el ends here
