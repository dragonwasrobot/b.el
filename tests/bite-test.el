;;; bite-test --- tests for bite.el -*- lexical-binding: t; -*-
;;
;; Version: 0.2.0
;;
;;; Commentary:
;;
;; Test suite to verify the expected behavior of the `bite' package.

;;; Code:

;; Dependencies

(require 'buttercup)
(require 'bite)

(describe "Conversion functions"

  ;; Dec <-> Hex
  (describe "bite-dec-to-hex"
    (it "matches the worked examples"
      (expect (bite-dec-to-hex 2) :to-equal "02")
      (expect (bite-dec-to-hex 26) :to-equal "1A")
      (expect (bite-dec-to-hex 235) :to-equal "EB")
      (expect (bite-dec-to-hex 364) :to-equal "6C"))) ; truncated

  (describe "bite-hex-to-dec"
    (it "matches the worked examples"
      (expect (bite-hex-to-dec "02") :to-equal 2)
      (expect (bite-hex-to-dec "1A") :to-equal 26)
      (expect (bite-hex-to-dec "6C") :to-equal 108)
      (expect (bite-hex-to-dec "016C") :to-equal 108))) ; truncated

  ;; Dec <-> Bin
  (describe "bite-dec-to-bin"
    (it "matches the worked examples"
      (expect (bite-dec-to-bin 17) :to-equal '(0 0 0 1 0 0 0 1))
      (expect (bite-dec-to-bin 0) :to-equal '(0 0 0 0 0 0 0 0))))

  (describe "bite-bin-to-dec"
    (it "matches the worked examples"
      (expect (bite-bin-to-dec '(1 1 0 1)) :to-equal 13)
      (expect (bite-bin-to-dec '(1 0 1 0 1)) :to-equal 21)
      (expect (bite-bin-to-dec '(0 0 0 0 0 0 0 0)) :to-equal 0)))

  ;; Hex <-> Bin
  (describe "bite-hex-to-bin"
    (it "matches the worked examples"
      (expect (bite-hex-to-bin "0D") :to-equal '(0 0 0 0 1 1 0 1))
      (expect (bite-hex-to-bin "11") :to-equal '(0 0 0 1 0 0 0 1))
      (expect (bite-hex-to-bin "118" 2) :to-equal '(0 0 0 0 0 0 0 1 0 0 0 1 1 0 0 0))
      (expect (bite-hex-to-bin "00") :to-equal '(0 0 0 0 0 0 0 0))))

  (describe "bite-bin-to-hex"
    (it "matches the worked examples"
      (expect (bite-bin-to-hex '(0 0 1 0 1 0 0 0)) :to-equal "28")
      (expect (bite-bin-to-hex '(1 0 1 1 0 1 0 0)) :to-equal "B4")))

  ;; Collections
  (describe "bite-decs-to-hexs"
    (it "matches the worked examples"
      (expect (bite-decs-to-hexs '(19 4 130 3 25 3 201 2 190 2 19 3 155 3 8 4 52))
              :to-equal "13 04 82 03 19 03 C9 02 BE 02 13 03 9B 03 08 04 34")))

  (describe "bite-hexs-to-decs"
    (it "matches the worked examples"
      (expect (bite-hexs-to-decs "13 04 82 03 19 03 C9 02 BE 02 13 03 9B 03 08 04 34")
              :to-equal '(19 4 130 3 25 3 201 2 190 2 19 3 155 3 8 4 52)))))

(describe "Byte manipulation"
  (describe "bite-dec-shl"
    (it "matches the worked examples"
      (expect (bite-dec-shl 4 1) :to-equal 8)
      (expect (bite-dec-shl 1 8 2) :to-equal 256)))

  (describe "bite-dec-shr"
    (it "matches the worked examples"
      (expect (bite-dec-shr 4 1) :to-equal 2)
      (expect (bite-dec-shr 256 8) :to-equal 1)))

  (describe "bite-dec-and"
    (it "matches the worked examples"
      (expect (bite-dec-and 17 84) :to-equal 16)))

  (describe "bite-dec-or"
    (it "matches the worked examples"
      (expect (bite-dec-or 17 84) :to-equal 85)))

  (describe "bite-dec-xor"
    (it "matches the worked examples"
      (expect (bite-dec-xor 17 84) :to-equal 69)))

  (describe "bite-dec-not"
    (it "matches the worked examples"
      (expect (bite-dec-not 60) :to-equal 195)
      (expect (bite-dec-not 0) :to-equal 255)))

  (describe "bite-hex-shl"
    (it "matches the worked examples"
      (expect (bite-hex-shl "0F" 4) :to-equal "F0")
      (expect (bite-hex-shl "F2" 8 2) :to-equal "F200")))

  (describe "bite-hex-shr"
    (it "matches the worked examples"
      (expect (bite-hex-shr "0AF0" 8 2) :to-equal "0A")
      (expect (bite-hex-shr "2F" 4) :to-equal "02")))

  (describe "bite-hex-and"
    (it "matches the worked examples"
      (expect (bite-hex-and "AE" "BE") :to-equal "AE")))

  (describe "bite-hex-or"
    (it "matches the worked examples"
      (expect (bite-hex-or "A0" "AF") :to-equal "AF")))

  (describe "bite-hex-xor"
    (it "matches the worked examples"
      (expect (bite-hex-xor "A0" "AF") :to-equal "0F")))

  (describe "bite-hex-not"
    (it "matches the worked examples"
      (expect (bite-hex-not "3C") :to-equal "C3"))))

(describe "Byte parsing"

  (describe "bite-dec-parse-little-endian"
    (it "matches the worked examples"
      (expect (bite-dec-parse-little-endian '(102 3) 2 nil) :to-equal 870)
      (expect (bite-dec-parse-little-endian '(154 252) 2 t) :to-equal -870)
      (expect (bite-dec-parse-little-endian '(127) 1 t) :to-equal 127)
      (expect (bite-dec-parse-little-endian '(128) 1 t) :to-equal -128)
      (expect (bite-dec-parse-little-endian '(128) 2 t) :to-equal 128)
      (expect (bite-dec-parse-little-endian '(0 128) nil t) :to-equal -32768)
      (expect (bite-dec-parse-little-endian '(0 128) 3 t) :to-equal 32768)))

  (describe "bite-dec-parse-big-endian"
    (it "matches the worked examples"
      (expect (bite-dec-parse-big-endian '(3 102) 2 nil) :to-equal 870)
      (expect (bite-dec-parse-big-endian '(252 154) 2 t) :to-equal -870)
      (expect (bite-dec-parse-big-endian '(127) 1 nil) :to-equal 127)
      (expect (bite-dec-parse-big-endian '(128) 1 t) :to-equal -128)
      (expect (bite-dec-parse-big-endian '(128) 2 t) :to-equal 128)
      (expect (bite-dec-parse-big-endian '(128 0) nil t) :to-equal -32768)
      (expect (bite-dec-parse-big-endian '(128 0) 3 t) :to-equal 32768)))

  (describe "bite-dec-parse-32bit-float"
    (it "matches the worked examples"
      (expect (bite-dec-parse-32bit-float '(62 32 0 0)) :to-equal 0.15625)
      (expect (bite-dec-parse-32bit-float '(255 128 0 0)) :to-equal -1.0e+INF)
      (expect (bite-dec-parse-32bit-float '(127 176 16 0)) :to-equal 0.0e+NaN)
      (expect (bite-dec-parse-32bit-float '(0 0 0 0)) :to-equal 0.0)
      (expect (bite-dec-parse-32bit-float '(128 0 0 0)) :to-equal -0.0)
      (expect (bite-dec-parse-32bit-float '(0 0 0 1)) :to-equal 1.401298464324817e-45))))

(describe "Misc"
  (describe "bite-left-pad-bytes"
    (it "matches the worked examples"
      (expect (bite-left-pad-bytes '(1 2) 4) :to-equal '(0 0 1 2))))

  (describe "bite-right-pad-bytes"
    (it "matches the worked examples"
      (expect (bite-right-pad-bytes '(1 2 0 0) 4) :to-equal '(1 2 0 0))))

  (describe "bite-sign-bit-set?"
    (it "matches the worked examples"
      (expect (bite-sign-bit-set? 39) :to-equal nil)
      (expect (bite-sign-bit-set? 129) :to-equal t)))

  (describe "bite-set-sign-bit"
    (it "matches the worked examples"
      (expect (bite-set-sign-bit 42 0) :to-equal 42)
      (expect (bite-set-sign-bit 42 1) :to-equal 170)
      (expect (bite-set-sign-bit 170 0) :to-equal 42)
      (expect (bite-set-sign-bit 170 1) :to-equal 170))))

;;; bite-test.el ends here
