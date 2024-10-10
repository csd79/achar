;;;; -*- Mode: Common-Lisp; Author: denes.cselovszky@gmail.com -*- 
                                                                              ;

(in-package #:achar)


;; ----------------------------------------------------------------------
;; Global stuff


(defparameter *hu-alpha*
  #((#\a . #\A) (#\á . #\Á) (#\b . #\B) (#\c . #\C) (#\d . #\D) (#\e . #\E)
    (#\é . #\É) (#\f . #\F) (#\g . #\G) (#\h . #\H) (#\i . #\I) (#\í . #\Í)
    (#\j . #\J) (#\k . #\K) (#\l . #\L) (#\m . #\M) (#\n . #\N) (#\o . #\O)
    (#\ó . #\Ó) (#\ö . #\Ö) (#\õ . #\Õ) (#\p . #\P) (#\q . #\Q) (#\r . #\R)
    (#\s . #\S) (#\t . #\T) (#\u . #\U) (#\ú . #\Ú) (#\ü . #\Ü) (#\û . #\Û)
    (#\v . #\V) (#\w . #\W) (#\x . #\X) (#\y . #\Y) (#\z . #\Z) (#\ä . #\Ä)))


(defparameter *achar-table* *hu-alpha*)


;;; Number of characters defined in *ACHAR-TABLE*
(defun achar-table-width ()
  (length *achar-table*))


;; ----------------------------------------------------------------------
;; Basic char-code stuff


;;; Does CHAR appear in *ACHAR-TABLE*? If yes, what pair contains it?
(defun alpha-achar-p (char)
   (position-if #'(lambda (pair)
                    (or (char= char (car pair))
                        (char= char (cdr pair))))
                *achar-table*))
  

;;; Return the achar-code of CHAR.
;;; Secondary value is the code of CHARs case-counterpart.
(defun achar-code (char)
  (let* ((found-pos (alpha-achar-p char))
         (offset    (if (and found-pos
                             (char= char (first (elt *achar-table* found-pos))))
                      (achar-table-width)
                      0)))
    (when found-pos
      (values
       (+ offset found-pos)
       (if (zerop offset)
         (+ found-pos (achar-table-width))
         found-pos)))))


;;; Return the achar for CODE.
;;; Secondary value is the case-counterpart achar.
(defun code-achar (code)
  (let* ((width (achar-table-width))
         (pair  (cond ((< code width)
                       (elt *achar-table* code))
                      ((< code (* width 2))
                       (elt *achar-table* (- code width)))
                      (t nil))))
    (when pair
      (if (< code width)
        (values (cdr pair) (car pair))
        (values (car pair) (cdr pair))))))


;; ----------------------------------------------------------------------
;; Case testing & conversion


(defun achar-upper-case-p (char)
  (let ((width (achar-table-width))
        (code  (achar-code char)))
    (if (not code)
      (upper-case-p char)
      (and (<= 0 code)
           (< code width)))))


(defun achar-lower-case-p (char)
  (not (achar-upper-case-p char)))


(defun achar-upcase (char)
  (multiple-value-bind (this that)
      (achar-code char)
    (if this
      (code-achar (min this that))
      char)))


(defun achar-downcase (char)
  (multiple-value-bind (this that)
      (achar-code char)
    (if this
      (code-achar (max this that))
      char)))


;; ----------------------------------------------------------------------
;; Fundamental achar comparisons


(defun achar= (char1 char2)
  (let ((acc1 (achar-code char1))
        (acc2 (achar-code char2)))
    (if (and acc1 acc2)
      (= acc1 acc2)
      (char= char1 char2))))


(defun achar< (char1 char2)
  (let ((acc1 (achar-code char1))
        (acc2 (achar-code char2)))
    (if (and acc1 acc2)
      (< acc1 acc2)
      (char< char1 char2))))


(defun achar-equal (char1 char2)
  (achar= (achar-upcase char1)
          (achar-upcase char2)))


(defun achar-lessp (char1 char2)
  (achar< (achar-upcase char1)
          (achar-upcase char2)))


;; ----------------------------------------------------------------------
;; Derived achar comparisons


(defun achar/= (char1 char2)
  (not (achar= char1 char2)))


(defun achar> (char1 char2)
  (and (not (achar= char1 char2))
       (not (achar< char1 char2))))


(defun achar<= (char1 char2)
  (not (achar> char1 char2)))


(defun achar>= (char1 char2)
  (not (achar< char1 char2)))


(defun achar-not-equal (char1 char2)
  (not (achar-equal char1 char2)))


(defun achar-greaterp (char1 char2)
  (and (not (achar-equal char1 char2))
       (not (achar-lessp char1 char2))))


(defun achar-not-greaterp (char1 char2)
  (not (achar-greaterp char1 char2)))


(defun achar-not-lessp (char1 char2)
  (not (achar-lessp char1 char2)))


;; ----------------------------------------------------------------------
;; astring comparisons


;;; Base function for every astring comparison.
(defun astring-comparison (string1 string2 equality &optional (unequality nil))
  (let* ((len (min (length string1) (length string2)))
         (pos (loop for i from 0 below len doing
                    (unless (funcall equality (char string1 i) (char string2 i))
                      (loop-finish))
                      finally (return i))))
    (if (not unequality)
      (= pos len)
      (when (< pos len)
        (funcall unequality (char string1 pos) (char string2 pos))))))


(defun astring= (string1 string2)
  (and (= (length string1)
          (length string2))
       (astring-comparison string1 string2 #'achar=)))


(defun astring-equal (string1 string2)
  (astring-comparison string1 string2 #'achar-equal)) ;;;;;;;   WHY NOT = LENGTH?


(defun astring/= (string1 string2)
  (not (astring= string1 string2)))


(defun astring-not-equal (string1 string2)
  (not (astring-equal string1 string2)))


(defun astring< (string1 string2)
  (astring-comparison string1 string2 #'achar= #'achar<))


(defun astring> (string1 string2)
  (and (not (astring< string1 string2))
       (not (astring= string1 string2))))


(defun astring<= (string1 string2)
  (not (astring> string1 string2)))


(defun astring>= (string1 string2)
  (not (astring< string1 string2)))


(defun astring-lessp (string1 string2)
  (astring-comparison string1 string2 #'achar-equal #'achar-lessp))


(defun astring-greaterp (string1 string2)
  (and (not (astring-equal string1 string2))
       (not (astring-lessp string1 string2))))


(defun astring-not-greaterp (string1 string2)
  (not (astring-greaterp string1 string2)))


(defun astring-not-lessp (string1 string2)
  (not (astring-lessp string1 string2)))


;; ----------------------------------------------------------------------
;; astring case conversions


 (defun astring-upcase (string)
  (let* ((len (length string))
         (new (make-string len)))
    (loop for i from 0 below len doing
          (setf (char new i)
                (achar-upcase (char string i))))
    new))


(defun astring-downcase (string)
  (let* ((len (length string))
         (new (make-string len)))
    (loop for i from 0 below len doing
          (setf (char new i)
                (achar-downcase (char string i))))
    new))


(defun astring-capitalize (string)
  (let* ((len (length string))
         (new (astring-downcase string)))
    (loop for i from 0 below len
          for c = (char new i) doing
          (when (and (alpha-achar-p c)
                     (or (zerop i)
                         (not (alpha-achar-p (char new (1- i))))))
            (setf (char new i)
                  (achar-upcase c))))
    new))
