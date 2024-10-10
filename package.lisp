;;;; -*- Mode: Common-Lisp; Author: denes.cselovszky@gmail.com -*- 
                                                                              ;

(in-package #:cl-user)


(defpackage #:achar
  (:use #:cl)
  (:export #:*hu-alpha*
           #:*achar-table*
           #:alpha-achar-p
           #:achar-code
           #:code-achar
           #:achar=
           #:achar<
           #:achar-equal
           #:achar-lessp
           #:achar-upper-case-p
           #:achar-lower-case-p
           #:achar-upcase
           #:achar-downcase
           #:achar/=
           #:achar>
           #:achar<=
           #:achar>=
           #:achar-not-equal
           #:achar-greaterp
           #:achar-not-greaterp
           #:achar-not-lessp
           #:astring=
           #:astring-equal
           #:astring/=
           #:astring-not-equal
           #:astring<
           #:astring>
           #:astring<=
           #:astring>=
           #:astring-lessp
           #:astring-greaterp
           #:astring-not-greaterp
           #:astring-not-lessp
           #:astring-upcase
           #:astring-downcase
           #:astring-capitalize))
