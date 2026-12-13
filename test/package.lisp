;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: BAPHOMET/TEST; Base: 10 -*- file: test/package.lisp
;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :cl-user)

;;; BAPHOMET's symbols are written with the BAPHOMET: prefix here, so that
;;; they can't clash with CL-FALSIFY's.

(defpackage baphomet/test
  (:use cl cl-falsify)
  (:export #:all))

(defpackage baphomet/test-scratch
  (:use cl)
  (:documentation "Where the tests evaluate the definitions they make."))
