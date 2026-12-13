;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :cl-user)

(defpackage baphomet/asdf
  (:nicknames baphomet/sys)
  (:use cl asdf uiop))

(in-package :baphomet/asdf)

(defsystem baphomet
  :name "BAPHOMET"
  :description "Extensible, declarative, type-dispatched definition forms with consistent syntax."
  :author '("\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
            "Volkan Yazici <volkan.yazici@gmail.com>"
            "Claude (Anthropic) <noreply@anthropic.com>")
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :homepage "https://thephoeron.github.io/baphomet/"
  :source-control (:git "https://github.com/thephoeron/baphomet")
  :bug-tracker "https://github.com/thephoeron/baphomet/issues"
  :mailto "thephoeron@protonmail.com"
  :version (:read-file-form "VERSION")
  :licence "MIT"
  :depends-on (closer-mop
               trivial-types
               (:feature :sbcl (:require :sb-cltl2)))
  :serial t
  :components ((:file "packages")
               (:module type-packages
                :serial t
                :components ((:file "generic-interface")))
               (:file "types")
               (:file "canonical-forms")
               (:file "parsers")
               (:file "definer")
               (:file "options")
               (:module definition-forms
                :serial t
                :components ((:file "bindings")
                             (:file "functions")
                             (:file "macros")
                             (:file "object-system"))))
  :in-order-to ((test-op (test-op :baphomet/test)))
  :perform (load-op :after (op c)
             (provide :baphomet)
             (pushnew :baphomet *features*)))

(defsystem baphomet/test
  :description "cl-falsify test suite for BAPHOMET."
  :author "Claude (Anthropic) <noreply@anthropic.com>"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :homepage "https://thephoeron.github.io/baphomet/"
  :source-control (:git "https://github.com/thephoeron/baphomet")
  :bug-tracker "https://github.com/thephoeron/baphomet/issues"
  :mailto "thephoeron@protonmail.com"
  :version (:read-file-form "VERSION")
  :licence "MIT"
  :depends-on (baphomet
               cl-falsify)
  :serial t
  :components ((:module test
                :serial t
                :components ((:file "package")
                             (:file "test-suite")
                             (:file "types-tests")
                             (:file "utilities-tests")
                             (:file "definers-tests")
                             (:file "definition-forms-tests")
                             (:file "def-tests")
                             (:file "parsers-tests")
                             (:file "packages-tests")
                             (:file "docs-tests"))))
  :perform (test-op (op c) (uiop:symbol-call :cl-falsify :test-system "BAPHOMET/TEST:ALL")))
