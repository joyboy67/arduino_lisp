;;;; 2010-08-03 10:39:49
;;;;
;;;; Think of this as your project file.
;;;; Keep it up to date, and you can reload your project easily
;;;;  by right-clicking on it and selecting "Load Project"

(defpackage #:arduino-lisp-asd
  (:use :cl :asdf))

(in-package :arduino-lisp-asd)

(defsystem arduino-lisp
  :name "arduino-lisp"
  :version "0.1"
  :serial t
  :components ((:file "defpackage")
               (:file "arduino-commands" :depends-on ("defpackage"))
               (:file "defs" :depends-on ("arduino-commands"))
               (:file "main" :depends-on ("defs"))
               )
  :depends-on (:UTILITIES :iterate))
