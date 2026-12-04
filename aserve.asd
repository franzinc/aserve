;;; ASD file contributed by james anderson <james.anderson@setf.de>
(in-package :cl-user)

(unless (find-class 'asdf::cl-file nil)
  (defclass asdf::cl-file (asdf:cl-source-file) ())
  (defmethod asdf:source-file-type ((c asdf::cl-file) (s asdf:module)) "cl"))

(asdf:disable-output-translations)

;; The list of source files, *aserve-files*, is shared with load.cl.
(load (merge-pathnames "files.cl" (or *load-truename* *load-pathname*)))

(eval
 `(asdf:defsystem :aserve
    :components
    (,@(mapcar (lambda (file) `(:cl-file ,file)) *aserve-files*)
     (:static-file "README.md")
     (:static-file "license-lgpl.txt")
     (:static-file "LICENSE")
     (:static-file "load.cl")
     (:static-file "files.cl"))
    :serial t))
