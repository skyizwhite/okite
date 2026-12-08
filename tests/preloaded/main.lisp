(defpackage #:okite-preloaded-fixture/main
  (:use #:cl)
  (:import-from #:okite-preloaded)
  (:import-from #:uiop)
  #+sbcl (:import-from #:sb-posix)
  #+sbcl (:import-from #:sb-ext)
  #+ccl (:import-from #:ccl))
(in-package #:okite-preloaded-fixture/main)
