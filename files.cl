;; The source files that make up AllegroServe, in load order.
;;
;; This is the single list used by load.cl (and so the Makefile) and
;; aserve.asd.  The same list is in cl/src/sys/make.cl as well (the
;; :aserve fidefsystem), so keep that in sync.

(in-package :user)

(defparameter *aserve-files* 
    '("htmlgen/htmlgen"
      "packages"
      "macs"
      "queue"
      "main"
      "headers"
      "parse"
      "decode"
      "publish"
      "authorize"
      "log" 
      "cache"
      "client"
      "creq-stream"
      "proxy"
      "cgi"
      "chunker"
      #+include-playback "playback"   ;;; not part of production release
      ))
