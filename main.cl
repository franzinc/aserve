;; -*- mode: common-lisp; package: net.aserve -*-
;;
;; main.cl
;;
;; See the file LICENSE for the full license governing this code.

;; Description:
;;   aserve's main loop

;;- This code in this file obeys the Lisp Coding Standard found in
;;- http://www.franz.com/~jkf/coding_standards.html
;;-




(in-package :net.aserve)

(eval-when (compile) (declaim (optimize (speed 3))))

#+ignore
(check-smp-consistency)

(defparameter *aserve-version* '(1 3 98))

(eval-when (eval load)
    (require :sock)
    (require :process)
    #+(version>= 6) (require :acldns) ; not strictly required but this is preferred
)

(provide :aserve)

(defparameter *aserve-version-string*
    ;; for when we need it in string format
    (format nil "~d.~d.~d" 
	    (car *aserve-version*)
	    (cadr *aserve-version*)
	    (caddr *aserve-version*)))
	    
;;;;;;;  debug support

;; An alist of kind and the superkinds it belongs to. 
(defparameter *debug-kinds* ())

(defparameter *debug-current*  nil)	; current switches set

(defparameter *debug-stream* *initial-terminal-io*)

(defparameter *debug-format* :long)

; set to true to automatically close sockets about to be gc'ed
; open sockets should never be subject to gc unless there's a bug
; in the code leading to leaks.
(defvar *watch-for-open-sockets* t)

(defun find-kind-entry (kind)
  (find kind *debug-kinds* :key #'car))

(defun add-new-kind (kind superkinds documentation)
  (if* (find-kind-entry kind)
     then (error "Debug kind ~s already defined." kind))
  (dolist (superkind superkinds)
    (if* (null (find-kind-entry superkind))
       then (error "Can't find superkind ~s for ~s." superkind kind)))
  (push (cons kind superkinds) *debug-kinds*)
  (setf (get kind 'debug-description) documentation))

(defmacro define-debug-kind (kind superkinds documentation)
  `(add-new-kind ,kind ',superkinds ,documentation))

(define-debug-kind :all ()
  "The mother of all debug features.")

(define-debug-kind :notrap (:all)
  "If set than errors in handlers cause a break loop to be entered.")

(define-debug-kind :zoom-on-error (:all)
  "If set then print a zoom to the vhost-error-stream when an error occurs in a handler.")

(define-debug-kind :log (:all)
  "Category of features that write some kind of log.")

(define-debug-kind :xmit (:log)
  "Category of features that log the traffic between clients, servers.")

(define-debug-kind :info (:log)
  "General information.")

(define-debug-kind :client (:all)
  "Category of features that log client communication.")

(define-debug-kind :server (:all)
  "Category of features that log server communication.")

(define-debug-kind :proxy (:all)
  "Category of features that log proxy communication.")

(define-debug-kind :request (:all)
  "Category of features that log requests.")

(define-debug-kind :response (:all)
  "Category of features that log responses.")

(define-debug-kind :command (:all)
  "Category of features that log http request commands.")

(define-debug-kind :headers (:all)
  "Category of features that log request/response headers.")

(define-debug-kind :body (:all)
  "Category of features that log request/response bodies.")


(define-debug-kind :xmit-client-request-command
    (:xmit :client :request :command)
  "If set then print the client request commands.")

(define-debug-kind :xmit-client-request-headers
    (:xmit :client :request :headers)
  "If set then print the client request headers.")

(define-debug-kind :xmit-client-request-body
    (:xmit :client :request :body)
  "If set then print the client request bodies.")

(define-debug-kind :xmit-client-response-headers
    (:xmit :client :response :headers)
  "If set then print the client response headers.")

(define-debug-kind :xmit-client-response-body
    (:xmit :client :response :body)
  "If set then print the client response bodies.")


(define-debug-kind :xmit-server-request-command
    (:xmit :server :request :command)
  "If set then print the server request commands.")

(define-debug-kind :xmit-server-request-headers
    (:xmit :server :request :headers)
  "If set then print the server request headers.")

(define-debug-kind :xmit-server-request-body
    (:xmit :server :request :body)
  "If set then print the server request bodies.")

(define-debug-kind :xmit-server-response-headers
    (:xmit :server :response :headers)
  "If set then print the server response headers.")

(define-debug-kind :xmit-server-response-body
    (:xmit :server :response :body)
  "If set then print the server response bodies.")

;; These are parallell to the client and server kinds, from the point
;; of view of the proxy. That is, :xmit-proxy-client-request-command
;; is what the proxy sends on as a client to the real server.

(define-debug-kind :xmit-proxy-client-request-command
    (:xmit :proxy :client :request :command)
  "If set then print the proxy request command sent to the real server.")

(define-debug-kind :xmit-proxy-client-request-headers
    (:xmit :proxy :client :request :headers)
  "If set then print the proxy request headers sent to the real server.")

(define-debug-kind :xmit-proxy-client-request-body
    (:xmit :proxy :client :request :body)
  "If set then print the proxy request bodies sent to the real server.")

(define-debug-kind :xmit-proxy-client-response-headers
    (:xmit :proxy :client :response :headers)
  "If set then print the proxy response headers sent by the real server.")

(define-debug-kind :xmit-proxy-client-response-body
    (:xmit :proxy :client :response :body)
  "If set then print the proxy response bodies sent by the real server.")

;; What the proxy as a server sends to the real client. Note there are
;; no :xmit-proxy-server-request-* kinds, because at the time of
;; reading the request it's not yet known whether it's the going to be
;; proxied so these show up as :xmit-server-request-*.

(define-debug-kind :xmit-proxy-server-response-headers
    (:xmit :proxy :server :response :headers)
  "If set then print the proxy response headers sent to the client.")

(define-debug-kind :xmit-proxy-server-response-body
    (:xmit :proxy :server :response :body)
  "If set then print the proxy response bodies sent by the client.")

(defun expand-kinds (kinds)
  (dolist (kind kinds)
    (if* (null (find-kind-entry kind))
       then (error "Can't find kind ~s." kind)))
  (let ((kinds kinds))
    (loop for entry in (reverse *debug-kinds*)
          do (destructuring-bind (kind &rest superkinds) entry
               (when (intersection superkinds kinds)
                 (pushnew kind kinds))))
    kinds))

(defun debug-on (&rest args)
  ;; add the given debug kinds to the log list
  (if* (null args)
     then (note-debug-set)
     else (setq *debug-current*
                (union *debug-current* (expand-kinds args)))))

(defun debug-off (&rest args)
  ;; turn off the debugging
  (if* (null args)
     then (note-debug-set)
     else (setq *debug-current*
                (set-difference *debug-current* (expand-kinds args)))))

(defun note-debug-set ()
  ;; describe what debugging switches exist and if they are on
  ;; and off
  (dolist (entry (reverse *debug-kinds*))
    (destructuring-bind (kind &rest superkinds) entry
      (format t "~40s ~4a~%    ~a~%~a"
              kind
              (if* (member kind *debug-current*)
                 then "on"
                 else "off")
              (get kind 'debug-description)
              (if* superkinds
                 then (format nil "    (parent categories: ~{~s~^, ~})~%"
                                  superkinds)
                 else "")))))


(defun format-debug-message (kind stream format args)
  (declare (ignore kind))
  (apply #'format stream format args))

(defmacro if-debug-action (kind &body body)
  ;; only do if the debug value is high enough
  `(if* (member ,kind *debug-current* :test #'eq)
      then ,@body))

;; For logging bodies (and also to nicely accumulate multiple debug
;; messages of the same kind into a single one, we need
;; with-output-to-buffer that supports growable arrays which was first
;; available as a patch to acl 8.2. If that feature is not supported
;; in the lisp, we print an explanatory message to *error-output* and
;; go on without being able to log dynamically computed bodies (i.e.
;; those that aren't published files). Also, since accumulation
;; doesn't work, one can have several entries for the same logical
;; thing.
(eval-when (:compile-toplevel)
  (defparameter *with-output-to-buffer-can-grow-array*
    (null (nth-value 1 (ignore-errors
                        (compile nil '(lambda ()
                                       (with-output-to-buffer (s)))))))))

#+#.(cl:if net.aserve::*with-output-to-buffer-can-grow-array* '(and) '(or))
(progn
  ;; An alist that maps debug kinds to streams. See
  ;; maybe-accumulate-log.
  (defvar *accumulating-kinds-and-streams* ())

  (defun accumulator-stream-for-kind (kind)
    (cdr (assoc kind *accumulating-kinds-and-streams*)))

  (defmacro debug-format (kind format &rest args)
    ;; do the format to *debug-stream* if the kind of this info
    ;; is matched by the value of *debug-current*
    `(if-debug-action ,kind
       (let ((accumulator-stream (accumulator-stream-for-kind ,kind)))
         (if accumulator-stream
             (format accumulator-stream ,format ,@args)
             (log1 ,kind :info (format-debug-message ,kind nil ,format
                                                     (list ,@args)))))))

  (defmacro maybe-accumulate-log ((debug-action sink) &body body)
  (let ((debug-output-stream (gensym "debug-output-stream"))
        (tag (gensym "tag"))
        (%sink (gensym "sink")))
    `(flet ((body ()
              ,@body))
       (let ((,%sink ,sink))
         (catch ',tag
           (or (if-debug-action ,debug-action
                 (with-output-to-buffer (,debug-output-stream)
                   (unwind-protect
                        (let ((*accumulating-kinds-and-streams*
                                (or (if-debug-action ,debug-action
                                      (cons (cons ,debug-action
                                                  ,debug-output-stream)
                                            *accumulating-kinds-and-streams*))
                                    *accumulating-kinds-and-streams*)))
                          (throw ',tag (body)))
                     (let ((string (multiple-value-bind (buffer length)
                                       (get-output-stream-buffer
                                        ,debug-output-stream)
                                     (octets-to-string
                                      buffer :end length
                                      :external-format :octets))))
                       (if (functionp ,%sink)
                           (funcall ,%sink string)
                           (debug-format ,debug-action ,%sink string))))))
               (body))))))))

;; This doesn't accumulate at all. It's a bandaid for lisps without a
;; with-output-to-buffer capable of growing buffers.
#-#.(cl:if net.aserve::*with-output-to-buffer-can-grow-array* '(and) '(or))
(progn
  (format
   *error-output*
   "NOTE: This lisp does not support with-output-to-buffer with growable arrays.
Logging dynamically computed bodies will not be possible and headers, bodies
will be logged with one log entry per line in some cases.")

  (defvar *accumulating-kinds-and-sinks* ())

  (defun accumulator-sink-for-kind (kind)
    (cdr (assoc kind *accumulating-kinds-and-sinks*)))

  (defmacro debug-format (kind format &rest args)
    ;; do the format to *debug-stream* if the kind of this info
    ;; is matched by the value of *debug-current*
    `(if-debug-action ,kind
       (let ((accumulator-sink (accumulator-sink-for-kind ,kind))
             (message (format-debug-message ,kind nil ,format
                                            (list ,@args))))
         (if* (functionp accumulator-sink)
            then (let ((*accumulating-kinds-and-sinks*
                         (remove ,kind *accumulating-kinds-and-sinks*
                                 :key #'car)))
                   (funcall accumulator-sink message))
            else (log1 ,kind :info (format nil (or accumulator-sink "~a")
                                               message))))))

  (defmacro maybe-accumulate-log ((debug-action sink) &body body)
    (let ((tag (gensym "tag"))
          (%sink (gensym "sink")))
      `(flet ((body ()
                ,@body))
         (let ((,%sink ,sink))
           (catch ',tag
             (or (if-debug-action ,debug-action
                   (let ((*accumulating-kinds-and-sinks*
                           (or (if-debug-action ,debug-action
                                 (cons (cons ,debug-action ,%sink)
                                       *accumulating-kinds-and-sinks*))
                               *accumulating-kinds-and-sinks*)))
                     (throw ',tag (body))))
                 (body))))))))

(defmacro format-dif (kind &rest args)
  ;; do the format and also do the same format to the 
  ;; debug stream if the given debug keyword is set
  `(progn (format ,@args)
          (debug-format ,kind ,@(cdr args))))

(defun check-for-open-socket-before-gc (socket)
  (if* (open-stream-p socket)
     then (logmess 
	   (let ((*print-readably* nil)
                 (socket:*print-hostname-in-stream* nil)
                 )
	     ;; explicitly binding *print-readably* nil in order to avoid
	     ;; a printer crash if the finalization is run in a thread
	     ;; with, say, with-standard-io-syntax that binds *print-readably*
             ;; true.
             ;;
             ;; bug25695
             ;; Bind *print-hostname-in-stream* to nil so that we don't
             ;; invoke acldns which may have been interrupted by this gc
             ;; while it held a lock that we'll need to acquire to
             ;; complete the hostname lookup (thus resulting in a deadlock)
             ;; (see ensure-nameserver-queue-process-started).
	     (format nil 
		     "socket ~s is open yet is about to be gc'ed. It will be closed" 
		     socket)))
	  (ignore-errors (close socket))))


;;;;;;;;;;; end debug support ;;;;;;;;;;;;


;; foreign function imports
#+unix
(progn 
    (ff:def-foreign-call (setuid "setuid") ((x :int)) :returning :int)
    (ff:def-foreign-call (setgid "setgid") ((x :int)) :returning :int)
    (ff:def-foreign-call (getpid "getpid") (:void) :returning :int)
    (ff:def-foreign-call (unix-fork "fork") (:void) :returning :int)
    (ff:def-foreign-call (unix-kill "kill") ((pid :int) (sig :int))
      :returning :int)
    
)


;; more specials
(defvar-mp *max-socket-fd* nil) ; set this to 0 to enable tracking and logging of
                             ; the maximum fd returned by accept-connection
(defvar *aserve-debug-stream* nil) ; stream to which to seen debug messages
(defvar *debug-connection-reset-by-peer* nil) ; true to signal these too
(defvar *default-aserve-external-format* :latin1-base) 
(defvar *worker-request*)  ; set to current request object
(defvar *request-buffer*) ; per-thread request line buffer, see get-request-buffer

(defvar *read-request-timeout* 20)
(defvar *read-request-body-timeout* 60)
(defvar *http-header-read-timeout* 60) ; seconds for complete header read

(defvar *http-response-timeout* 
    #+io-timeout 300 ; 5 minutes for timeout if we support i/o timeouts
    #-io-timeout 120 ; 2 minutes if we use this for i/o timeouts too.
    )

(defvar *http-io-timeout* 120
  "The number of seconds that a read or write to the socket can be
blocked before we give up and assume the client on the other side has
died. Use nil to specify no timeout.")

(defvar *http-free-worker-timeout* 3
  "Number of seconds to wait for a free worker thread.")



(defvar *enable-keepalive* nil
  "If true turn on keepalive for all sockets created. If an integer then also
set the time of the first keepalive packet to be that many seconds
after the connection goes idle")

(defmacro wrap-enable-keepalive (&body body)
  ;; the body will return a socket. 
  ;; We enable keepalive if *enable-keepalive* is true
  (let ((gs (gensym)))
    `(let ((,gs (progn ,@body)))
       (enable-keepalive ,gs)
       ,gs)))
        
  

; usually set to the default server object created when aserve is loaded.
; users may wish to set or bind this variable to a different server
; object so it is the default for publish calls.
; Also bound to the current server object in accept threads, thus
; user response functions can use this to find the current wserver object.
(defvar *wserver*)   


; type of socket stream built.
; :hiper is possible in acl6
(defvar *socket-stream-type* 
    #+(and allegro (version>= 6)) :hiper
    #-(and allegro (version>= 6)) :stream
)

;; specials from other files
(defvar *header-block-sresource*)
(defvar *header-index-sresource*)
(defvar *header-keyword-array*
    ;; indexed by header-number, holds the keyword naming this header
    )

(defvar *not-modified-entity*) ; used to send back not-modified message

(defvar-mp *thread-index*  0)      ; globalcounter to gen process names

(defvar *log-wserver-name* nil)

;; set when we detect an http request has been sent 
;; to a port configured for ssl
(defvar *http-request-ssl-port* nil)

;;;;;;;;;;;;;  end special vars

(defclass wserver (lockable-object)
  ;; all the information contained in a web server
  (
   ;;
   ;;-- user visible slots --
   ;; (accessors exported)
   
   (socket 		;; listening socket 
    :initform nil
    :initarg :socket
    :accessor wserver-socket)

   ;; This was never used. We'll leave it in place for backward
   ;; compatiblity.
   ;; We now use a global *enable-keepalive* variable which applies
   ;; to both the server and client.
   (enable-keep-alive ;; Set to nil or the timeout used by keep-alive
    :initform *http-header-read-timeout*
    :initarg :enable-keep-alive
    :accessor wserver-keep-alive-timeout)
     
   (enable-chunking  ;; do chunking if it's possible
    :initform nil
    :initarg :enable-chunking
    :accessor wserver-enable-chunking)

   (enable-compression  ;; do compression if it's possible
    :initform (member :zlib-deflate *features*)
    :initarg :enable-compression
    :accessor wserver-enable-compression)
   
   (compression-file-types
    ;; list of file types and they type of compression 
    ;; they imply
    :initform '(("gz" . :gzip))
    :accessor wserver-compression-file-types)
   
   (locators
    ;; list of locators objects in search order
    :initform (list (make-instance-locator-exact+name :exact)
		    (make-instance-locator-prefix+name :prefix)) 
    :accessor wserver-locators)

   (filters
    ;; if non nil is is a list of functions
    ;; of one arg (a request object) 
    ;; to be called before looking for a locator.  This function can
    ;; modify the request if it feels like it.
    :initform nil
    :accessor wserver-filters)
   
   (logger
    ;; on opaque object that's passed to log1* on which it can
    ;; dispatch
    :initarg :logger
    :initform t
    :accessor wserver-logger)

   (log-function
    ;; function to call after the request is done to 
    ;; do the logging
    :initarg :log-function
    :initform nil			; no logging initially
    :accessor wserver-log-function)

   (log-stream
    ;; place for log-function to store stream to log to if
    ;; it makes sense to do so.  
    :initarg :log-stream
    :initform *initial-terminal-io*
    :accessor wserver-log-stream)

   (accept-hook
    ;; if non-nil the function to call passing the socket about to be
    ;; processed by aserve, and charged with returning the socket to
    ;; process
    :initarg :accept-hook
    :initform nil
    :accessor wserver-accept-hook)

   (external-format
    ;; used to bind *default-aserve-external-format* in each thread
    :initarg :external-format
    :initform :latin1-base
    :accessor wserver-external-format)

   (vhosts
    ;; map names to vhost objects
    :initform (make-hash-table :test #'equalp)
    :accessor wserver-vhosts)
   
   (default-vhost
       ;; vhost representing situations with no virtual host
       :initarg :default-vhost
     :initform (make-instance-vhost-0)
     :accessor wserver-default-vhost)

   (response-timeout
    ;; seconds a response is allowed to take before it gives up
    :initarg :response-timeout
    :initform *http-response-timeout*
    :accessor wserver-response-timeout)
   
   (io-timeout
    ;; seconds an I/O operation to an http client is allowed to take
    ;; before an error is signalled.  This is only effective on
    ;; acl6.1 or newer.
    :initarg :io-timeout
    :initform *http-io-timeout*
    :accessor wserver-io-timeout)

   (header-read-timeout
    ;; max time to read headers
    :initarg :header-read-timeout
    :initform *http-header-read-timeout*
    :accessor wserver-header-read-timeout)

   (free-worker-timeout
    ;; time to wait for a free worker thread
    :initform *http-free-worker-timeout*
    :initarg :free-worker-timeout
    :accessor wserver-free-worker-timeout)
   
   (max-content-length
    ;; maximum Content-Length we'll read
    ;; nil means no limit
    :initform nil
    :initarg :max-content-length
    :accessor wserver-max-content-length)

   (max-request-line
    ;; maximum length in characters of a request line; a longer one
    ;; gets a 414 (URI Too Long) response.  nil means no limit
    :initform 8192
    :initarg :max-request-line
    :accessor wserver-max-request-line)
   
   ;;
   ;; -- internal slots --
   ;;
   
   (terminal-io  ;; stream active when we started server
    :initform *terminal-io*
    :initarg  :terminal-io
    :accessor wserver-terminal-io)
   
   (worker-threads  ;; list of threads that can handle http requests
    :initform nil
    :accessor wserver-worker-threads)

   (free-worker-threads
    :initform (make-queue-with-timeout)
    :accessor wserver-free-worker-threads)
   
   (free-workers    ;; estimate of the number of workers that are idle
    :initform 0
    :accessor wserver-free-workers)

   (n-workers
    :initform 0
    :accessor wserver-n-workers)

   (max-n-workers
    :initform nil
    :initarg :max-n-workers
    :reader wserver-max-n-workers)
     
   (accept-thread   ;; thread accepting connetions and dispatching
    :initform nil
    :accessor wserver-accept-thread)

   (log-thread  ;; thread writing the access log, or nil to write directly
    :initform nil
    :accessor wserver-log-thread)

   (log-thread-done  ;; gate opened when the log thread exits
    :initform nil
    :accessor wserver-log-thread-done)

   (log-pending  ;; cons whose car is the list of access log lines
		 ;; waiting for the log thread, newest first
    :initform (list nil)
    :reader wserver-log-pending)

   (log-gate  ;; opened to wake the log thread
    :initform (mp:make-gate nil)
    :reader wserver-log-gate)

   (log-room  ;; closed while workers wait for room in the pending list
    :initform (mp:make-gate t)
    :reader wserver-log-room)

   (log-pending-count  ;; cons whose car is the number of lines waiting
    :initform (list 0)
    :reader wserver-log-pending-count)

   (link-scan-threads  ;; threads scanning cached entries for links
    :initform nil
    :accessor wserver-link-scan-threads)
   
   (uri-scan-threads  ;; list of uri scanning processes
    :initform nil
    :accessor wserver-uri-scan-threads)
   
   (invalid-request
    ;; entity to invoke given a request that can't be
    ;; satisfied
    :initform nil			; will build on demand if not present
    :accessor wserver-invalid-request)
   
   (denied-request
    ;; entity to invoke given a request that was denied
    :initform nil			; will build on demand if not present
    :accessor wserver-denied-request)
   
   (ipaddrs
    ;; list of the ip addresses by which this wserver has been contacted
    :initform nil
    :accessor wserver-ipaddrs
    )
   
   (pcache
    ;; proxy cache
    :initform nil
    :accessor wserver-pcache)

   (proxy-control
    ;; nil o proxy-control object if we want to 
    ;; filter which proxies are allowed
    :initform nil
    :accessor wserver-proxy-control)
   
   (shutdown-hooks
    ;; list of functions to call, passing this wserver object as an arg
    ;; when the server shuts down
    :initform nil
    :accessor wserver-shutdown-hooks)
   
   (ssl
    :initform nil
    :initarg :ssl
    :accessor wserver-ssl)

   (name
    :initform (format nil "w~d" (atomic-incf *thread-index*))
    :initarg :name
    :reader wserver-name)
   
   (redirect-http-to-ssl
    ;; record the value of this option to net.aserve:start
    :initform nil
    :initarg :redirect-http-to-ssl
    :accessor wserver-redirect-http-to-ssl)

   ;; The following 3 used to be global variables, but logically they need to
   ;; be specific to each server instance.
   (debug-connection-reset-by-peer
    :initarg :debug-connection-reset-by-peer
    :initform *debug-connection-reset-by-peer*
    :accessor wserver-debug-connection-reset-by-peer)
   (read-request-timeout
    :initarg :read-request-timeout
    :initform *read-request-timeout*
    :accessor wserver-read-request-timeout)
   (read-request-body-timeout
    :initarg :read-request-body-timeout
    :initform *read-request-body-timeout*
    :accessor wserver-read-request-body-timeout)))



(defmethod print-object ((wserver wserver) stream)
  (print-unreadable-object (wserver stream :type t :identity t)
    (format stream "port ~a" 
	    (let ((sock (wserver-socket wserver)))
	      (if* sock 
		 then (socket:local-port sock)
		 else "-no socket-")))))

(defmethod incf-free-workers ((wserver wserver) count)
  (with-locked-object (wserver :non-smp :without-interrupts)
    (incf (wserver-free-workers wserver) count)))

;;;;; virtual host class
(defclass vhost ()
  ((log-stream :accessor vhost-log-stream
	       :initarg :log-stream
	       :initform (ensure-stream-lock *initial-terminal-io*))
   (error-stream :accessor vhost-error-stream
		 :initarg :error-stream
		 :initform (ensure-stream-lock *initial-terminal-io*))
   (names :accessor vhost-names
	  :initarg :names
	  :initform nil)
   
   ; vhost specific filters, see wserver-filters for doc
   (filters :accessor vhost-filters
	    :initarg :filters
	    :initform nil)

   ; property list for users to store per-vhost specific info
   (plist  :accessor vhost-plist
	   :initarg :plist
	   :initform nil)
   ))

;; Mention class in make-instance after class def to avoid bug24329.
(defun make-instance-vhost-0 ()
  (make-instance 'vhost))

(defmethod print-object ((vhost vhost) stream)
  (print-unreadable-object (vhost stream :type t :identity t)
    (format stream "~{ ~a~}"
	    (let ((names (vhost-names vhost)))
	      (if* (or (null names) (consp names)) 
		 then names
		 else (list names))))))


;;;;;; macros 

(defmacro with-http-response ((req ent
			       &key timeout
				    (check-modified t)
				    (response '*response-ok*)
				    content-type
				    format
				    trailers
				    )
			      &body body)
  ;;
  ;; setup to response to an http request
  ;; do the checks that can shortciruit the request
  ;;
  (let ((g-req (gensym))
	(g-ent (gensym))
	(g-timeout (gensym))
	(g-format (gensym))
	(g-check-modified (gensym))
	(g-trailers (gensym))
	)
    `(let* ((,g-req ,req)
	    (,g-ent ,ent)
	    (,g-format ,format)
	    (,g-timeout ,(or timeout 
			     
			     `(or
			       (entity-timeout ,g-ent)
			       (wserver-response-timeout *wserver*))))
	    (,g-check-modified ,check-modified)
	    (,g-trailers ,trailers)
	    )
       (excl:with-unreachable-code-allowed
	   (catch 'with-http-response
					;(format t "timeout is ~d~%" ,g-timeout)
	     (if* ,g-trailers then (check-trailers-ok ,g-req ,g-trailers))
	     (compute-strategy ,g-req ,g-ent ,g-format)
	     (up-to-date-check ,g-check-modified ,g-req ,g-ent)
	     (mp::with-timeout ((if* (and (fixnump ,g-timeout) ; ok w-t
					  (> ,g-timeout 0))
				   then ,g-timeout
				   else 9999999)
				(timedout-response ,g-req ,g-ent))
	       ,(if* response
		   then `(setf (request-reply-code ,g-req) ,response))
	       ,(if* content-type
		   then `(setf (request-reply-content-type ,g-req) ,content-type)
		   else `(setf (request-reply-content-type ,g-req) (content-type ,g-ent)))
	       ,@body
	       ))))))


#+(and allegro (version>= 6 0))
(defun warn-if-crlf (external-format)
  (let ((ef (find-external-format external-format)))
    (if* (not (eq (crlf-base-ef ef) ef))
       then (warn "~
External-format `~s' passed to make-http-client-request filters line endings.
Problems with protocol may occur." (ef-name ef)))))

(defun check-external-format (external-format)
  (declare (ignorable external-format))
  #+(and allegro (version>= 6 0 pre-final 1))
  (if* (and (streamp *html-stream*)
            (not (eq external-format
                     (stream-external-format *html-stream*))))
     then (warn-if-crlf external-format)
          (setf (stream-external-format *html-stream*)
                external-format)))

(defmacro with-http-body ((req ent
			   &key headers 
				(external-format 
				 '*default-aserve-external-format*))
			  &body body)
  (declare (ignorable external-format))
  (let ((g-req (gensym))
	(g-ent (gensym))
	(g-headers (gensym))
	(g-external-format (gensym))
	(g-old-request-reply-stream (gensym)))
    (declare (ignorable g-old-request-reply-stream))
    `(let ((,g-req ,req)
	   (,g-ent ,ent)
	   (,g-headers ,headers)
	   #+(and allegro (version>= 6 0 pre-final 1))
	   (,g-external-format (find-external-format ,external-format))
	   )
       (declare (ignorable ,g-req ,g-ent ,g-external-format))
        
       (compute-response-stream ,g-req ,g-ent)
       (excl:with-unreachable-code-allowed
	 (if* (entity-headers ,g-ent)
	    then (bulk-set-reply-headers ,g-req (entity-headers ,g-ent)))
	 (if* ,g-headers
	    then (bulk-set-reply-headers ,g-req ,g-headers)))
       (send-response-headers ,g-req ,g-ent :pre)
       (if* (not (member :omit-body (request-reply-strategy ,g-req) 
                         :test #'eq))
          then #+#.(cl:if net.aserve::*with-output-to-buffer-can-grow-array* '(and) '(or))
               (if* (member :xmit-server-response-body *debug-current*)
                  then (maybe-accumulate-log (:xmit-server-response-body "~s")
                         (let ((,g-old-request-reply-stream
                                 (request-reply-stream ,g-req)))
                           (unwind-protect
                                (let ((*html-stream*
                                        (make-broadcast-stream
                                         (accumulator-stream-for-kind
                                          :xmit-server-response-body)
                                         (request-reply-stream ,g-req))))
                                  (check-external-format ,g-external-format)
                                  (setf (request-reply-stream ,g-req)
                                        *html-stream*)
                                  ,@body)
                             (setf (request-reply-stream ,g-req)
                                   ,g-old-request-reply-stream))))
                  else (let ((*html-stream* (request-reply-stream ,g-req)))
                         (check-external-format ,g-external-format)
                         ,@body))
               #-#.(cl:if net.aserve::*with-output-to-buffer-can-grow-array* '(and) '(or))
               (let ((*html-stream* (request-reply-stream ,g-req)))
                 (check-external-format ,g-external-format)
                 ,@body))
       
       (if* (member :keep-alive (request-reply-strategy ,g-req) :test #'eq)
	  then ; force the body to be read so we can continue
	       (drain-request-body ,g-req))
       (send-response-headers ,g-req ,g-ent :post))))
			  


; safe versions during multiprocessing

;; atomic-incf and atomic-decf macro definitions moved to aserve/macs.cl

;;;;;;;;; end macros

	       
       


(eval-when (compile load eval)
  ;; these are the common headers and are stored in slots in 
  ;; the objects
  ;; the list consists of  ("name" . name)
  ;; where name is symbol naming the accessor function
  (defparameter *fast-headers*
      (let (res)
	(dolist (name '(:connection
			:date
			:transfer-encoding
			:accept
			:host
			:user-agent
			:content-length))
	  (push (list name   ;; keyword symbol name
		      (read-from-string (format nil "reply-~a" name)) ;; symbol name
		      ;; accessor name
		      (read-from-string 
			    (format nil "request-header-~a" name))) res))
	res))
  
  (defparameter *fast-reply-headers*
      ;; list of headers for the reply that at stored in slots of
      ;; the http request object
      (let (res)
	(dolist (name '(:date
			:content-type
			:content-length))
	  (push (list name   ;; string name
		      
		      ;; symbol naming slot
		      (read-from-string 
		       (concatenate 'string (symbol-name :reply-) 
				    (string name)))
		      
		      ;; accessor name
		      (read-from-string 
			    (format nil "request-reply-~a" name))) res))
	res))
  
  )

    
	


(defmacro header-slot-value (req name)
  ;; name is a keyword symbol naming the header value.
  ;; retrive the slot's value from the http-request req req.
  (let (ent)
    (if* (stringp name)
       then (header-name-error name))
    (if* (setq ent (assoc name *fast-headers* :test #'eq))
       then ; has a fast accesor
	    `(or (,(third ent) ,req)
		 (setf (,(third ent) ,req)
		    (header-buffer-req-header-value ,req ,name)
		       ))
       else ; must get it from the alist
	    `(header-slot-value-other ,req ,name))))

(defun header-slot-value-other (req name)
  ;; handle out of the the 'extra' headers
  (let ((ent (assoc name (request-headers req) :test #'eq)))
    (if* ent
       then (cdr ent)
       else (let ((ans (header-buffer-req-header-value req name)))
	      (push (cons name ans) (request-headers req))
	      ans))))
      



(defsetf header-slot-value (req name) (newval)
  ;; set the header value regardless of where it is stored
  (let (ent)
    (if* (stringp name)
       then (header-name-error name))
    (if* (setq ent (assoc name *fast-headers* :test #'eq))
       then `(setf (,(third ent) ,req) ,newval)
       else (let ((genvar (gensym))
		  (nreq (gensym)))
	      `(let* ((,nreq ,req)
		      (,genvar (assoc ,name (request-headers ,nreq) 
				      :test #'eq)))
		 (if* (null ,genvar)
		    then (push (setq ,genvar (cons ,name nil))
			       (request-headers ,nreq)))
		 (setf (cdr ,genvar) ,newval))))))

(defmacro reply-header-slot-value (req name)
  ;; name is a string naming the header value (all lower case)
  ;; retrive the slot's value from the http-request req req.
  (let (ent)
    (if* (stringp name)
       then (header-name-error name))
    (if* (setq ent (assoc name *fast-reply-headers* :test #'eq))
       then ; has a fast accesor
	    `(,(third ent) ,req)
       else ; must get it from the alist
	    `(cdr (assoc ,name (request-reply-headers ,req) :test #'eq)))))

(defsetf reply-header-slot-value (req name) (newval)
  ;; set the header value regardless of where it is stored
  (let (ent)
    (if* (stringp name)
       then (header-name-error name))
    (if* (setq ent (assoc name *fast-reply-headers* :test #'eq))
       then `(setf (,(third ent) ,req) ,newval)
       else (let ((genvar (gensym))
		  (nreq (gensym)))
	      `(let* ((,nreq ,req)
		      (,genvar (assoc ,name (request-reply-headers ,nreq) 
				      :test #'eq)))
		 (if* (null ,genvar)
		    then (push (setq ,genvar (cons ,name nil))
			       (request-reply-headers ,nreq)))
		 (setf (cdr ,genvar) ,newval))))))


(defun header-name-error (name)
  (error "You attempted to reference header ~s.  Headers are now named
by keyword symbols and not by strings"
	 name))

(defmacro header-slot-value-integer (req name)
  ;; if the header value exists and has an integer value
  ;; return two values: the value of the integer and t
  ;; else return nil
  
  `(header-decode-integer (header-slot-value ,req ,name)))



    


(defclass http-header-mixin ()
  ;; List of all the important headers we can see in any of the protocols.
  ;; 
  #.(let (res)
      ;; generate a list of slot descriptors for all of the 
      ;; fast header slots
      (dolist (head *fast-headers*)
	(push `(,(third head) :accessor ,(third head) 
			    :initform nil
			    :initarg
			    ,(intern (symbol-name (second head)) :keyword))
	      res))
      res))
   
	   
	   
   







(defclass http-request (http-header-mixin)
  ;;
  ;; incoming request and information about the reply we send to it
  ;;
  (
   ;;
   ;; -- external slots --
   ;;  (accessors exported)
   
   (method  ;; keyword giving the command in this request :get .. etc.
    :initarg :method
    :accessor request-method)
   
   (uri  ;; uri object holding the current request with the scheme, host
         ;; and port filled in.
    :initarg :uri
    :accessor request-uri)

   (raw-uri  ;; uri object holding the actual uri from the command
    :initarg :raw-uri
    :accessor request-raw-uri)

   (decoded-uri-path
    :initarg :decoded-uri-path
    :accessor request-decoded-uri-path)
   
   (protocol ;; symbol naming the http protocol  (e.g. :http/1.0)
    :initarg :protocol
    :reader request-protocol)
   
   (protocol-string ;; string naming the protcol requested
    :initarg :protocol-string
    :reader request-protocol-string)
   
   (socket ;; the socket we're communicating through
    :initarg :socket
    :accessor request-socket)
   
   (wserver ;; wserver object for web server this request came to
    :initarg :wserver
    :reader request-wserver)
   
   (raw-request  ;; the actual command line from the browser
    :initarg :raw-request
    :reader request-raw-request)
   
   (vhost  ;; the virtual host to which this request is directed
    :initarg :vhost
    :initform (wserver-default-vhost *wserver*)
    :accessor request-vhost)
   
   ;;
   ;; -- internal slots --
   ;;
   
   (query-alist 
    ;; list of conses (name . value) for the query part of the 
    ;; current uri.  This slot is filled in when information
    ;; is first requested by  the  request-query function
    :initform :empty
    :accessor request-query-alist)
   
   
   (headers ;; alist of headers *not* stored in slots
    ;* use header-slot-value to retrieve header values 
    ;  rather than looking here since not all headers are stored 
    ;  here
    :initform nil
    :accessor request-headers)

   (header-block  ;; *header-block-sresource* object
    :initform nil
    :accessor request-header-block)
    
   (request-body 
    ;; if we've read the request body then this
    ;; is the string holding it.
    :initform nil
    :accessor request-request-body)

   (body-too-large
    ;; the request-body-too-large condition if reading the request
    ;; body was abandoned because it exceeded wserver-max-content-length.
    ;; The unread part of the body is still on the socket so the
    ;; connection can't be reused.
    :initform nil
    :accessor request-body-too-large-p)

   
   
   ;; response
   (reply-code   ;; one of the *response-xx* objects
    :initform nil
    :accessor request-reply-code)
   
   (request-date	; when the request came in 
    :initform 0
    :accessor request-request-date)
   
   (request-microtime      ; microsecond time when request came in
    :initform 0
    :accessor request-request-microtime)
   
   (reply-date
    :initform (get-universal-time)	  ; when we're responding
    :accessor request-reply-date)
   
   (reply-microtime	 ; microsecond time when reply done
    :initform 0
    :accessor request-reply-microtime)
   
   (reply-headers  ;; alist of headers to send out
    :initform nil
    :accessor request-reply-headers)
   
   (reply-trailers
    :initform nil
    :accessor request-reply-trailers)
   
   (reply-content-type ;; mime type of the response
    :initform nil
    :accessor request-reply-content-type)
   
   (reply-stream   ;; stream to which to send response
    :initform nil
    :initarg :reply-stream
    :accessor request-reply-stream)
   
   (reply-content-length
    :initform nil  ;; nil means "i don't know"
    :accessor request-reply-content-length)
   
   (reply-strategy  ;; list of strategy objects
    :initform nil
    :accessor request-reply-strategy)
   
   (reply-plist    ;; general stuff in a property list form
    :initform nil
    :accessor request-reply-plist)

   (reply-protocol-string
    ;; A web server announces the highest minor level of the 
    ;; major level of the protocol that was requested by the client.
    ;; Thus for now we're always http/1.1
    :initform "HTTP/1.1"
    :accessor request-reply-protocol-string)

   (has-expect-continue :accessor request-has-continue-expectation
			:initform nil)
  
   (seized
    ;; true if a client has taken control of
    ;; the request and process-connection should
    ;; do no more work
    :initform nil
    :accessor request-seized)

   (redirect-to
    ;; set if we want to redirect to this location
    ;; before even looking for a handler for this req
    :initform nil
    :accessor request-redirect-to)
   ))


(defstruct (response (:constructor make-resp (number desc)))
  number
  desc)

;; 1xx
(defparameter *response-continue* (make-resp 100 "Continue"))
(defparameter *response-switching-protocols*
    (make-resp 101 "Switching Protocols"))
;; 2xx
(defparameter *response-ok* (make-resp 200 "OK"))
(defparameter *response-created* (make-resp 201 "Created"))
(defparameter *response-accepted* (make-resp 202 "Accepted"))
(defparameter *response-non-authoritative-information*
    (make-resp 203 "Non-Authoritative Information"))
(defparameter *response-no-content* (make-resp 204 "No Content"))
;; 6.3.6.  205 Reset Content
(defparameter *response-partial-content* (make-resp 206 "Partial Content"))
;; 3xx
(defparameter *response-multiple-choices* 
    (make-resp 300 "Multiple Choice"))
(defparameter *response-moved-permanently*
    (make-resp 301 "Moved Permanently"))
(defparameter *response-found* (make-resp 302 "Found"))
(defparameter *response-see-other* (make-resp 303 "See Other"))
(defparameter *response-not-modified* (make-resp 304 "Not Modified"))
;; 305 is deprecated.
;; 306 is reserved and unused.
(defparameter *response-temporary-redirect*
    (make-resp 307 "Temporary Redirect"))
;; 4xx
(defparameter *response-bad-request* (make-resp 400 "Bad Request"))
(defparameter *response-unauthorized* (make-resp 401 "Unauthorized"))
;; 6.5.2.  402 Payment Required
(defparameter *response-forbidden* (make-resp 403 "Forbidden"))
(defparameter *response-not-found* (make-resp 404 "Not Found"))
(defparameter *response-method-not-allowed*
    (make-resp 405 "Method Not Allowed"))
(defparameter *response-not-acceptable* (make-resp 406 "Not acceptable"))
(defparameter *response-proxy-unauthorized* (make-resp 407 "Proxy Authentication Required"))
(defparameter *response-request-timeout* (make-resp 408 "Request Timeout"))
(defparameter *response-conflict* (make-resp 409 "Conflict"))
(defparameter *response-gone* (make-resp 410 "Gone"))
;; 6.5.10.  411 Length Required
(defparameter *response-precondition-failed*
    (make-resp 412 "Precondition failed"))
;; 6.5.11.  413 Payload Too Large
(defparameter *response-uri-too-long* (make-resp 414 "URI Too Long"))
(defparameter *response-unsupported-media-type*
    (make-resp 415 "Unsupported media type"))
;; 416 response text should be "Range not satisfiable" per rfc7233
(defparameter *response-requested-range-not-satisfiable*
    (make-resp 416 "Range not satisfiable"))
(defparameter *response-expectation-failed*
    (make-resp 417 "Expectation Failed"))
;; 418-425 unused
(defparameter *response-upgrade-required*
    (make-resp 426 "Upgrade Required"))
;; rfc6585
(defparameter *response-request-header-fields-too-large*
    (make-resp 431 "Request Header Fields Too Large"))
;; 5xx
(defparameter *response-internal-server-error*
    (make-resp 500 "Internal Server Error"))
(defparameter *response-not-implemented* (make-resp 501 "Not Implemented"))
;; 6.6.3.  502 Bad Gateway
(defparameter *response-service-unavailable*
    (make-resp 503 "Service unavailable"))
;; 6.6.5.  504 Gateway Timeout

(defparameter *responses*
    (list *response-continue*
          *response-switching-protocols*
	  *response-ok*
	  *response-created*
	  *response-accepted*
	  *response-non-authoritative-information*
	  *response-no-content*
	  *response-partial-content*
	  *response-moved-permanently*
	  *response-found*
	  *response-see-other*
	  *response-not-modified*
	  *response-temporary-redirect*
	  *response-bad-request*
	  *response-unauthorized*
          *response-forbidden*
	  *response-not-found*
	  *response-method-not-allowed*
          *response-not-acceptable*
	  *response-request-timeout*
          *response-conflict*
          *response-precondition-failed*
          *response-uri-too-long*
          *response-unsupported-media-type*
	  *response-requested-range-not-satisfiable*
	  *response-expectation-failed*
          *response-upgrade-required*
          *response-request-header-fields-too-large*
	  *response-internal-server-error*
	  *response-not-implemented*
          *response-service-unavailable*
	  ))

(defvar *crlf* (make-array 2 :element-type 'character :initial-contents
			   '(#\return #\linefeed)))

;; Set this as a variable so that the header can be suppressed (by setting this
;; to "") to make security scanners happy.
(defvar *server-fmt* "Server: AllegroServe/~a~a")



				    
			      
(defun start (&key (port 80 port-p) 
		   host
		   (listeners 5)
                   max-listeners
		   (chunking t)
		   (keep-alive t)
		   (server *wserver*)
		   debug      ; set debug level
		   setuid
		   setgid
		   proxy
		   proxy-proxy ; who if anyone the proxy proxies to
		   cache       ; enable proxy cache
		   restore-cache ; restore a proxy cache
		   debug-stream  ; stream to which to send debug messages
		   accept-hook
		   ssl		 ; enable ssl
		   ssl-args	 ; plist of make-ssl-server-stream args
                   ; overrides other ssl args when specified
		   ssl-key       ; File containing private key. 
		   ssl-password  ; for ssl: pswd to decode priv key
		   ssl-method	 ; protocols for ssl server
		   test-ssl      ; test ssl cert on startup
                   http-on-ssl-port  ; if true allow http connection to ssl socket
                   redirect-http-to-ssl ; only if http-on-ssl-port is true also
		   verify
		   ca-file
		   ca-directory
                   crl-file
                   crl-check
		   max-depth
		   os-processes	 ; to fork and run multiple instances
		   (external-format nil efp); to set external format
		   backlog
		   (compress (and (member :zlib-deflate *features*) t))
                   (max-content-length nil max-content-length-p)
                   (max-request-line nil max-request-line-p)
		   )
  ;; -exported-
  ;;
  ;; start the web server
  ;; return the server object
  #+mswindows
  (declare (ignore setuid setgid))

  (declare (ignore debug))  ; for now

  (declare (ignorable ssl-key verify ca-file ca-directory crl-file crl-check
                      max-depth ssl-method))
  
  (if* debug-stream 
     then (setq *aserve-debug-stream* 
	    (if* (eq debug-stream t)
	       then *standard-output*
	       else debug-stream)))
  
  (if* (eq server :new)
     then (setq server (make-instance 'wserver
			 :enable-compression compress)))

  (setf (wserver-redirect-http-to-ssl server) redirect-http-to-ssl)
  
  (if* efp then (setf (wserver-external-format server) external-format))
  
  (if* max-content-length-p
     then (if*  (not (or (null max-content-length)
                         (integerp max-content-length)))
             then (error "max-content-length must be nil or an integer, not ~s" max-content-length))
          (if* server
             then (setf (wserver-max-content-length server) max-content-length)))

  (if* max-request-line-p
     then (if* (not (or (null max-request-line)
                        ;; read-sock-line declares it a fixnum
                        (typep max-request-line
                               '(integer 1 #.most-positive-fixnum))))
             then (error "max-request-line must be nil or a positive fixnum, not ~s"
                         max-request-line))
          (if* server
             then (setf (wserver-max-request-line server) max-request-line)))
           
	  
  ;; the only required ssl arg is a certificate. check that a certificate has been specified here, so
  ;; that we can error immediately instead of when the first https connection is attempted.
  
  ;; ssl must be a string or pathmame pointing at a cert, or ssl-args must be specified
  ;; and include a :certificate that is a string-or-pathname or a :context that is an excl::ssl-context
  (when (or ssl ssl-args)
    (flet ((string-or-pathname-p (arg)
	     (or (stringp arg) (pathnamep arg)))
	   (bad-cert (var)
	     (error "The ~s parameter should be a string or pathname holding the filename of the certificate and private key file" var)))
      (if* ssl-args
	 then (let ((cert (getf ssl-args :certificate))
		    (context (getf ssl-args :context)))
		(when (not (or cert context))
		  (error "ssl-args is missing a :certificate or :context parameter."))
		(when (and cert (not (string-or-pathname-p cert)))
		  (bad-cert :certificate))
		(when (and context (not (typep context 'excl::ssl-context)))
		  (error "Invalid :context argument ~a." context))))
      ;; for backward compatibility. ssl-args is preferred.
      (if* ssl
	 then (when (not (string-or-pathname-p ssl))
		(bad-cert :ssl))))
	  
    (setq accept-hook 
      #'(lambda (socket)
	  #+(version>= 8 0)
	  (let ((args (or ssl-args
			  (list :certificate ssl
				:certificate-password ssl-password
				:key ssl-key
				:verify verify
				:ca-file ca-file
				:ca-directory ca-directory
				#+(version>= 8 2) :crl-file #+(version>= 8 2) crl-file
				#+(version>= 8 2) :crl-check #+(version>= 8 2) crl-check
				:method ssl-method
				:max-depth max-depth))))
            (if* (or (not http-on-ssl-port) (start-ssl-request-p socket))
               then (apply 'socket::make-ssl-server-stream socket args)
               else (setq *http-request-ssl-port* t) ; note this fact
                    socket))
	  #-(version>= 8 0)
	  (funcall 'socket::make-ssl-server-stream socket
		   :certificate ssl
		   :certificate-password ssl-password)
	  ))

    (if* (and test-ssl (not http-on-ssl-port))
       then ;; test the accept hook to see if the
            ;; certificates are correct
            ;;
            ;; No bytes are sent in this test so start-ssl-request-p will hang
            ;; so we don't do this if http-on-ssl-port is true
	    (let (csock psock sock)
	      (unwind-protect 
		  (progn
		    (setq psock (socket:make-socket :connect :passive))
		    (setq csock (socket:make-socket
				 :connect :active
				 :remote-host "127.1"
				 :remote-port (socket:local-port psock)))
		    (setq sock (socket:accept-connection psock))
                    ;; if the verification fails the appropriate
                    ;; error will be signalled
		    (funcall accept-hook sock))
		(progn (and sock  (close sock))
		       (and psock (close psock))
		       (and csock (close csock))))))
	    
    (if* (not port-p)
       then ;; ssl defaults to port 443
	    (setq port 443)))

  (setf (wserver-accept-hook server) accept-hook)
  
  
  ; shut down existing server
  (shutdown :server server) 

  (if* proxy 
     then (enable-proxy :server server :proxy-proxy proxy-proxy)
	  (if* (typep proxy 'proxy-control)
	     then (setf (wserver-proxy-control server) proxy)))

  (if* (and (or restore-cache cache)
	    os-processes)
     then ; coordinating the cache between processes is something we're
          ; not ready to do ... *yet*.
	  (error "Can't have caching and os-processes in the same server"))
  
  #-unix
  (if* os-processes
     then (error "os-processes supported on Unix only at this time"))
  
  
  (if* restore-cache
     then (restore-proxy-cache restore-cache :server server)
   elseif cache
     then ; cache argument can have many forms
	  (let ((memory-size #.(* 10 1024 1024)) ; default 10mb
		(disk-caches nil))
	    (if* (atom cache)
	       then (if* (integerp cache)
		       then (setq memory-size cache))
	       else (do ((info cache (cddr info)))
			((null info))
		      (case (car info)
			(:memory (setq memory-size (cadr info)))
			(:disk (let ((dsize (cadr info)))
				 (if* (atom dsize)
				    then (if* (not (integerp dsize))
					    then (setq dsize 
						   #.(* 10 1024 1024)))
					 
					 (push (cons nil dsize) disk-caches)
							     
				    else (push dsize disk-caches))))
			(t (error "unknown disk cache info specifier: ~s"
				  (car info))))))
		    
	    (create-proxy-cache :server server :size memory-size)
	    (dolist (disk-cache disk-caches)
	      (add-disk-cache :server server
			      :filename (car disk-cache)
			      :size (cadr disk-cache)))))
	    
  

  
  (let* ((main-socket (socket:make-socket :connect :passive
					  :local-port port
					  :local-host host
					  :reuse-address t
					  :format :bivalent
					  :backlog backlog
					  
					  :type 
					  *socket-stream-type*))
	 #+unix
	 (is-a-child))

    #+unix
    (progn
      (if* (fixnump setgid) then (setgid setgid))
      (if* (fixnump setuid) then (setuid setuid)))
    
    (setf (wserver-socket server) main-socket)
    (setf (wserver-terminal-io server) *terminal-io*)
    (setf (wserver-enable-chunking server) chunking)
    (setf (wserver-keep-alive-timeout server)
      (typecase keep-alive
        ((integer 1 *) keep-alive) ;; positive-int
        (null nil)
        (t (wserver-header-read-timeout server))))
    (setf (wserver-ssl server) (or ssl (getf ssl-args :certificate) (getf ssl-args :context)))

    #+unix
    (if* os-processes
       then ; create a number of processes, letting only the main
            ; one keep access to the tty
	    (if* (not (and (integerp os-processes) 
			   (>= os-processes 1)))
	       then (error "os-processes should be an integer greater than zero"))
	    (let (children child)
	      (dotimes (i (1- os-processes))
		(if* (zerop (setq child (unix-fork)))
		   then ; we're a child, let the *lisp-listener* go 
                        ; catatonic
			(excl::unix-signal 15 0) ; let term kill it
			(setq is-a-child t 
			      children nil)
			(return) ; exit dotimes 
		   else (push child children)))
	      (if* children
		 then ; setup to kill children when main server 
                      ; shutdown
		      (push #'(lambda (wserver)
				(declare (ignore wserver))
				(dolist (proc children)
				  (unix-kill proc 15) ; 15 is sigterm
				  )
                                ; allow zombies to die
				(sleep 2)
				(loop (if* (null
					    (sys:reap-os-subprocess :wait nil))
					 then (return))))
			    (wserver-shutdown-hooks server)))))
    
    (let ((*wserver* server)) ; bind it too for privacy
      (if* (or (null listeners) (eq 0 listeners))
	 then (start-simple-server)
       elseif (and (fixnump listeners) (> listeners 0))
	 then (start-lisp-thread-server listeners max-listeners)
	 else (error "listeners should be nil or a non-negative fixnum, not ~s"
		     listeners)))
    

    #+unix (if* is-a-child then (loop (sleep 10000)))
    
    server
    ))

(defun start-ssl-request-p (socket)
  ;; check if the first byte indicates an ssl request is coming in
  ;; on this port configured for ssl.
  (sys:with-timeout (60 (logmess (format nil  "ssl check timed out reading ~s" socket)) t)
    (let ((ch (peek-char nil socket)))
      (eql #x16 (char-code ch))  ;; first byte of an ssl request
      )))

(defun shutdown (&key (server *wserver*) save-cache)
  ;; shutdown the neo server
  ; first kill off old processes if any
  (let ((proc (wserver-accept-thread server)))
    (if* proc
       then ; we want this thread gone and the socket closed 
	    ; so that we can reopen it if we want to.
	    (mp:process-kill proc)
	    (mp:process-allow-schedule)
	    (let ((oldsock (wserver-socket server)))
	      (if* oldsock then (ignore-errors (close oldsock))))
	    (setf (wserver-accept-thread server) nil)))
  
  (dolist (th (wserver-worker-threads server))
    (mp:process-kill th)
    (mp:process-allow-schedule))
  
  (setf (wserver-worker-threads server) nil)
  (setf (wserver-free-worker-threads server) (make-queue-with-timeout))
  
  (stop-log-thread server)
  
  (dolist (hook (wserver-shutdown-hooks server))
    (funcall hook server))
  
  (if* save-cache
     then (save-proxy-cache save-cache :server server)
     else (kill-proxy-cache :server server)))




(defun start-simple-server ()
  ;; do all the serving on the main thread so it's easier to
  ;; debug problems
  (let ((main-socket (wserver-socket *wserver*))
	(ipaddrs (wserver-ipaddrs *wserver*))
	(*request-buffer* nil)
	(*default-aserve-external-format* (wserver-external-format *wserver*)))
    (unwind-protect
	(loop
	  (restart-case
	      (let ((sock (socket:accept-connection main-socket))
		    (localhost))
		(if* (not (member (setq localhost (socket:local-host sock))
				  ipaddrs))
		   then ; new ip address by which this machine is known
			(push localhost ipaddrs)
			(setf (wserver-ipaddrs *wserver*) ipaddrs))
		(if* *watch-for-open-sockets*
		   then (schedule-finalization 
			 sock 
			 #'check-for-open-socket-before-gc))
		
		; disable the nagle alorithm
		(socket:set-socket-options sock :nodelay t)
		
		#+io-timeout
		(socket:socket-control 
		 sock 
		 :read-timeout (wserver-io-timeout *wserver*)
		 :write-timeout (wserver-io-timeout *wserver*))

                (enable-keepalive sock)
                
		(process-connection sock))
	    
	    (:loop ()  ; abort out of error without closing socket
	      nil)))
      (close main-socket))))

;; Bound to wserver-logger if that's set when logging for a particular
;; wserver. Log messages coming from the client use the global value.
(defvar *logger* nil)

(defun initial-bindings ()
  #+(version>= 9 0 :alpha 44)
  `((*wserver*  . ',*wserver*)
    (*logger* . ',(or (wserver-logger *wserver*)
                      *logger*))
    ,@excl:*required-top-level-bindings*)
  #-(version>= 9 0 :alpha 44)
  `((*wserver*  . ',*wserver*)
    (*logger* . ',(or (wserver-logger *wserver*)
                      *logger*))
    ,@excl:*cl-default-special-bindings*))
	
(defun start-lisp-thread-server (listeners max-listeners)
  ;; start a server that consists of a set of lisp threads for
  ;; doing work and a lisp thread for accepting connections
  ;; and farming out the work

  (when max-listeners
    (setq listeners (min listeners max-listeners)))
  (setf (slot-value *wserver* 'max-n-workers) max-listeners)
  
  ; create worker threads
  (setf (wserver-free-workers *wserver*) 0)
  (setf (wserver-n-workers *wserver*) 0)
  (dotimes (i listeners) (make-worker-thread))
  
  (start-log-thread *wserver*)
  
  ; create accept thread
  (setf (wserver-accept-thread *wserver*)
    (mp:process-run-function 
	(list :name (format nil "~A-accept-~d"
			    (if* *log-wserver-name* 
			       then (wserver-name *wserver*) 
			       else "aserve")
			    (atomic-incf *thread-index*))
	      :initial-bindings (initial-bindings))
      #'http-accept-thread))
  
  (setf (mp:process-keeps-lisp-alive-p (wserver-accept-thread *wserver*)) nil)
  
  (wserver-accept-thread *wserver*)
  )

(defun below-max-n-workers-p (wserver)
  (or (null (wserver-max-n-workers wserver))
      (< (wserver-n-workers wserver)
         (wserver-max-n-workers wserver))))

;; make-worker-thread wasn't thread-safe before smp. I'm assuming that's
;; ok, which it will be if only one thread ever calls it, and leaving it
;; non-thread-safe in the smp version. 
;; mm 2010-12: this assumption is false if several servers are running.
(defun make-worker-thread (&aux (thx (atomic-incf *thread-index*)))
  (let* ((name (format nil "~d-~A-worker" 
		       thx
		       (if* *log-wserver-name* 
			  then (wserver-name *wserver*) 
			  else "aserve")))
	 (proc (mp:make-process :name name
                                :initial-bindings (initial-bindings))))
    (mp:process-preset proc #'http-worker-thread)
    (push proc (wserver-worker-threads *wserver*))
    (enqueue (wserver-free-worker-threads *wserver*) proc)
    (incf-free-workers *wserver* 1)
    (incf (wserver-n-workers *wserver*))
    (setf (getf (mp:process-property-list proc) 'short-name) 
      (format nil "w~d" thx))
    (setf (mp:process-keeps-lisp-alive-p proc) nil)
    ))


(defun http-worker-thread ()
  ;; made runnable when there is an socket on which work is to be done
  (let ((*print-level* 5)
	(*worker-request* nil)
	(*request-buffer* nil)
	(*default-aserve-external-format* 
	 (wserver-external-format *wserver*))
	)
    ;; lots of circular data structures in the caching code.. we 
    ;; need to restrict the print level
    (loop

      (let ((sock (dolist (rr (mp:process-run-reasons sys:*current-process*))
		    (if* (streamp rr) then (return rr)))))
	(if* (null sock)
	   then ; started without a stream to process, must be because
		;; we're being told to die, so abandon thread
		(return-from http-worker-thread nil))
	
	(restart-case
	    (cond
	     ;; Uses the top-level.debug:zoom, which only exists in ACL
	     ;; 8.1.
	     #+(version>= 8 1)
	     ((member :zoom-on-error *debug-current* :test #'eq)
	      (tagbody out
		(handler-bind
		    ((error
		      (lambda (cond)
			(if* (connection-reset-error cond)
			   then (go out) ;; don't print these errors,
			   else (logmess 
				 (format nil "~agot error ~a~%" 
					 (if* *worker-request*
					    then (format 
						  nil 
						  "while processing command ~s~%"
						  (request-raw-request 
						   *worker-request*))
					    else "")
					 cond))
				(top-level.debug:zoom
				 (or (vhost-error-stream
				      (wserver-default-vhost
				       *wserver*))
				     *initial-terminal-io*))
				(if* (not (member :notrap *debug-current*))
				   then ; after the zoom ignore the error
					(go out))
				))))
		  (process-connection sock))))
	     ((not (member :notrap *debug-current* :test #'eq))
	      (handler-case (process-connection sock)
		(error (cond)
		  (if* (connection-reset-error cond)
		     thenret ; don't print these errors,
		     else (logmess 
			   (format nil "~agot the error ~a~%" 
				   (if* *worker-request*
				      then (format 
					    nil 
					    "while processing command ~s~%"
					    (request-raw-request 
					     *worker-request*))
				      else "")
				   cond))))))
	     (t
	      ; in debugging mode where we don't ignore errors
	      ; still, we want to ignore connection-reset-by-peer
	      ; since they are often not errors
	      (catch 'out-of-connection
		(handler-bind 
		    ((stream-error 
		      #'(lambda (c)
			  (if* (and 
				(not (wserver-debug-connection-reset-by-peer *wserver*))
				(connection-reset-error c))
			     then (throw 'out-of-connection nil)))))
		  (process-connection sock)))))

	  (abandon ()
	      :report "Abandon this request and wait for the next one"
	    nil))
	(incf-free-workers *wserver* 1)
	(enqueue (wserver-free-worker-threads *wserver*) sys:*current-process*)
        (mp:process-revoke-run-reason sys:*current-process* sock))
      
      )))

(defun connection-reset-error (c)
  ;; return true if this is what results from a connection reset
  ;; by peer 
  (if* (typep c 'stream-error)
     then (or (eq (stream-error-identifier c) :connection-reset)
              (eq (stream-error-identifier c) :connection-aborted)
	      (typep c 'stream-closed-error)
	      #+unix (eq (stream-error-code c) 32) ; sigpipe
	      #+aix (eq (stream-error-code c) 73) 
	      )))

	  

  
(defun http-accept-thread ()
  ;; loop doing accepts and processing them
  ;; ignore sporatic errors but stop if we get a few consecutive ones
  ;; since that means things probably aren't going to get better.
  (let* ((error-count 0)
	 (server *wserver*)
	 (main-socket (wserver-socket server))
	 (ipaddrs (wserver-ipaddrs server)))
    (unwind-protect

	(loop
	  (handler-case
	      (let ((sock (socket:accept-connection main-socket))
		    (localhost))
		
		; optional.. useful if we find that sockets aren't being
		; closed
		(if* *watch-for-open-sockets*
		   then (schedule-finalization 
			 sock 
			 #'check-for-open-socket-before-gc))
		
		; track all the ipaddrs by which we're reachable
		(if* (not (member (setq localhost (socket:local-host sock))
				  ipaddrs))
		   then ; new ip address by which this machine is known
			(push localhost ipaddrs)
			(setf (wserver-ipaddrs *wserver*) ipaddrs))
		
		#+io-timeout
		(socket:socket-control 
		 sock 
		 :read-timeout (wserver-io-timeout *wserver*)
		 :write-timeout (wserver-io-timeout *wserver*))
		
                (enable-keepalive sock)
                
		; another useful test to see if we're losing file
		; descriptors
                (if* *max-socket-fd*
		   then (let ((fd (excl::stream-input-fn sock)))
			  (if* (atomic-setf-max *max-socket-fd* fd)
                             then (logmess (format nil 
                                                   "Maximum socket file descriptor number is now ~d" fd)))))
		
		(setq error-count 0) ; reset count
	
		; find a worker thread
                (loop
                  (multiple-value-bind (worker found-worker-p)
                      (dequeue (wserver-free-worker-threads server)
                               :wait (wserver-free-worker-timeout server))
                    (if* found-worker-p
                       then (incf-free-workers server -1)
                            (mp:process-add-run-reason worker sock)
                            (return)
                     elseif (below-max-n-workers-p server)
                       then (logmess "creating new thread")
                            (make-worker-thread)
                       else (logmess "all threads busy, pause")))))
	  
	    (error (cond)
	      (logmess (format nil "accept: error ~s on accept ~a" 
			       error-count cond))
	      ;; we seem to get a string of connection reset by peers,
	      ;; perhaps due to connections that piled up before
	      ;; we started work. So we don't want to close down
	      ;; the accepting loop ever, thus we'll ignore the 
	      ;; code below.
	      #+ignore
	      (if* (> (incf error-count) 4)
		 then (logmess "accept: too many errors, bailing")
		      (return-from http-accept-thread nil)))))
      (ignore-errors (progn
		       (with-locked-server (server)
			 (if* (eql (wserver-socket server) main-socket)
			    then (setf (wserver-socket server) nil)))
		       (close main-socket))))))
      
  
    
    

(defun start-cmd ()
  ;; start using the command line arguments
  (let ((port 8001))
    (do* ((args (cdr (sys:command-line-arguments)) (cdr args))
	  (arg (car args) (car args)))
	((null args))
      (if* (equal "-f" arg)
	 then (load (cadr args))
	      (pop args)
       elseif (equal "-p" arg)
	 then (setq port (read-from-string (cadr args)))
	      (pop args)
       elseif (equal "-I" arg)
	 then (pop args)
	 else (warn "unknown arg ~s" arg)))
    (dotimes (i 20)
      (handler-case (progn (start :port port) (loop (sleep 100000)))
	(error (cond)
	  (format t " got error ~a~%" cond)
	  (format t "restarting~%"))))))


(defun process-connection (sock)
  ;; read an http request from the socket and process
  ;; it.
  ;; If the response indicates 'keep alive' then loop around for
  ;; another request.
  ;; When this function returns the given socket has been closed.
  ;;

  (let (seized 
        *http-request-ssl-port*   ;; accept hook function may set this
        )
    
    (unwind-protect
        (let ((header-read-timeout (wserver-header-read-timeout *wserver*))
              req error-obj error-response (chars-seen (list nil)))
            

          ;; run the accept hook on the socket if there is one
          (let ((ahook (wserver-accept-hook *wserver*)))
            (if* ahook then (setq sock (funcall ahook sock))))
	
          ;; get first command
          (loop
            (multiple-value-setq (req error-obj error-response)
              (ignore-errors
               (mp:with-timeout (header-read-timeout
                                 (debug-format :info "total header read timeout")
                                 (values nil nil *response-request-timeout*))
			     
                 (with-timeout-local ((wserver-read-request-timeout *wserver*)
                                      (debug-format :info "request timed out on read")
                                      (values nil nil *response-request-timeout*))
                   (read-http-request sock chars-seen)))))
	  
            (if* (null req)
               then ; end of file, means do nothing
                    ; (logmess "eof when reading request")
                    ; end this connection by closing socket
                    (if* error-obj
                       then (logmess 
                             (format nil "While reading http request~:_ from ~a:~:_ ~a" 
                                     (socket:ipaddr-to-dotted 
                                      (socket::remote-host sock))
                                     error-obj)
                             :brief))

                    ; notify the client if it's still listening
                    (if* (car chars-seen)
                       then (ignore-errors
                             (let ((code (or error-response *response-bad-request*)))
                               (format sock "HTTP/1.0 ~d  ~a~aContent-Length: 0~aConnection: close~a~a"
                                       (response-number code)
                                       (response-desc code)
                                       *crlf* *crlf* *crlf* *crlf*))
                             (force-output sock))
			    ;; the rest of the request is still coming
			    (if* (or (eq error-response *response-uri-too-long*)
				     (eq error-response
					 *response-request-header-fields-too-large*))
			       then (drain-request-input sock)))
		   
                    (return-from process-connection nil)
               else ;; got a request
                    
                    (setq *worker-request* req) 
                    
                    (if* (and *http-request-ssl-port*
                              (wserver-redirect-http-to-ssl *wserver*))
                       then ;; request client use https to access site
                            (setf (request-redirect-to req)
                              (render-uri
                               (copy-uri (request-uri req)
                                         :scheme :https
                                         ;; https has a default port of 443 whereas
                                         ;; http has a default port of 80.  We need
                                         ;; the request to be redirected to the same
                                         ;; port it came in on and can't let a change
                                         ;; in default port redirect the request to
                                         ;; the wrong port.
                                         :port (or (net.uri:uri-port (request-uri req))
                                                   80))
                               nil)))
                            
		  
                    (setf (request-request-date req) (get-universal-time))
                    (setf (request-request-microtime req) (get-micro-real-time))

                    (handle-request req)
                    (setf (request-reply-date req) (get-universal-time))
                    (setf (request-reply-microtime req) (get-micro-real-time))
		  
                    (if* (setq seized (request-seized req))
                       then (return-from process-connection nil))
                  
                    (force-output-noblock (request-socket req))

                    (log-request req)
		  
                    (setq *worker-request* nil)
                    (free-req-header-block req)
		  
                    (let ((sock (request-socket req)))
                      (if* (and (member :keep-alive
                                        (request-reply-strategy req)
                                        :test #'eq)
                                ;; part of the body may be unread
                                (not (request-body-too-large-p req)))
                         then ;; continue to use it
                              ;; For keep-alive sockets the header-read-timeout is now governed by
                              ;; keep-alive timeout. Update the header-read-timeout so the timeout
                              ;; timers are set properly for the next pass through the loop.
                              (setf header-read-timeout (wserver-keep-alive-timeout *wserver*))
                              (debug-format :info "request over, keep socket alive with timeout of ~d"
                                            header-read-timeout)
                              (force-output-noblock sock)
                              (setf (car chars-seen) nil) ; for next use
                              (excl::socket-bytes-written (request-socket req) 0)
                       elseif (request-body-too-large-p req)
                         then ;; The response has been sent, and flushed by
                              ;; the force-output-noblock after handle-request,
                              ;; but the rest of the body is unread.
                              (drain-too-large-body req sock)
                              (return)
                         else (return))))))
    
      ;; do it in two stages since each one could error and both have
      ;; to be attempted
      (if* (not seized)
         then (ignore-errors (force-output-noblock sock))
              (ignore-errors (close sock :abort t))))))

(defun force-output-noblock (stream)
  ;; do a force-output but don't get hung up if we get blocked on output
  ;; this happens enough with sockets that it's a real concern
  ; 30 seconds is enough time to wait
  (with-timeout-local (30) 
    (force-output stream)))

  

(defun read-http-request (sock chars-seen)
  ;; read the request from the socket and return and http-request
  ;; object and an indication if any characters were read
  ;;
  ;; return chars-seeen as the third value since the second
  ;; value will be reserved for the error object from the ignore-errors
  
  (let ((buffer (get-request-buffer))
	(req)
	(end)
	(raw-cmd))
    
    (progn
	  (loop
	    ; loop until a non blank line is seen and is stored in
	    ; the buffer
	    ;
	    ; we handle the case of a blank line before the command
	    ; since the spec says that we should (even though we don't have to)


	    (multiple-value-setq (buffer end)
	      (read-sock-line sock buffer 0 chars-seen
			      (wserver-max-request-line *wserver*)))
	      
      
	    (if* (eq end :too-long)
	       then (return-from read-http-request
		      (values nil nil *response-uri-too-long*))
	     elseif (null end)
	       then ; eof or error before crlf
		    (return-from read-http-request nil))
      
	    
	    (debug-format  :info "got line of size ~d: " end)
            
            (if* (not (eql 0 end))
	       then (return) ; out of loop
		    ))
	  
	  (setq raw-cmd (buffer-substr buffer 0 end))
          (debug-format :xmit-server-request-command "~s" raw-cmd)
	  
	  (multiple-value-bind (cmd uri protocol)
	      (parse-http-command buffer end)
	    (if* (or (null cmd) (null protocol))
	       then ; no valid command found
		    (return-from read-http-request  nil))

	    (if* (null (net.uri:uri-path uri))
	       then (setf (net.uri:uri-path uri) "/"))

	    
	    (setq req (make-instance 'http-request
			:method cmd
			:uri (net.uri:copy-uri uri)
								 
			:raw-uri uri
			:decoded-uri-path
			(uridecode-string (net.uri:uri-path uri))
					  
			:protocol protocol
			:protocol-string (case protocol
					   (:http/1.0 "HTTP/1.0")
					   (:http/1.1 "HTTP/1.1")
					   (:http/0.9 "HTTP/0.9"))
			:socket sock
			:reply-stream sock  ; default
			:wserver *wserver*
			:raw-request raw-cmd
			))
	    
	    
	    (if* (not (eq protocol :http/0.9))
	       then (multiple-value-bind (ok why)
			(new-read-request-headers req sock)
		      (if* (eq why :too-large)
			 then (return-from read-http-request
				(values nil nil
					*response-request-header-fields-too-large*))
		       elseif (null ok)
			 then (debug-format :info "no headers, ignore")
			      (return-from read-http-request nil))))
	    
	    ; insert the host name and port into the uri
	    (let ((host (header-slot-value req :host)))
	      (if* host
		 then (let ((colonpos (find-it #\: host 0 (length host)))
			    (uri (request-uri req))
			    (port))
			(if* colonpos
			   then ; host:port
				(setq 
				    port (string-to-number
					  host (1+ colonpos)
					  (length host))
				    host (buffer-substr host
							0 colonpos)))
			(if* (null (uri-host uri))
			   then (setf (uri-host uri) host)
				(if* port
				   then (setf (uri-port uri) port)))
			
			(setf (uri-scheme uri) 
			  (if* (wserver-ssl *wserver*)
			     then :https
			     else :http))
			
			;; set virtual host in the request
			(let ((vhost 
			       (gethash host (wserver-vhosts *wserver*))))
			  (setf (request-vhost req)
			    (or vhost (wserver-default-vhost *wserver*))))
					      
			))))
	  
	    
	  req ; return req object
	  )))


				      
    
		    
      
   
    
    
    




(defvar *http-command-list*
    '(("GET " . :get)
      ("HEAD " . :head)
      ("POST " . :post)
      ("PUT "  . :put)
      ("PATCH "  . :patch)
      ("OPTIONS " . :options)
      ("DELETE " .  :delete)
      ("TRACE "  .  :trace)
      ("CONNECT " . :connect)))
  


(defmethod send-100-continue ((req http-request))
  (when (request-has-continue-expectation req)
    (let ((sock (request-socket req)))
      (format sock "~a 100 Continue~a~a"
	      (request-protocol-string req) *crlf* *crlf*)
      (force-output sock)
      (setf (request-has-continue-expectation req) nil))))


(define-condition request-body-too-large (error)
  ((length :initarg :length :reader request-body-too-large-length)
   (max-length :initarg :max-length :reader request-body-too-large-max-length))
  (:report (lambda (c stream)
	     (format stream "request body of at least ~d octets exceeds max-content-length of ~d octets"
		     (request-body-too-large-length c)
		     (request-body-too-large-max-length c)))))

(defun signal-request-body-too-large (req length max-length)
  ;; The body is too large and we've stopped reading it, leaving the
  ;; rest of it on the socket.  Make sure the connection isn't reused
  ;; (the next request would be parsed from the middle of this body)
  ;; and that the body isn't read again, then signal the error.
  (let ((c (make-condition 'request-body-too-large
			   :length length :max-length max-length)))
    (setf (request-body-too-large-p req) c)
    (setf (request-request-body req) "") ; stop other body readers
    (setf (request-reply-strategy req)
      (remove :keep-alive (request-reply-strategy req) :test #'eq))
    (error c)))

(defun content-length-over-max-p (req)
  ;; true if the request's Content-Length is more than
  ;; wserver-max-content-length, so reading the body will signal
  ;; request-body-too-large
  (let ((max-length (wserver-max-content-length *wserver*)))
    (and max-length
	 (multiple-value-bind (length believe-it)
	     (header-slot-value-integer req :content-length)
	   (and believe-it (> length max-length))))))

(defun drain-request-body (req)
  ;; Called after the response has been generated to read any request
  ;; body the handler didn't read, so the connection can be kept alive.
  ;; If the body is too large don't signal an error, as that would
  ;; discard the response.  Instead keep-alive has been turned off by
  ;; signal-request-body-too-large and the connection will be closed
  ;; after the response is sent.
  (handler-case (get-request-body req)
    (request-body-too-large () nil)))

(defun read-declared-body (length sock timeout)
  ;; length characters of body from sock, read as they arrive: the string
  ;; starts at 64K and grows fourfold, and goes to the whole length once an
  ;; eighth of it has come, so what is held follows what the client has
  ;; sent, not what it declared.  An idle connection that declares a large
  ;; body holds 64K; the whole string needs an eighth of the body sent.
  ;; Few steps, because each leaves its string for the collector: on
  ;; Allegro, doubling all the way cost a burst of bodies at the limit 1.7
  ;; times the memory of making the string at once.  nil if things go wrong, as for
  ;; read-sequence-with-timeout.  (Genworks, 2026-11-16; to go upstream.)
  (with-timeout-local (timeout nil)
    (let ((ans (make-string (min length 65536)))
	  (got 0))
      (loop
	(if* (>= got length) then (return ans))
	(if* (>= got (length ans))
	   then ; full: grow, never past length
		(let ((new (make-string (if* (>= got (floor length 8))
					    then length
					    else (min length (* 4 (length ans)))))))
		  (replace new ans)
		  (setq ans new)))
	(let ((this (rational-read-sequence ans sock :start got
						 :end (length ans))))
	  (if* (<= this got)
	     then (return nil) ; eof too early
	     else (setq got this)))))))

(defmethod get-request-body ((req http-request)
			     &key (external-format :octets ef-supplied))
  (let ((c (request-body-too-large-p req)))
    (if* c
       then ; we already gave up reading this body
	    (error c)))
  (let* ((result
	  ;; return a string that holds the body of the http-request
	  ;;  cache it for later too
	  (or (request-request-body req)
	      (setf (request-request-body req)
		(get-request-body-retrieve-and-maybe-log req)))))
    (if* (and ef-supplied result) ; spr27296
       then (values
	     (octets-to-string
	      (string-to-octets result :external-format :octets)
	      :external-format external-format))
       else result)))

(defun get-request-body-retrieve-and-maybe-log (req)
  (let ((body (get-request-body-retrieve req)))
    (debug-format :xmit-server-request-body "~s" body)
    body))

(defun get-request-body-retrieve (req)
  ;; get the guts of the body into a string.
  ;; we'll always use the :octets external format to retrieve the string
  ;; so the characters may not be correct however later external
  ;; format processing will fix that.
  ;; At this point decryption is taken care of by the sockets layer,
  ;; but dechunking, decompression and other content transforms must
  ;; be implemented here.
  (let ((original-ef (stream-external-format (request-socket req)))
	length believe-it)
            
    (unwind-protect
        
	(let ((max-length (wserver-max-content-length *wserver*)))
          (flet ((length-check (length)
                   (if* (and max-length (> length max-length))
                      then (signal-request-body-too-large req length max-length))))

            ;; must read using the octets external format because the 
            ;; content length is in terms of octets
            (setf (stream-external-format (request-socket req))
              (find-external-format :octets))
    
            ;; Fetch the content-length value because a body can be present
            ;;  on any request. [rfe15456]
            (multiple-value-setq (length believe-it)
              (header-slot-value-integer req :content-length))
    
            ;; Check a known length before sending a 100 Continue, so the
            ;; client isn't told to send a body we'll reject.
            (if* (and believe-it (> length 0))
               then (length-check length))

            ;; Send  Continue status if requested, regardless of body indicators.
            (when (member (request-method req) '(:put :post :patch))
              (when (request-has-continue-expectation req)
                (send-100-continue req)))

            (if* (and believe-it (> length 0))
               then ;; we know the length
                    (prog1 (read-declared-body
                            length (request-socket req)
                            (wserver-read-request-body-timeout *wserver*))
	    
                      ;; netscape (at least) is buggy in that it sends a
                      ;; crlf after the body.  We have to eat that crlf.
                      ;; We could check which browser is calling us but
                      ;; it's not clear what is the set of buggy
                      ;; browsers
                      (let ((ch (read-char-no-hang
                                 (request-socket req)
                                 nil nil)))
                        (if* (eq ch #\return)
                           then		; now look for linefeed
                                (setq ch (read-char-no-hang 
                                          (request-socket req)
                                          nil nil))
                                (if* (eq ch #\linefeed)
                                   thenret 
                                   else (unread-char 
                                         ch (request-socket req)))
                         elseif (eq ch #\linefeed)
                           thenret
                         elseif ch
                           then (unread-char ch (request-socket
                                                 req)))))
             elseif (and believe-it (eql length 0))
               then ""
             elseif (equalp "chunked" (header-slot-value req
                                                         :transfer-encoding))
               then ;; chunked body
                    (with-timeout-local
                        ((wserver-read-request-body-timeout *wserver*) nil)
                      (let ((ans (make-array 
                                  2048 
                                  :element-type 'character
                                  :adjustable t
                                  :fill-pointer 0))
                            (length 0)
                            (sock (make-instance-unchunking-stream+input-handle (request-socket req)))
                            (ch))
                        (loop (if* (eq :eof 
                                       (setq ch (read-char sock nil :eof)))
                                 then 
                                      ;; Chunked requests may contain trailing 'headers'
                                      (close sock) ;; this *only* closes the unchunker
                                      (let ((trailers 
                                             (net.aserve.client::convert-trailers 
                                              (unchunking-trailers sock))))
                                        (if* trailers
                                           then (setf (request-headers req)
                                                  (append (request-headers req) trailers))))
                                      (return ans)
                                 else (length-check (incf length))
                                      (vector-push-extend
                                       ch ans)))))
		  
                    ;; no content length given
             elseif (keep-alive-specified req)
               then ;; must be no body
                    ""
             elseif (member (request-method req) '(:put :post :patch))
               then ;; read until the end of file to collect an implied body
                    (with-timeout-local
                        ((wserver-read-request-body-timeout *wserver*) 
                         nil)
                      (let ((ans (make-array 
                                  2048 
                                  :element-type 'character
                                  :adjustable t
                                  :fill-pointer 0))
                            (sock (request-socket req))
                            (length 0)
                            (ch))
                        (loop (if* (eq :eof 
                                       (setq ch
                                         (read-char 
                                          sock nil :eof)))
                                 then (return  ans)
                                 else (length-check (incf length))
                                      (vector-push-extend ch ans)))))
               else ;; Do nothing but remember that we already were here.
                    "" 
                    )))
      ;; uwp cleanup
      (setf (stream-external-format (request-socket req)) original-ef)
      )))


(defmethod get-request-body-incremental ((req http-request)
					 function
					 &key (buffer 
					       (make-array 4096
							   :element-type '(unsigned-byte 8))))
  
  ;; Read the data sent with a :put or :post request as binary
  ;; data, and send it a chunk at a time to a caller supplied
  ;; function.  The function will be passed two arguments
  ;;   buffer    vector of (unsigned-byte 8)
  ;;   count	 number of bytes of data in the buffer
  ;; When the count it zero it means "end of file"
  ;;
  ;;
  (declare (optimize speed))
  
  (let* ((original-ef (stream-external-format (request-socket req)))
	 (buffsize (length buffer)))
    
    (if* (not (typep buffer '(simple-array (unsigned-byte 8) (*))))
       then (error "buffer ~s is not a (simple-array (unsigned-byte 8) (*))" 
		   buffer))
    
	      
    (if* (request-request-body req)
       then ; The body has already been retrieved, can't do again
	    ; so just indicate eof and leave.
	    (funcall function buffer 0)
	    (return-from get-request-body-incremental nil))
	    
    ; this indicates that we've read the body, so we don't try to read
    ; it again
    (setf (request-request-body req) "")
    
    (if* (request-has-continue-expectation req)
       then (send-100-continue req))

    (setf (stream-external-format (request-socket req))
      (find-external-format :octets))
    
    (unwind-protect
	(multiple-value-bind (length believe-it)
	    (header-slot-value-integer req :content-length)
	  (if* believe-it
	     then	; we know the length
			  
		  (let ((left length)
			(this))
		    (loop 
		      (setq this (min left buffsize))
			      
		      (read-sequence-with-timeout
		       buffer this
		       (request-socket req)
		       (wserver-read-request-body-timeout *wserver*))
		      (funcall function buffer this)
			      
		      (decf left this)
		      (if* (<= left 0)
			 then (return))))
		  (funcall function buffer 0)
			  
	    
		  ;; netscape (at least) is buggy in that it sends a
		  ;; crlf after the body.  We have to eat that crlf.
		  ;; We could check which browser is calling us but
		  ;; it's not clear what is the set of buggy browsers
		  (let ((ch (read-char-no-hang
			     (request-socket req)
			     nil nil)))
		    (if* (eq ch #\return)
		       then ; now look for linefeed
			    (setq ch (read-char-no-hang 
				      (request-socket req)
				      nil nil))
			    (if* (eq ch #\linefeed)
			       thenret 
			       else (unread-char 
				     ch (request-socket req)))
		     elseif ch
		       then (unread-char ch (request-socket
					     req))))
	   elseif (equalp "chunked" (header-slot-value req
						       :transfer-encoding))
	     then ;; chunked body
		  (with-timeout-local
		      ((wserver-read-request-body-timeout *wserver*) nil)
		    (let ((index 0)
			  (sock (make-instance-unchunking-stream+input-handle (request-socket req)))
			  (ch))
		      (loop (if* (eq :eof 
				     (setq ch (read-char sock nil :eof)))
			       then 
				    ;; Chunked requests may contain trailing 'headers'
				    (if* (> index 0)
				       then (funcall function buffer index))
				    ; send
				    (funcall function buffer 0)
						
				    (close sock) ;; this *only* closes the unchunker
				    (let ((trailers 
					   (net.aserve.client::convert-trailers 
					    (unchunking-trailers sock))))
				      (if* trailers
					 then (setf (request-headers req)
						(append (request-headers req) trailers))))
				    (return nil)
			       else (setf (ausb8 buffer index)
				      (char-code ch))
				    (if* (>= (incf index) buffsize)
				       then (funcall function buffer buffsize)
					    (setq index 0))))))
		  ;; no content length given
	   elseif (keep-alive-specified req)
	     then ;; must be no body
		  (funcall function nil 0)
		  
	   elseif (member (request-method req) '(:put :post :patch))
	     then ;; read until the end of file to collect implied body
		  (with-timeout-local
		      ((wserver-read-request-body-timeout *wserver*) 
		       nil)
		    (let ((index 0)
			  (sock (request-socket req))
			  (ch))
		      (loop (if* (eq :eof 
				     (setq ch
				       (read-char 
					sock nil :eof)))
			       then (if* (> index 0)
				       then (funcall function buffer index))
				    (funcall function buffer 0)
				    (return nil)
			       else (setf (ausb8 buffer index)
				      (char-code ch))
				    (if* (>= (incf index) buffsize)
				       then (funcall function buffsize)
					    (setq index 0))))))
	     else (funcall function nil 0)))
    
      ; uwp cleanup
      (setf (stream-external-format (request-socket req)) original-ef))))


;; multipart code
;; used when enctype=multipart/form-data is used

; new version that uses binary mode to transfer data

(defstruct mp-info
  buffer	; usb8 buffer if we're active
  left		; bytes of content-length left to read
  state		; state where the buffer pointer is pointed
  cur		; current buffer pointer
  after		; after the boundary value
  end		; index after last byte in the buffer
  boundary	; boundary vector
  socket	; socket we're reading from
  )

(defmethod start-multipart-capture ((req http-request))
  ;; begin the grab of the body.
  ;; user doesn't have to call this, it's called automatically
  (let* ((ctype (header-slot-value req :content-type))
	 (parsed (and ctype (parse-header-value ctype)))
	 (boundary (and (equalp "multipart/form-data" (cadar parsed))
			(cdr (assoc "boundary" (cddar parsed) :test #'equal))))
	 (len (header-slot-value-integer req :content-length))
	 (mpbuffer))
    
    (if* (null boundary)
       then ; not in the right form, give up
	    (return-from start-multipart-capture nil))
    
    (setq mpbuffer (get-sresource *header-block-sresource*))
    
    (setf (aref mpbuffer 0) #.(char-code #\return))
    (setf (aref mpbuffer 1) #.(char-code #\linefeed))
    
    (setf (getf (request-reply-plist req) 'mp-info)
      (make-mp-info :buffer mpbuffer
		    :left  len
		    :state :start
		    :cur   0  ; we'll start the buffer with cr,lf
		    :end   2  ; since the first boundary may not have it
		    :socket (request-socket req)
		    
		    ;;  boundary is a case insensitive usb8 array
		    ;; <cr><lf>--boundary-downcased
		    ;;
		    :boundary 
		    (let ((array (make-array (+ 2 ; crlf
						2 ; --
						(length boundary))
					     :element-type '(unsigned-byte 8))))
		      (setf (aref array 0) #.(char-code #\return))
		      (setf (aref array 1) #.(char-code #\linefeed))
		      (setf (aref array 2) #.(char-code #\-))
		      (setf (aref array 3) #.(char-code #\-))
		      
		      (dotimes (i (length boundary))
			(setf (aref array (+ i 4))
			  (char-code (char-downcase (schar boundary i)))))
		      array)
		    ))))


(defparameter *crlf-crlf-usb8*
    ;; the correct way to end a block of headers
    (make-array 4 :element-type '(unsigned-byte 8)
		:initial-contents
		(list #.(char-code #\return)
		      #.(char-code #\linefeed)
		      #.(char-code #\return)
		      #.(char-code #\linefeed))))

(defparameter *lf-lf-usb8*
    ;; the incorrect way to end a block of headers but still found
    ;; in some Unix apps
    (make-array 2 :element-type '(unsigned-byte 8)
		:initial-contents
		(list #.(char-code #\linefeed)
		      #.(char-code #\linefeed))))

(defmethod get-multipart-header ((req http-request))
  ;; return an alist holding the header info for the next request.
  ;; or nil if this is the end of the line
  
  (let ((mp-info (getf (request-reply-plist req) 'mp-info)))
    
    (if* (null mp-info)
       then (start-multipart-capture req)
	    ; satisify normal requests for the body with an empty string
	    (setf (request-request-body req) "") 
	    (setq mp-info (getf (request-reply-plist req) 'mp-info)))
    
    (if* (null mp-info)
       then ; no headers left
	    (return-from get-multipart-header nil))
    
    (loop
      (case (mp-info-state mp-info)
	(:header (return)) ; ok
	((:body :start) 
	 (loop
	   (multiple-value-bind (pos state after)
	       (scan-forward mp-info)
	     (if* (eq state :partial)
		then (if* (not (shift-buffer-up-and-read mp-info))
			then ; no more data, bogus end though
			     (setf (mp-info-state mp-info) :last-boundary)
			     (return))
		else (setf (mp-info-cur mp-info) pos
			   (mp-info-state mp-info) state
			   (mp-info-after mp-info) after)
		     (return)))))
	(:boundary  (scan-forward mp-info))
	(:last-boundary ; no more space
	 ; free up the buffer
	 (free-sresource *header-block-sresource* (mp-info-buffer
						   mp-info))
	 (setf (mp-info-buffer mp-info) nil)
	 ;;
	 (return-from get-multipart-header nil))))
    
    ; in the header state, must find the end of the
    ; header block <cr><lf><cr><lf>
    (let* ((buffer (mp-info-buffer mp-info))
	   cur  
	   headers
	   endhead)
      
      (loop
	(setq cur (mp-info-cur mp-info))
	(setq endhead (search-usb8 buffer 
				   cur 
				   (mp-info-end mp-info)
				   *crlf-crlf-usb8*))
	(if* (integerp endhead) 
	   then (incf endhead 4) ; cr lf cr lf
		(return))
	
	(if* (not (shift-buffer-up-and-read mp-info))
	   then ; failed to find the end of the headers
		(error "end of headers not found, badly formed request")))
      
      ; found the end of the headers.
      (let ((ans (get-sresource *header-index-sresource*)))
	(parse-header-block-internal buffer cur endhead ans)
	(dotimes (i (length ans))
	  (dolist (ent (svref ans i))
	    (push (cons (svref *header-keyword-array* i)
			(parse-header-value
			 (buffer-subseq-to-string buffer (car ent) (cdr ent))))
		  headers)))
	(free-sresource *header-index-sresource* ans))
      
      (setf (mp-info-cur mp-info) endhead)
      (setf (mp-info-state mp-info) :body) ; pointing at the body
      
      headers)))

(defun search-usb8 (buffer start end pattern)
  ;; look for the pattern in the buffer
  (do* ((i start (1+ i))
	(patlen (length pattern))
	(realend (- end patlen -1)))
      ((>= i realend))
    (dotimes (j patlen (return-from search-usb8 i))
      (if* (not (eq (aref buffer (+ i j))  (aref pattern j)))
	 then ; no match
	      (return nil)))))
	      
       
  

(defun shift-buffer-up-and-read (mp-info)
  ;; bring bytes from cur to end to the top of the buffer.
  ;;
  ;; read in more bytes.
  ;;
  ;;
  ;; return true if more any bytes.  nil means that there is
  ;; no more data to read or no more space for data.
  ;;
  (let ((cur (mp-info-cur mp-info))
	(mpbuffer (mp-info-buffer mp-info))
	(left))
    
    (if* (zerop (setq left (mp-info-left mp-info)))
       then nil ; nothing to do, since no more data left
       else ; shift up buffer if needed
	    (if* (> cur 0)
	       then (do ((end (mp-info-end mp-info))
			 (i cur (1+ i)))
			((>= i end))
		      (setf (aref mpbuffer (- i cur)) (aref mpbuffer i)))
		    (setf (mp-info-cur mp-info) 0)
		    (decf (mp-info-end mp-info) cur))
    
	    (if* (eql (mp-info-end mp-info) (length mpbuffer))
	       then ; no room to store anything else
		    nil
	       else ; read as much as we acn
		    (let* ((end (mp-info-end mp-info))
			   (pos (rational-read-sequence mpbuffer 
					       (mp-info-socket mp-info)
					       :start end
					       :end (min
						     (length mpbuffer)
						     (+ end left)))))
		      (if* (<= pos end)
			 then ; no bytes read, eof
			      nil
			 else (debug-format :info "multipart read ~d bytes" 
                                             (- pos end))
			      (if-debug-action :xmit
                                
			       (do ((i end (1+ i)))
				   ((>= i pos))
				 (write-char (code-char (aref mpbuffer i))))
			       (format t "<end-of-read>~%")
			       (force-output))
				   
				      
			      (decf (mp-info-left mp-info) 
				    (- pos end))
			      (setf (mp-info-end mp-info) pos)
			      t ; read something in
			      ))))))



;; for debugging
#+ignore
(defun dump-mp-info (mp-info)
  (let ((buff (mp-info-buffer mp-info)))
    (format t "dump, state is ~s, cur = ~s, after is ~s, end is ~s~%"
	    (mp-info-state mp-info) (mp-info-cur mp-info) 
	    (mp-info-after mp-info)
	    (mp-info-end mp-info)
	    )
    (format t "buf:~%")
    
    (do ((v (mp-info-cur mp-info) (1+ v)))
	((>= v (mp-info-end mp-info)))
      (write-char (code-char (aref buff v))))
    (format t "<<end>>~%")
    ))
	 

(defun scan-forward (mp-info)
  ;; scan forward to the next interesting thing
  ;;
  ;; rfc2046 describes the multipart syntax
  ;;
  ;; If the current state is :boundary then we are being called 
  ;;   to locate the next header.  If we find it we set cur to point
  ;;   to it and set the state to :header.  If no more data is available
  ;;   (and this will never happen if the client works correctly) we
  ;;   set the state to :last-boundary
  ;;   nil is returned
  ;;
  ;; If the current state is :body or :start
  ;; we look forward to find the point a which the next :boundary
  ;; starts.  We give up at the end of the bytes read into the buffer  
  ;; we don't change cur or the state of the mp-info
  ;; We return two values:
  ;;  the point at which that transition occurs to boundary
  ;;  a symbol describing what we found
  ;;        :body,:state   - found nothing interesting, we're still in the same
  ;;	              state we started in (either :body or :state)
  ;;	    :boundary - we've identified a boundary between items
  ;;	    :last-boundary  - we've indentified the final boundary 
  ;;	    :partial - we've identified something that could be
  ;;		a boundary or last-boundary but don't have enough
  ;;		data to tell.
  ;(dump-mp-info mp-info)
  (case (mp-info-state mp-info)
    (:boundary
     ;; skip past boundary if it's in the buffer
     ;; this is called only in get-multipart-header
     (loop
       (let ((past (mp-info-after mp-info)))
	 (if* (< past (mp-info-end mp-info))
	    then ; inside the buffer
		 (setf (mp-info-cur mp-info) past)
		 (setf (mp-info-state mp-info) :header)
		 (return)
	    else (if* past
		    then ; adjust 'past' location to account for shifting
			 ; buffer contents up
			 (decf (mp-info-after mp-info)
			       (mp-info-cur mp-info)))
		 (if* (not (shift-buffer-up-and-read mp-info))
		    then ; no more data
			 (setf (mp-info-state mp-info) :last-boundary)
			 (setf (mp-info-after mp-info) (mp-info-cur mp-info))
			 (return))))))
    (:last-boundary nil)
    
    ((:body  :start)
     ;; looking for a boundary or partial boundary
     (let* ((cur (mp-info-cur mp-info))
	    (end (mp-info-end mp-info))
	    (boundary (mp-info-boundary mp-info))
	    (len-boundary (length boundary))
	    )
       (if* (eql cur end)
	  then (if* (not (shift-buffer-up-and-read mp-info))
		  then ; no more data available
		       (setf (mp-info-state mp-info) :last-boundary)
		       (return-from scan-forward (values 0 :last-boundary 0))))
       (setq cur (mp-info-cur mp-info)
	     end (mp-info-end mp-info))
       
       (do* ((i cur (1+ i))
	     (mpbuffer (mp-info-buffer mp-info)))
	   ((>= i end)
	    (values end (mp-info-state mp-info)))
	 
	 (let* ((ch (aref mpbuffer i)))
	   (if* (eq ch #.(char-code #\return))
	      then ; this could match
		   (do ((j i (1+ j))
			(ind 0 (1+ ind)))
		       
		       (nil)
		     (if* (>= ind len-boundary)
			then ; matched the whole boundary
			     ; may be followed by white space 
			     ; then crlf (for boundary)
			     ; or -- (for closing boundary)
			     
			     (do ((jj j (1+ jj)))
				 ((>= jj end)
				  ; can't tell yet
				  (return-from scan-forward
				    (values i :partial)))
			       
			       (if* (member (aref mpbuffer jj)
					    '(#.(char-code #\space)
					      #.(char-code #\tab)))
				  thenret ; pass over
				  else ; we need at least 2 chars in the buff
				       ; to see crlf or --
				       (if* (>= (1+ jj) end)
					  then ; only one char
					       (return-from scan-forward
						 (values i :partial)))
					       
				       (if* (and (eql (aref mpbuffer jj)
						      #.(char-code #\return))
						 (eql (aref mpbuffer (1+ jj))
						      #.(char-code #\linefeed)))
					  then (return-from scan-forward
						 (values i :boundary (+ jj 2)))
					elseif (and (eq (aref mpbuffer jj)
							#.(char-code #\-))
						    (eq (aref mpbuffer (1+ jj))
							#.(char-code #\-)))
					  then (return-from scan-forward
						 (values i :last-boundary (+ jj 2)))
					  else ; nothing we recognize
					       (return))))
				       
			     ; if here then doesn't match boundary
			     (return)
		      elseif (>= j end)
			then ; end of buffer before end of boundary
			     (return-from scan-forward
			       (values i :partial)))
		     
		     ; boundary value is downcased so we must downcase 
		     ; value in buffer.  we had to do the downcasing since
		     ; I found cases where a case insensitive match had
		     ; to be done
		     (let ((bufch (aref mpbuffer j)))
		       (if* (<= #.(char-code #\A) bufch #.(char-code #\Z))
			  then (incf bufch #.(- (char-code #\a)
						(char-code #\A))))
		       (if* (not (eq bufch (aref boundary ind)))
			  then (return))))))))))) 
       
		     


(defmethod get-multipart-sequence ((req http-request)
				   buffer
				   &key (start 0)
					(end (length buffer))
					(external-format 
					 *default-aserve-external-format* 
					 ef-spec))
  ;; fill the buffer with the chunk of data.
  ;; start at 'start' and go no farther than (1- end) in the buffer
  ;; return the index of the first character not placed in the buffer.
  
  
  ;; Since external-format not used in all versions
  (declare (ignorable external-format ef-spec))

  #-(and allegro (version>= 6 0 pre-final 1))
  (if* ef-spec
     then (warn "~
For this version of Lisp, external-format is ignored ~
in get-multipart-sequence"))

  (let* ((mp-info (getf (request-reply-plist req) 'mp-info))
	 mpbuffer 
	 cur
	 pos
	 kind
	 text-mode
	 after)

    
    (typecase buffer
      ((array (unsigned-byte 8) (*))
       )
      ((array character (*))
       (setq text-mode t))
      (t 
       (error 
	"This function only accepts (array (unsigned-byte 8)) or character arrays")))
    (if* (null mp-info)
       then (error "get-multipart-sequence called before get-multipart-header"))
    
    (setq mpbuffer (mp-info-buffer mp-info)
	  cur      (mp-info-cur mp-info))

    (loop
      (case (mp-info-state mp-info)
	((:header :boundary :last-boundary)
	 ; no data left
	 (return-from get-multipart-sequence nil))
	(:start
	 (error "get-multipart-sequence called before get-multipart-header"))
	((:body :partial)
	 (if* (eq (mp-info-state mp-info) :partial)
	    then ; this was set below. we will return the partial
		 ; at then end of the buffer
		 (setf (mp-info-state mp-info) :body)
		 (setq pos (mp-info-end mp-info))
	    else (multiple-value-setq (pos kind after) (scan-forward mp-info))
		 (setf (mp-info-after mp-info) after)
		 (setq cur (mp-info-cur mp-info)) ; scan-forward can change
		 )
	 
	 (if* (> pos cur)
	    then ; got something to return
		 (let* ((tocopy (min (- end start) (- pos cur)))
			(items tocopy))
		   (if* text-mode
		      then 
			   ; here is where we should do
			   ; external format processing
			   #+(and allegro (version>= 6 0 pre-final 1))
			   (multiple-value-setq (buffer items tocopy)
			     (octets-to-string
			      mpbuffer
			      :string buffer
			      :start cur
			      :end pos 
			      :string-start start
			      :string-end (length buffer)
			      :external-format external-format
			      :truncate t))
			   #-(and allegro (version>= 6 0 pre-final 1))
			   (dotimes (i tocopy)
			     (setf (aref buffer (+ start i))
			       (code-char (aref mpbuffer (+ cur i)))))
		      else 
			   (dotimes (i tocopy)
			     (setf (aref buffer (+ start i))
			       (aref mpbuffer (+ cur i)))))
		   (if* (zerop items)
		      then ; didn't find enough bytes to make 
			   ; a character
			   (if* (null (shift-buffer-up-and-read mp-info))
			      then ; no more bytes available
				   (return-from get-multipart-sequence nil))
			   ; loop around
		      else (setf (mp-info-cur mp-info) (+ cur tocopy))
			   (return-from get-multipart-sequence 
			     (+ start items))))
	  elseif (eq kind :partial)
	    then  ; may be a boundary, can't tell
		 (if* (null (shift-buffer-up-and-read mp-info))
		    then ; no more data, partial will never match
			 ; so return the partial, this special
			 ; state is recognized in this routine
			 (setf (mp-info-state mp-info) :partial)
			 ; loop around
			 )
	  elseif (or (eq kind :boundary)
		     (eq kind :last-boundary))
	    then ; hit a boundary, nothing more to return
		 (setf (mp-info-state mp-info) kind
		       (mp-info-cur   mp-info) pos)
		 (return-from get-multipart-sequence nil)))))))

  
(defun parse-multipart-header (header)
  ;; look for known patterns in the mulitpart header and return
  ;; the information we can find.  Header is the return value from
  ;; get-multipart-header
  ;;
  ;; return values:
  ;; 1.  nil, :eof, :file, :data, :nofile   - description of the header
  ;; 2. name  - name of the item
  ;; 3. filename - if type is :file then this is the filename
  ;; 4. content-type - if type is :file this this is the content-type
  (if* (and (consp header) (consp (car header)))
     then (let ((cd (assoc :content-disposition header :test #'eq))
		(ct (assoc :content-type header :test #'eq))
		(name)
		(filename)
		(content-type))
	    (if* (and cd
		      (consp (cadr cd))
		      (eq :param (car (cadr cd)))
		      (equal "form-data" (cadr (cadr cd))))
	       then (let ((fd (cddr (cadr cd))))
		      (let ((aname (assoc "name" fd :test #'equal)))
			(if* aname then (setq name (cdr aname))))
		      (let ((afname (assoc "filename" fd :test #'equal)))
			(if* afname then (setq filename (cdr afname))))))
	    (if* (and (consp ct) (stringp (cadr ct)))
	       then (setq content-type (cadr ct)))
	    
	    (values (if* filename 
		       then (if* (equalp filename "")
			       then :nofile
			       else :file)
		       else :data)
		    name
		    filename
		    content-type))
   elseif (null header)
     then :eof
     else nil ; doesn't match anything we know about
	  ))
		      
	  
(defun get-all-multipart-data (req &key (type :text) 
					(size 4096)
					(external-format 
					 *default-aserve-external-format*)
					(limit nil)
					)
  ;; retreive all the data for one multipart item
  ;;
  (let (res buffer (total-size 0) index)
    (loop
      (if* (null buffer)
	 then (setq buffer 
		(ecase  type 
		  (:text (make-string size))
		  (:binary (make-array size :element-type '(unsigned-byte 8))))
		index 0))
      (let ((nextindex (get-multipart-sequence 
			req buffer 
			:start index
			:external-format external-format)))
	(if* (null nextindex)
	   then (if* (> index 0)
		   then (incf total-size index)
			(push buffer res))
		(return))
	(if* (>= nextindex (length buffer))
	   then ; full buffer
		(incf total-size (length buffer))
		(if* (and limit (> total-size limit))
		   then ; we in the overlimit stage, just
			; keep reading but don't save
			(setq index 0)
		   else ; save away this full buffer
			(push buffer res)
			(setq buffer nil))
	   else (setq index nextindex))))
      
    ; read it all, data in res
    (if* (zerop total-size)
       then (case type
	      (:text "")
	      (:binary (make-array 0 :element-type '(unsigned-byte 8))))
     elseif (and limit (> total-size limit))
       then (values :limit total-size)	; over limit return
     elseif (null (cdr res))
       then ; just one buffer
	    (subseq (car res) 0 total-size)
       else ; multiple buffers, must build result
	    (let ((result (case type
			    (:text (make-string total-size))
			    (:binary (make-array total-size
						 :element-type
						 '(unsigned-byte 8))))))
	      (do ((to 0)
		   (buffs (nreverse res) (cdr buffs)))
		  ((null buffs))
		(replace result (car buffs)
			 :start1 to)
		(incf to (length (car buffs))))
	      result))))

		     
	      
		
	  
	  
		
    
    
  
  

;; end multipart code







		      
	      
(defun read-sequence-with-timeout (string length sock timeout)
  ;; read length bytes into sequence, timing out after timeout
  ;; seconds
  ;; return nil if things go wrong.
  (declare (ignorable timeout))
  (with-timeout-local (timeout nil)
    (let ((got 0))
      (loop
	(let ((this (rational-read-sequence string sock :start got)))
	  (if* (<= this got)
	     then (return nil) ; eof too early
	     else (setq  got    this)
		  (if* (>= got length ) then (return string))))))))
		
    
      

(defun drain-request-input (sock &optional limit)
  ;; After a response sent before the whole request was read, read and
  ;; discard what the client is still sending, until it closes its side,
  ;; limit bytes (if given) have been read, or for at most two seconds.
  ;; Closing a socket that has unread data resets the connection, and
  ;; the client can lose the response.
  ;; The socket's output isn't shut down first: in Allegro CL on
  ;; Windows, reads then stop once 64 KB have been read in all.
  (ignore-errors
   (mp:with-timeout (2 nil)
     (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8)))
	   (left limit)
	   (count))
       (loop
	 (if* (and left (<= left 0))
	    then (return))
	 (setq count (read-vector buffer sock
				  :end (if* left
					  then (min left (length buffer))
					  else (length buffer))))
	 (if* (zerop count)
	    then (return))
	 (if* left
	    then (decf left count)))))))

(defun drain-pending-input (sock limit)
  ;; Read and discard what has already arrived on sock, without waiting
  ;; for more, up to limit bytes.  After the body of a request has been
  ;; drained, this is a request the client pipelined behind it.  Left
  ;; unread, it makes closing the socket reset the connection, and on
  ;; Windows the client can lose the response.
  (ignore-errors
   (mp:with-timeout (2 nil)
     (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8)))
	   (left limit))
       (loop
	 (if* (or (<= left 0) (not (listen sock)))
	    then (return))
	 (let ((count (read-vector buffer sock
				   :end (min left (length buffer)))))
	   (if* (zerop count)
	      then (return))
	   (decf left count)))))))

(defvar *drain-too-large-body-limit* (* 1024 1024)
  ;; most bytes of a too-large chunked or read-to-close body to read
  ;; and discard after the response has been sent
  )

(defun drain-too-large-body (req sock)
  ;; The request body was too large and the response has been sent.
  ;; Read and discard the rest of the body so closing the socket
  ;; doesn't reset the connection and lose the response.
  (if* (request-has-continue-expectation req)
     then ;; the client was never sent a 100 Continue, so no body is coming
	  nil
     else (multiple-value-bind (length believe-it)
	      (header-slot-value-integer req :content-length)
	    ;; with a Content-Length, the check is made before any of
	    ;; the body is read, so all of it remains
	    (drain-request-input sock
				 (if* believe-it
				    then length
				    else *drain-too-large-body-limit*))
	    ;; a request the client sent after the body is still unread
	    (if* believe-it
	       then (drain-pending-input sock *drain-too-large-body-limit*)))))

(defun read-sock-line (sock buffer start chars-seen &optional limit)
  (declare (optimize (speed 3))
	   (type fixnum start)
	   (type (simple-array character (*)) buffer))
  ;; read a line of data into the socket buffer, starting at start.
  ;; return  buffer and index after last character in buffer.
  ;; get bigger buffer if needed.
  ;; If problems occur return nil.
  ;; If limit is given and the line is longer than limit characters,
  ;; return nil and :too-long.
  ;;
  ;; returns
  ;;   buffer
  ;;   num of chars in buff
  ;;   t if any characters have been read
  
  
  (let ((max (1- (length buffer))) ; leave room for the null after the line
	(prevch))
    (loop
      (let ((ch (read-char sock nil :eof)))
	(if* (eq ch :eof)
	   then (debug-format :info "eof on socket")
		(return-from read-sock-line nil))

	(if* (null (car chars-seen)) 
	   then (setf (car chars-seen) t))
	
	(if* (eq ch #\linefeed)
	   then (if* (eq prevch #\return)
		   then (decf start) ; back up to toss out return
			)
		(setf (schar buffer start) #\null) ; null terminate

		(return-from read-sock-line (values buffer start))
	   else ; store character
		;; limit counts the line's characters, not a CR before the LF
		(if* (and limit
			  (>= start (if* (eq ch #\return)
				       then (1+ (the fixnum limit))
				       else (the fixnum limit))))
		   then (return-from read-sock-line (values nil :too-long)))
		(if* (>= start max)
		   then ; must grow the string, but no bigger than a
			; line at the limit needs: the line, a CR and the
			; null
			(let* ((size (* (length buffer) 2))
			       (new-buffer
				(get-request-buffer
				 (if* limit
				    then (min size (+ (the fixnum limit) 2))
				    else size))))
			  (declare (type (simple-array character (*))
					 new-buffer))
			  (dotimes (i start)
			    (setf (schar new-buffer i) 
			      (schar buffer i)))
			  (setq max (1- (length new-buffer)))
			  (setq buffer new-buffer)))
		;  buffer is big enough
		(setf (schar buffer start) ch)
		(incf start))
	
	(setq prevch ch)))))
      
		      
				  
(defmethod request-query ((req http-request) &key (post t) (uri t)
						  (external-format 
						   *default-aserve-external-format*))
  ;; decode if necessary and return the alist holding the
  ;; args to this url.  In the alist items the value is the 
  ;; cdr of the alist item.
  ;;
  ;; If uri is true then we look for query information in the uri
  ;; (following a question mark)
  ;; If post is true and this is a post request then we look for
  ;; query information in the body of the query.
  ;; If both are true (and this is a post) then we look both places.
  ;;
  ;;
  (let ((alist (request-query-alist req))
	(signature (list post uri external-format)))
    
    (if* (not (eq alist :empty))
       then (let ((given-sig (getf (request-reply-plist req) 
				   'request-query-sig)))
	      (if* (equal given-sig signature)
		 then ; same args as before, cached value is legit
		      (return-from request-query alist))))
    
    (let (res)
      (if* uri
	 then (let ((arg (uri-query (request-uri req))))
		(if* arg
		   then (setq res (form-urlencoded-to-query
				   arg
				   :external-format external-format)))))
	      
      (if* post
	 then (if* (and (member (request-method req) '(:post :put :patch))
			(search ; sometimes other stuff added we can ignore
			 "application/x-www-form-urlencoded"
			 (header-slot-value req :content-type))
			)
		 then (setf res
			(append res
				(form-urlencoded-to-query
				 (get-request-body req)
				 :external-format external-format)))))
      (setf (getf (request-reply-plist req) 'request-query-sig)
	signature)
      (setf (request-query-alist req) res))))
			

(defun request-query-value (key req &key (post t) (uri t) (test #'equal)
					 (external-format 
						   *default-aserve-external-format*))
  ;; access the value of the given key in the request's 
  ;; request query.  We do this so often that it's useful
  ;; to make this a function
  (cdr (assoc key (request-query req :post post :uri uri
				 :external-format external-format)
	      :test test)))


(defsetf request-query-value 
    (key req &key (post t) (uri t) 
		  (test #'equal) (external-format 
				  *default-aserve-external-format*))
    (newvalue)
  ;; make it appear that the query alist contains this extra key/value
  `(let ((ent (assoc ,key (request-query ,req :post ,post :uri ,uri
					 :external-format ,external-format)
		    :test ,test)))
    (if* ent 
       then (setf (cdr ent) ,newvalue)
       else (push (cons ,key ,newvalue) (request-query-alist ,req)))
    
    ,newvalue))


(defun header-decode-integer (val)
  ;; if val is a string holding an integer return its value
  ;; and t,
  ;; else nil
  (if* val 
     then (let (ans)
	    (setq ans (string-to-number val 0 (length val)))
	    (if* (integerp ans)
	       then (values ans t)))))


(defun date-to-universal-time (date)
  ;; convert  a date string to lisp's universal time
  ;; we accept all 3 possible date formats

  (flet ((cvt (str start-end)
	   (let ((res 0))
	     (do ((i (car start-end) (1+ i))
		  (end (cdr start-end)))
		 ((>= i end) res)
	       (setq res 
		 (+ (* 10 res)
		    (- (char-code (schar str i)) #.(char-code #\0))))))))
    ;; check preferred type first (rfc1123 (formerly rfc822)):
    ;;  	Sun, 06 Nov 1994 08:49:37 GMT
    (multiple-value-bind (ok whole
			  day
			  month
			  year
			  hour
			  minute
			  second)
	(match-regexp 
	 "[A-Za-z]+, \\([0-9]+\\) \\([A-Za-z]+\\) \\([0-9]+\\) \\([0-9]+\\):\\([0-9]+\\):\\([0-9]+\\) GMT"
	 date
	 :return :index)
      (declare (ignore whole))
      (if* ok
	 then (return-from date-to-universal-time
		(encode-universal-time
		 (cvt date second)
		 (cvt date minute)
		 (cvt date hour)
		 (cvt date day)
		 (compute-month date (car month))
		 (cvt date year)
		 0))))
    
    ;; now second best format (but used by Netscape sadly):
    ;;		Sunday, 06-Nov-94 08:49:37 GMT
    ;;
    (multiple-value-bind (ok whole
			  day
			  month
			  year
			  hour
			  minute
			  second)
	(match-regexp
	 
	 "[A-Za-z]+, \\([0-9]+\\)-\\([A-Za-z]+\\)-\\([0-9]+\\) \\([0-9]+\\):\\([0-9]+\\):\\([0-9]+\\) GMT"
	 date
	 :return :index)
      
      (declare (ignore whole))
      
      (if* ok
	 then (return-from date-to-universal-time
		(encode-universal-time
		 (cvt date second)
		 (cvt date minute)
		 (cvt date hour)
		 (cvt date day)
		 (compute-month date (car month))
		 (cvt date year) ; cl does right thing with 2 digit dates
		 0))))
    
    
    ;; finally the third format, from unix's asctime
    ;;     Sun Nov  6 08:49:37 1994
    (multiple-value-bind (ok whole
			  month
			  day
			  hour
			  minute
			  second
			  year
			  )
	(match-regexp
	 
	 "[A-Za-z]+ \\([A-Za-z]+\\) +\\([0-9]+\\) \\([0-9]+\\):\\([0-9]+\\):\\([0-9]+\\) \\([0-9]+\\)"
	 date
	 :return :index)
      
      (declare (ignore whole))
      
      (if* ok
	 then (return-from date-to-universal-time
		(encode-universal-time
		 (cvt date second)
		 (cvt date minute)
		 (cvt date hour)
		 (cvt date day)
		 (compute-month date (car month))
		 (cvt date year)
		 0))))
      
      
    ))
    
    
    
    
	  
(defun compute-month (str start)
  ;; return the month number given a 3char rep of the string
  
  (case (schar str start)
    (#\A  
     (if* (eq (schar str (1+ start)) #\p)
	then 4 ; april
	else 8 ; august
	     ))
    (#\D 12) ; dec
    (#\F 2 ) ; feb
    (#\J
     (if* (eq (schar str (1+ start)) #\a)
	then 1 ; jan
      elseif (eq (schar str (+ 2 start)) #\l)
	then 7 ; july
	else 6 ; june
	     ))
    (#\M
     (if* (eq (schar str (+ 2 start)) #\r)
	then 3 ; march
	else 5 ; may
	     ))
    (#\N 11) ; nov
    (#\O 10)  ;oct
    (#\S 9) ; sept
    ))
    
     

(defun maybe-universal-time-to-date (ut-or-string &optional (time-zone 0))
  ;; given a ut or a string, only do the conversion on the string
  (if* (stringp ut-or-string) 
     then ut-or-string
     else (universal-time-to-date ut-or-string time-zone)))

(defparameter *saved-ut-to-date* nil)

(defun universal-time-to-date (ut &optional (time-zone 0))
  ;; convert a lisp universal time to rfc 1123 date
  ;;
  (let ((cval *saved-ut-to-date*))
    (if* (and (eql ut (caar cval))
	      (eql time-zone (cdar cval)))
       then ; turns out we often repeatedly ask for the same conversion
	    (cdr cval)
       else
	    (let ((*print-pretty* nil))
	      (multiple-value-bind
		  (sec min hour date month year day-of-week dsp tz)
		  (decode-universal-time ut time-zone)
		(declare (ignore tz dsp))
		(let ((ans
		       (format
			nil
			"~a, ~2,'0d ~a ~d ~2,'0d:~2,'0d:~2,'0d~@[ GMT~]"
			(svref '#("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")
			       day-of-week)
			date
			(svref '#(nil "Jan" "Feb" "Mar" "Apr" "May" "Jun"
				  "Jul" "Aug" "Sep" "Oct" "Nov" "Dec")
			       month)
			year
			hour
			min
			sec
			(= 0 time-zone))))
		  (setf *saved-ut-to-date* (cons (cons ut time-zone) ans))
		  ans))))))



;; ----- simple resource
;; Motivation for using private resource functions is discussed in rfe15865.

(defstruct sresource
  name   
  data	 ; list of buffers or (nil . buffers)
  create ; create new object for the buffer
  init	 ; optional - used to init buffers taken off the free list
  lock   ; When set to process-lock, size can be specified in get call.
  )

(defun create-sresource (&key create init 
			      (name (gensym (string :asres)))
			      (one-size (error "ONE_SIZE argument is required."))
			 &aux
			 (new (make-sresource :name name :create create :init init)))
  (if one-size
      ;; For fixed size resource, make the data slot a list
      ;;  that can be modified with atomic push and pop.
      (setf (sresource-data new) (list nil))
    ;; If size can vary, we have to use a lock;
    ;;  data can be a simple list.
    (setf (sresource-lock new) (mp:make-process-lock :name name)))
  new)

(defun get-sresource (sresource &optional size 
		      &aux to-return 
			   (lock (sresource-lock sresource)))
  ;; get a new resource. If size is given then ask for at least that
  ;; size
  (when (and size (null lock))
    (error "Size cannot be specified for sresource ~A" (sresource-name sresource)))
  
  
  ;; force new ones to be allocated
  (if lock
      (mp:with-process-lock (lock)
	(let ((buffers (sresource-data sresource)))
	  (if* size
	     then ;; must get one of at least a certain size
		  (dolist (buf buffers)
		    (if* (>= (length buf) size)
		       then (setf (sresource-data sresource)
			      (delete buf buffers :test #'eq))
			    (setq to-return buf)
			    (return)))
	    
		  ;; none big enough
	      
	     else ;; just get any buffer
		  (if* buffers
		     then (setf (sresource-data sresource) (cdr buffers))
			  (setq to-return (car buffers)))
		
		  )))
    (setq to-return (pop-atomic (cdr (sresource-data sresource)))))
  
  (if* to-return
     then ;; found one to return, must init
	    
	  (let ((init (sresource-init sresource)))
	    (if* init
	       then (funcall init sresource to-return)))
	  to-return
     else ;; none big enough, so get a new buffer.
	  (funcall (sresource-create sresource)
		   sresource
		   size)))
  
(defun free-sresource (sresource buffer &aux (lock (sresource-lock sresource)))
  ;; return a resource to the pool
  ;; we silently ignore nil being passed in as a buffer
  (when buffer 
    (if lock
	(mp:with-process-lock (lock)
	  ;; if debugging
	  (if* (member buffer (sresource-data sresource) :test #'eq)
	     then (error "freeing freed buffer from ~A" (sresource-name sresource)))
	  ;;
	    
	  (push buffer (sresource-data sresource)))
      (push-atomic buffer (cdr (sresource-data sresource)))))
  nil)




;; ----- request line buffer:
;;
;; Each thread that reads requests (see http-worker-thread and
;; start-simple-server) binds *request-buffer* and reuses that one
;; buffer for every request line it reads.  When a longer line needs
;; a bigger buffer, the thread keeps the bigger one.  The global value
;; is left unbound, so a thread that didn't bind it gets a new buffer
;; each time rather than one shared with other threads.

(defun get-request-buffer (&optional (size 2048))
  ;; return this thread's request buffer, at least size characters long.
  ;; A new, larger buffer is never the one the caller passed in, so the
  ;; caller can copy from the old to the new one.
  (if* (not (boundp '*request-buffer*))
     then (make-array size :element-type 'character)
     else (let ((buffer *request-buffer*))
	    (if* (and buffer (>= (length buffer) size))
	       then buffer
	       else (setq *request-buffer*
		      (make-array size :element-type 'character))))))



	    
;;-----------------


(defun string-to-number (string &optional (start 0) (end (length string)))
  ;; convert the string into a number.
  ;; the number is integer base 10
  ;; this is faster than creating a string input stream and
  ;; doing a lisp read
  ;; string must be a simple string
  ;;
  ;; we allow whitespace before and after the number, anything else
  ;; will cause us to return 0
  ;;
  (let ((ans)
	(state :pre))
    (do ((i start)
	 (ch)
	 (digit))
	((>= i end)
	 (if* (member state '(:number :post) :test #'eq)
	    then ans
	    else nil))
      
      (setq ch (schar string i)
	    digit (- (char-code ch) #.(char-code #\0)))
      
      (case state
	(:pre (if* (member ch '(#\space #\tab #\linefeed #\return) :test #'eq)
		 then (incf i)
		 else (setq state :number-first)))
	(:number-first
	 (if* (<= 0 digit 9)
	    then (setq ans digit)
		 (incf i)
		 (setq state :number) ; seen a digit
	    else (return-from string-to-number nil) ; bogus
		 ))
	(:number
	 (if* (<= 0 digit 9)
	    then (setq ans (+ (* ans 10) digit))
		 (incf i)
	    else (setq state :post)))
	
	(:post 
	 (if* (member ch '(#\space #\tab #\linefeed #\return) :test #'eq)
	    then (incf i)
	    else (return-from string-to-number nil)))))))
	
(defun get-host-port (string &optional (port 80))
  ;; return the host and port from the string 
  ;; which should have the form: "www.foo.com" or "www.foo.com:9000"
  ;;
  ;; port is the default value for the port arg
  ;;
  ;; return two values:
  ;;	host	string
  ;;	port	integer
  ;; or nil if there host string is malformed.
  ;;
  (let ((parts (split-on-character string #\:)))
    (if* (null (cdr parts))
       then (values (car parts) port)
     elseif (null (cddr parts))
       then ; exactly two
	    (if* (equal "" (cadr parts))
	       then ; treat nothing after a colon like no colon present
		    (values (car parts) port)
	       else (setq port (string-to-number (cadr parts)))
		    (if* port
		       then (values (car parts) port))))))

;------
(defun get-micro-real-time ()
  (multiple-value-bind (secs usecs) (excl::acl-internal-real-time)
    (+ (* 1000000 (- secs excl::base-for-internal-real-time))
	 usecs)))
      
;-------

(defun ensure-stream-lock (stream)
  ;; ensure that the stream has a lock object on it so that
  ;; it can be used as log stream.
  ;;
  ;; return the stream object passed in.
  ;;
  (if* (and (streamp stream)
	    (null (getf (excl::stream-property-list stream) :lock)))
     then (setf (getf (excl::stream-property-list stream) :lock)
	    (mp:make-process-lock)))
  stream)
	  
	
		
	
;;-------------------
;; authorization

(defmethod get-basic-authorization ((req http-request))
  ;; return the basic authorization information for this request, if any
  ;; 
  ;; basic authorization is used when a name/password dialog is
  ;; put up by the browser
  ;;
  ;; if authorization info in found this request, return two values
  ;;  name
  ;;  password
  ;;
  (let ((auth-value (header-slot-value req :authorization)))
    (if* auth-value
       then (let ((words (split-into-words
                          ;; Only consider the first Auth header if there is
                          ;; more than one.
                          (first (delimited-string-to-list auth-value #\,)))))
	      (if* (equalp (car words) "basic")
		 then (values-list (split-on-char-once (base64-decode (cadr words)) #\:)))))))

(defun split-on-char-once (string char)
  ;; split the given string on the given character 
  ;; and return a list of prefix and suffix
  ;; If the character isn't present then act as if 
  ;; it is present after the string 
  (let ((pos (position char string)))
    (if* pos
       then (list (subseq string 0 pos)
                  (if* (>= (1+ pos) (length string))
                     then ""
                     else (subseq string (1+ pos))))
       else (list string ""))))

  
(defmethod set-basic-authorization ((req http-request) realm)
  ;; declare that you want to get authentication information
  ;; for the given realm.
  ;; This must be called after with-http-response and before
  ;; with-http-body
  (setq realm (string realm))
  (setf (reply-header-slot-value req :www-authenticate)
    (format nil "Basic realm=~s" realm)))
    


;=======

(defun bulk-set-reply-headers (req headers)
  ;; given an alist list of headers to set, set the header info
  ;; in the correct place (given fast vrs slow headers)
  (let ((fast-headers *fast-reply-headers*)
	(current-headers (request-reply-headers req)))
    (dolist (header headers)
      (let ((this (car header))
	    (ent))
	(if* (setq ent (assoc this fast-headers :test #'eq))
	   then ; a fast one
		(setf (slot-value req (second ent)) (cdr header))
	   else ; a slow one
		(if* (null (setq ent (assoc this 
					    current-headers :test #'eq)))
		   then ; not present yet
			(push (setq ent (cons this nil)) current-headers))
		(setf (cdr ent) (cdr header)))))
    (setf (request-reply-headers req) current-headers)))
	

(defun code-to-response (code)
  ;; return response object for the given code
  (let ((obj (find code *responses* :key #'response-number)))
    (if* (null obj)
       then (push (setq obj (make-resp code "unknown code")) *responses*))
    obj))
  


;===============
; initially in the webactions codde, now here:
;;------- support for storing variables in the request object

(defun request-variable-value (req name)
  ;; get the value of the named variable in the request variable list
  ;;
  (cdr (assoc name (getf (request-reply-plist req) 'variables) 
	      :test #'equal)))

(defsetf request-variable-value .inv-request-variable-value)

(defun .inv-request-variable-value (req name newvalue)
  (let ((ent (assoc name (getf (request-reply-plist req) 'variables) 
		    :test #'equal)))
    (if* ent
       then (setf (cdr ent) newvalue)
       else ; must add an ent
	    (push (cons name newvalue) 
		  (getf (request-reply-plist req) 'variables))
	    newvalue)))


;===============

;; Copied from AG code lisp/http/shared/http.cl
;; Modified to remove defaults specific to AG, and to allow caller to
;; parametrize some behavior.
;; Streaming request bodies.    rfe14295

;; API to access the body of a server request through a (possibly modified)
;; stream.   Comparable to get-client-request-response-stream API for
;; client requests.   Neither API is exported because each interacts too
;; delicately with other Aserve internals.
;;
;; Even internally, the preferred usage is through the macro with-body-input-stream.
;; Calls to get-request-body will return "" if the macro or function
;; have been invoked for a request.  
;; 
   
(defmacro with-body-input-stream ((var req &key if-unavailable encoding-table
				       external-format)
				  &body body)
  ;; Evaluate body with var bound to a stream that may supply modified or
  ;;  expanded characters or octets from the request socket.
  ;;  Built-in functions take care of chunking and gzip compression.
  ;;  The caller can supply other transformations.
  ;;  If the stream is EQ to the request-socket, then no transformation
  ;;  was done.
  ;;
  ;; if-unavailable  -- This expression is evaluated instead of the body,
  ;;        if the stream is not available;  for example, if get-request-body
  ;;        was already called.
  ;; encoding-table  -- An a-list of entries of the form
  ;;                       (encoding-name-string function)
  ;;                    or (:otherwise function)
  ;;        Each key in the a-list is matched to the content-encoding
  ;;         header in the request.  
  ;;         When a match is found, the function is called.
  ;;
  ;;        The function gets 3 arguments: request, stream, encoding-string.
  ;;        It returns 3 values: 
  ;;                   a (possibly modified) stream, 
  ;;                   t if the stream must be closed by the caller (the macro does it),
  ;;                   t if the caller must read to eof (the macro does this too).
  ;; 
  ;;         If a match is not found, then the :otherwise entry is used.
  ;;         If the :otherwise entry is not present, the stream is returned
  ;;            with external format :octets.
  ;;
  ;; If the stream is eq to the request socket, or if a user-supplied function returns
  ;; a third value of nil, the body code is responsible for leaving the stream in the
  ;; appropriate position.
  ;;
  ;; external-format  -- The default external format if content-type does not
  ;;         specify a charset.  The default is *default-aserve-external-format*.

  (let ((must-close (gensym)) (must-flush (gensym)))
    `(multiple-value-bind (,var ,must-close ,must-flush)
	 (get-body-input-stream ,req ,encoding-table ,external-format)
       (if ,var
	   (unwind-protect (progn ,@body)
	     (when ,must-flush (exhaust-body-stream ,var))
	     (when ,must-close (close ,var)))
	 ,if-unavailable))))

(defun get-body-input-stream (req encoding-table external-format)
  ;; This function returns nil if the body stream is no longer available,
  ;; otherwise it returns three values:
  ;;       a stream as described above, 
  ;;       t if the caller must close the stream before discarding it, or nil,
  ;;       t if the caller must read to eof before closing, or nil.

  (if (request-request-body req)
      (values nil nil)
    (let* ((length (parse-integer (header-slot-value req :content-length) :junk-allowed t))
	   (str (cond (length
		       (make-instance-truncated-stream+byte-length+input-handle length (request-socket req)))
		      ((equalp "chunked" (header-slot-value req :transfer-encoding))
		       (make-instance-unchunking-stream+input-handle (request-socket req)))
		      (t (request-socket req))))
	   (enc (header-slot-value req :content-encoding))
	   entry must-close (must-flush t))
      (cond
       ((null enc)
	(setf (stream-external-format str) 
	      (request-character-encoding req external-format)))
       ((or (string-equal enc "gzip") (string-equal enc "deflate"))
	(setq str (make-instance 'util.zip:inflate-stream :input-handle str)))
       ((setq entry (assoc enc encoding-table :test #'string-equal))
	(multiple-value-setq (str must-close must-flush) (funcall (second entry) req str enc)))
       ((setq entry (assoc :otherwise encoding-table))
	(multiple-value-setq (str must-close must-flush) (funcall (second entry) req str enc)))
       (t (setf (stream-external-format str) :octets)))
      (setf (request-request-body req) "")
      (values str must-close (if (eq str (request-socket req)) nil must-flush)))))


(defun request-character-encoding (req external-format)
  (let* ((type (header-slot-value req :content-type))
         (charset (and type (nth-value 2 (match-re ";\\s*charset\\s*=\\s*([^;\\s]+)" type :case-fold t)))))
    ;; Charset value might be quoted, according to MIME syntax.
    ;; Space around the "=" is not allowed by rfc7231 section-3.1.1.1 but let's accept anyway.
    (when (and charset
               (> (length charset) 2)
               (char= #\" (aref charset 0) (aref charset (1- (length charset)))))
      (setf charset (subseq charset 1 (1- (length charset)))))
    (or (when charset (find-external-format charset :errorp nil))
        (when external-format (find-external-format external-format :errorp nil))
	(find-external-format *default-aserve-external-format*))))

(def-stream-class truncated-stream (terminal-simple-stream http-stream)
  ((remaining :initarg :byte-length :accessor octets-remaining)))

;; Mention class in make-instance after class def to avoid bug24329.
(defun make-instance-truncated-stream+byte-length+input-handle
  (byte-length input-handle)
  (make-instance 'truncated-stream :byte-length byte-length :input-handle input-handle))


(defmethod print-object ((obj truncated-stream) stream)
  (print-unreadable-object (obj stream :type t :identity t)
    (format stream "~:d remaining" (octets-remaining obj))))

(defmethod device-read ((stream truncated-stream) buffer start end blocking)
  (with-stream-class (truncated-stream stream)
    (unless buffer
      (setf buffer (sm excl::buffer stream)))
    (setf end (or end (length buffer)))
    (let ((rem (octets-remaining stream)))
      (when (zerop rem) (return-from device-read -1))
      (when (> (length buffer) rem) (setf end (min end (+ start rem))))
      (let ((read (call-next-method stream buffer start end blocking)))
        (when (> read 0) (decf (octets-remaining stream) read))
        read))))

(defmethod device-close ((stream truncated-stream) abort)
  (declare (ignore abort))
  t) ;; Closing the wrapper should not close the inner stream

(defun exhaust-body-stream (stream)
  (handler-case (loop (read-byte stream))
    (end-of-file ())
    (stream-closed-error ())))


;============
(defun enable-keepalive (socket)
  (if* *enable-keepalive*
     then (ignore-errors
           ;; not supported in all ports so ignore
           ;; any error doing this.
           (socket:set-socket-options socket :keepalive t)
           (if* (and (fixnump *enable-keepalive*)
                     (> *enable-keepalive* 0))
              then (socket:set-socket-options socket :tcp-keepalive-idle-time *enable-keepalive*)))))

                   
          
(defmethod seize-request ((req http-request))
  (setf (request-seized req) t))


(defmethod seize-request-finish ((req http-request) &key (close t))
  (let ((*wserver* (request-wserver req))) ;; for logging support
    (setf (request-reply-date req) (get-universal-time))
    (setf (request-reply-microtime req) (get-micro-real-time))
		  
    (log-request req)
    (free-req-header-block req)
    
    (if* close
       then (ignore-errors (force-output-noblock (request-socket req)))
            (ignore-errors (close (request-socket req) :abort t)))))


