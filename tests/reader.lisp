;;; Tests for the reader

(defpackage :reader-tests
  (:use :cl :lisp-unit))

(in-package "READER-TESTS")

;; Write INPUT to the master side of a new pty, as if a user had typed
;; it at a terminal, then call FUNCTION with a stream reading from the
;; slave side.  The pty is in canonical mode, so a ^D sends any partial
;; line, and a ^D at the start of a line is an EOF.  Reads that would
;; wait for more input give up after TIMEOUT seconds and return
;; :TIMEOUT.
(defun call-with-terminal-input (input function &key (timeout 2))
  (multiple-value-bind (status master slave)
      (unix:unix-openpty nil nil nil)
    (assert (zerop status) () "openpty failed")
    (let ((terminal (sys:make-fd-stream master :input nil :output t))
	  (stream (sys:make-fd-stream slave :input t :timeout timeout)))
      (unwind-protect
	   (progn
	     (write-string input terminal)
	     (finish-output terminal)
	     (handler-case
		 (let ((*package* (find-package "READER-TESTS")))
		   (funcall function stream))
	       (sys:io-timeout () :timeout)))
	(close stream)
	(close terminal)))))

(defun read-from-terminal (input)
  (call-with-terminal-input input
			    #'(lambda (stream)
				(read stream nil :eof))))

(define-test read-eof-at-terminal
  (:tag :reader)
  ;; One ^D at the start of a line is enough to make READ return.
  (assert-eql :eof (read-from-terminal (format nil "~C" #\^D)))
  ;; After "foo", the first ^D sends the partial line and the second is
  ;; the EOF that ends the token.
  (assert-eql 'foo (read-from-terminal (format nil "foo~C~C" #\^D #\^D)))
  (assert-equal ''foo (read-from-terminal (format nil "'foo~C~C" #\^D #\^D))))

(define-test read-continues-after-eof-at-terminal
  (:tag :reader)
  ;; A terminal EOF is transient: READ reports it once, and later input
  ;; can still be read.
  (assert-equal '(:eof foo)
		(call-with-terminal-input
		 (format nil "~Cfoo~%" #\^D)
		 #'(lambda (stream)
		     (list (read stream nil :eof)
			   (read stream nil :eof))))))

(define-test read-consumes-whitespace-at-terminal
  (:tag :reader)
  ;; READ consumes the whitespace that ends a token, so READ-LINE gets
  ;; the next line.
  (assert-equal '(foo "bar")
		(call-with-terminal-input
		 (format nil "foo~%bar~%")
		 #'(lambda (stream)
		     (list (read stream)
			   (read-line stream))))))


;;;; #: and package markers.

(define-test sharp-colon.package-marker
  (:tag :reader)
  ;; A package marker in the token after #: is an error, wherever it
  ;; appears and however many of them there are.
  (dolist (string '("#:foo:bar" "#:foo::bar" "#::foo" "#:foo:"
		    "#:foo:bar:baz"))
    (assert-error 'reader-error (read-from-string string) string)))

(define-test sharp-colon.delimiter-ends-token
  (:tag :reader)
  ;; A character that ends the token is not a package marker, even if
  ;; it is a colon.  Here the colon ends the token after #:foo, so
  ;; there is nothing to complain about.
  (let ((*readtable* (copy-readtable)))
    (set-syntax-from-char #\: #\space)
    (let ((symbol (read-from-string "#:foo:bar")))
      (assert-false (symbol-package symbol))
      (assert-equal "FOO" (symbol-name symbol)))))

(define-test sharp-colon.escaped-package-marker
  (:tag :reader)
  ;; An escaped colon is not a package marker, so these name uninterned
  ;; symbols whose names contain a colon.  Only the colon is escaped in
  ;; the first one, so the rest of the token is still upcased.
  (let ((symbol (read-from-string "#:foo\\:bar")))
    (assert-false (symbol-package symbol))
    (assert-equal "FOO:BAR" (symbol-name symbol)))
  (let ((symbol (read-from-string "#:|foo:bar|")))
    (assert-false (symbol-package symbol))
    (assert-equal "foo:bar" (symbol-name symbol))))

(define-test sharp-colon.read-suppress
  (:tag :reader)
  ;; With *READ-SUPPRESS* true, #: returns NIL instead of complaining
  ;; about the package marker.
  (assert-false (let ((*read-suppress* t))
		  (read-from-string "#:foo:bar"))))

(define-test sharp-colon.readtable-package-marker
  (:tag :reader)
  ;; Being a package marker is a constituent trait, and CLHS 2.1.4.2
  ;; says SET-SYNTAX-FROM-CHAR does not copy constituent traits.  #:
  ;; must therefore agree with READ-TOKEN: giving another character
  ;; colon's syntax does not make it a marker, and giving colon some
  ;; other character's syntax does not stop it from being one.
  (let ((*readtable* (copy-readtable)))
    (set-syntax-from-char #\! #\:)
    ;; READ-TOKEN still reads this as one symbol, so #: must too.
    (assert-equal "FOO!BAR" (symbol-name (read-from-string "foo!bar")))
    (let ((symbol (read-from-string "#:foo!bar")))
      (assert-false (symbol-package symbol))
      (assert-equal "FOO!BAR" (symbol-name symbol))))
  (let ((*readtable* (copy-readtable)))
    (set-syntax-from-char #\: #\a)
    ;; READ-TOKEN still looks for a package here, so #: must still
    ;; reject the marker.
    (assert-error 'lisp::reader-package-error
		  (read-from-string "no-such-package-673:bar"))
    (assert-error 'reader-error (read-from-string "#:no-such-package-673:bar"))))
