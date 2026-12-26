(in-package :cl-user)
(defpackage woo-test.connection-end
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :*clackup-additional-args*
                :*clack-test-access-port*)
  (:import-from :trivial-utf-8
                :string-to-utf-8-bytes
                :utf-8-bytes-to-string))
(in-package :woo-test.connection-end)

(defun streaming-app (env)
  (declare (ignore env))
  (lambda (responder)
    (let ((writer (funcall responder '(200 (:content-type "text/plain; charset=utf-8")))))
      (funcall writer (format nil "h~Cllo " (code-char 233)))
      (funcall writer (string-to-utf-8-bytes "world") :close t))))

(defun list-app (env)
  (declare (ignore env))
  '(200 (:content-type "text/plain") ("Hello")))

(defun request (version &key ssl)
  "The whole reply to GET / with Connection: close, up to the end of the
connection. With SSL, an end without a close_notify is an error."
  (let ((socket (usocket:socket-connect "127.0.0.1" *clack-test-access-port*
                                        :element-type '(unsigned-byte 8)
                                        :timeout 10)))
    (unwind-protect
         (let ((stream (usocket:socket-stream socket))
               (octets (make-array 0 :element-type '(unsigned-byte 8)
                                     :adjustable t :fill-pointer t)))
           (when ssl
             (setf stream (cl+ssl:make-ssl-client-stream stream :verify nil
                                                                :hostname "localhost")))
           (write-sequence (string-to-utf-8-bytes
                            (format nil "GET / HTTP/~A~C~CHost: localhost~C~CConnection: close~C~C~C~C"
                                    version #\Return #\Newline #\Return #\Newline
                                    #\Return #\Newline #\Return #\Newline))
                           stream)
           (finish-output stream)
           (loop for byte = (read-byte stream nil)
                 while byte
                 do (vector-push-extend byte octets))
           (utf-8-bytes-to-string (coerce octets '(simple-array (unsigned-byte 8) (*)))))
      (ignore-errors (usocket:socket-close socket)))))

(defun body-of (reply)
  (subseq reply (+ 4 (search (coerce '(#\Return #\Newline #\Return #\Newline) 'string) reply))))

(deftest http-1.0-streaming
  (let ((clack.test:*clack-test-handler* :woo))
    (testing-app "A streamed reply to an HTTP/1.0 client is not chunked"
        #'streaming-app
      (let ((reply (request "1.0")))
        (ok (not (search "transfer-encoding" reply :test #'char-equal)))
        (ok (equal (body-of reply) (format nil "h~Cllo world" (code-char 233))))))))

(deftest tls-close-notify
  (let ((clack.test:*clack-test-handler* :woo)
        (*clackup-additional-args* '(:ssl-cert-file #P"t/certs/localhost.crt"
                                     :ssl-key-file #P"t/certs/localhost.key"))
        (clack.test:*use-https* t)
        (dex:*not-verify-ssl* t))
    (testing-app "A TLS connection ends with a close_notify"
        #'list-app
      (loop repeat 3
            do (ok (search "Hello" (request "1.1" :ssl t)))))))
