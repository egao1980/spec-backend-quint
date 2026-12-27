(defpackage #:spec-backend-quint/tests
  (:use #:cl #:rove #:spec-protocol #:spec-backend-quint)
  (:shadow #:step) ; an action of the specs
  (:shadowing-import-from #:rove #:run-tests))
(in-package #:spec-backend-quint/tests)

(defun fixture (name)
  (asdf:system-relative-pathname "spec-backend-quint" (format nil "tests/fixtures/~a" name)))

(defun fixture-text (name)
  "Read a fixture as UTF-8. Drop CR so a Windows checkout (CRLF) still matches LF emit."
  (with-open-file (in (fixture name) :external-format :utf-8)
    (let* ((text (make-string (file-length in)))
           (n (read-sequence text in)))
      (remove #\Return (subseq text 0 n)))))

(defmacro with-quint (&body body)
  "Run BODY only when the quint CLI is installed (QUINT_BIN or PATH); otherwise SKIP."
  `(if (quint-available-p)
       (progn ,@body)
       (skip "quint not installed")))

(defmacro with-apalache (&body body)
  `(if (verify-available-p)
       (progn ,@body)
       (skip "quint cannot run Apalache here: no quint, no JAVA_HOME (JDK >= 17), or Windows")))
