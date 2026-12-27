(in-package #:spec-backend-quint/tests)

(setup
  (process-backend-uiop:use-uiop-process-backend)
  (json-backend-jzon:use-jzon-backend)
  (use-quint-backend))

(deftest backend-is-installed
  (ok (typep *spec-backend* 'quint-backend)))

(deftest missing-tool-signals
  (ok (signals (typecheck 'spec-protocol.examples:bank :backend (make-quint-backend :program "/nonexistent/quint"))
               'spec-tool-missing-error)))

(deftest quint-call-is-time-bounded
  ;; `sleep 30` stands in for a quint call that hangs.
  (if (uiop:os-windows-p)
      (skip "no sleep(1) on Windows")
      (let ((start (get-internal-real-time)))
        (ok (signals (run-quint (make-quint-backend :program "sleep" :timeout 0.5) "30" '())
                     'spec-tool-error))
        (ok (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second))
            "killed at the timeout"))))

(defun call-with-tool (name text function)
  "Call FUNCTION with a new directory that holds the file NAME with TEXT."
  (let* ((dir (uiop:ensure-directory-pathname
               (cl-stack-pathlib:path-pathname
                (cl-stack-pathlib:make-temp-directory :prefix "quint-tool-"))))
         (file (uiop:merge-pathnames* (uiop:parse-unix-namestring name) dir)))
    (unwind-protect
         (progn
           (ensure-directories-exist file)
           (with-open-file (out file :direction :output) (write-string text out))
           (funcall function dir))
      (cl-stack-pathlib:rmtree dir :missing-ok t))))

(deftest quint-installed-by-npm-on-windows
  ;; npm puts quint.cmd on PATH, no quint.exe (ui-spec#4)
  (if (not (uiop:os-windows-p))
      (skip "Windows only")
      (call-with-tool
       "quint-stand-in.cmd" (format nil "@echo off~c~%echo args %*~c~%" #\Return #\Return)
       (lambda (dir)
         (let ((path (uiop:getenv "PATH"))
               (backend (make-quint-backend :program "quint-stand-in")))
           (unwind-protect
                (progn
                  (setf (uiop:getenv "PATH")
                        (format nil "~a;~a" (string-right-trim "\\" (uiop:native-namestring dir)) path))
                  (ok (quint-available-p backend) "found under its bare name")
                  (multiple-value-bind (code out) (run-quint backend "run" '("--invariant" "a < b and c > 1"))
                    (ok (eql 0 code))
                    (ok (search "a < b and c > 1" out) "an expression reaches it as one argument")))
             (setf (uiop:getenv "PATH") path)))))))

(deftest java-home-of-this-system
  (let ((java (if (uiop:os-windows-p) "bin/java.exe" "bin/java")))
    (call-with-tool
     java ""
     (lambda (dir)
       (let* ((home (string-right-trim "/\\" (uiop:native-namestring dir)))
              (*java-home* home))
         (ok (java-available-p) java)
         (flet ((path-given-to-quint ()
                  (nth-value 1 (if (uiop:os-windows-p)
                                   (run-quint (make-quint-backend :program "cmd.exe") "/d"
                                              '("/c" "echo %PATH%") :java t)
                                   (run-quint (make-quint-backend :program "printenv") "PATH" '()
                                              :java t)))))
           (ok (eql 0 (search (format nil "~a/bin~a" home (uiop:inter-directory-separator))
                              (path-given-to-quint)))
               "its bin/ is the first entry of quint's PATH")))))
    (call-with-tool
     "bin/other" ""
     (lambda (dir)
       (let ((*java-home* (uiop:native-namestring dir)))
         (ok (not (java-available-p)) "a JAVA_HOME without java"))))))

(deftest verify-needs-quint-java-and-a-startable-apalache
  (call-with-tool
   (if (uiop:os-windows-p) "bin/java.exe" "bin/java") ""
   (lambda (dir)
     (let ((*java-home* (string-right-trim "/\\" (uiop:native-namestring dir)))
           (no-quint (make-quint-backend :program "/nonexistent/quint")))
       (ok (not (verify-available-p no-quint)) "no quint")
       (with-quint
         (ok (eq (not (uiop:os-windows-p)) (verify-available-p))
             "quint and Java: everywhere but on Windows")
         (let ((*java-home* nil))
           (ok (not (verify-available-p)) "no Java")))))))

(deftest typecheck-bank
  (with-quint
    (let ((r (typecheck 'spec-protocol.examples:bank)))
      (ok (eq :ok (result-status r)))
      (ok (null (result-errors r))))))

(defspec ill-typed (:module "IllTyped")
  (var x int)
  (action init (setf x 0))
  (action bad (setf x (:lisp "not emitted"))))

(defspec ill-typed-quint (:module "IllTypedQuint" :clos nil)
  (var x int)
  (action init (setf x 0))
  (:spec-only (action bad (setf x (:raw "\"s\"")))))

(deftest typecheck-reports-errors
  (with-quint
    (let ((r (typecheck 'ill-typed-quint)))
      (ok (eq :error (result-status r)))
      (ok (some (lambda (e) (search "QNT000" e)) (result-errors r))))))

(deftest run-tests-bank
  (with-quint
    (let ((r (spec-protocol:run-tests 'spec-protocol.examples:bank)))
      (ok (eq :ok (result-status r)))
      (ok (equal '("happyTest") (result-passed r))))))

(deftest simulate-and-replay
  (with-quint
    (let ((r (simulate 'spec-protocol.examples:bank :seed 11 :n-traces 2 :max-steps 6)))
      (ok (eq :ok (result-status r)))
      (ok (= 2 (length (result-traces r))))
      (dolist (tr (result-traces r))
        (ok (typep (spec-protocol.mbt:replay-trace (spec-protocol.mbt:make-clos-driver 'spec-protocol.examples:bank) tr)
                   'spec-protocol.examples:bank))))))

(deftest a-map-grows-by-put-in-both-projections
  (with-quint
    (let ((r (simulate 'growing-map :seed 1 :n-traces 1 :max-steps 4)))
      (ok (eq :ok (result-status r)))
      (let ((m (growing-map-m (spec-protocol.mbt:replay-trace
                               (spec-protocol.mbt:make-clos-driver 'growing-map)
                               (first (result-traces r))))))
        (ok (= 5 (length (map-pairs m))) "a key per step")))))

(deftest set-key-without-the-key-fails-in-both-projections
  (with-quint
    (ok (not (eq :ok (handler-case (result-status (simulate 'missing-key :seed 1 :n-traces 1
                                                                         :max-steps 4))
                       (spec-error () :signalled))))))
  (let ((x (make-instance 'missing-key)))
    (init x)
    (ok (signals (step x) 'spec-error))))

(deftest simulate-finds-violation
  (with-quint
    ;; an ad-hoc invariant expression that the model can break: a never exceeds 2
    (let ((r (simulate 'spec-protocol.examples:bank :invariants '("balances.get(\"a\") <= 2")
                                                    :seed 3 :max-steps 8 :max-samples 50)))
      (ok (eq :violation (result-status r)))
      (ok (result-seed r))
      (ok (= 1 (length (result-traces r))))
      (ok (signals (check 'spec-protocol.examples:bank :invariants '("balances.get(\"a\") <= 2") :seed 3 :max-steps 8)
                   'spec-invariant-violation)))))

(deftest compile-to-tlaplus
  (with-apalache
      (let ((r (compile-spec 'spec-protocol.examples:bank :target :tlaplus)))
        (ok (eq :ok (result-status r)))
        (ok (uiop:string-prefix-p "---- MODULE BankTest" (result-output r))))))

(deftest verify-with-apalache
  (with-apalache
      (let ((r (verify 'spec-protocol.examples:bank :max-steps 3)))
        (ok (eq :ok (result-status r)))
        (ok (eq :apalache (result-tool r))))))

(defspec small-counter (:module "SmallCounter" :clos nil)
  (var n int)
  (action init (setf n 0))
  (action step (if (< n 3) (incf n) (setf n 0)))
  (invariant small (<= n 3)))

(deftest verify-with-tlc
  ;; quint compiles to TLA+ with Apalache first
  (with-apalache
    (let ((r (verify 'small-counter :invariants '(small) :checker :tlc)))
      (ok (eq :ok (result-status r)))
      (ok (eq :tlc (result-tool r))))))
