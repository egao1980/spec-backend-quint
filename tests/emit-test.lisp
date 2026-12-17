(in-package #:spec-backend-quint/tests)

(deftest bank-golden
  (ok (string= (fixture-text "bank.qnt") (emit-to-string (find-spec 'spec-protocol.examples:bank)))
      "emitted Quint matches tests/fixtures/bank.qnt (regenerate with (emit …), never by hand)"))

(defspec frame (:module "Frame")
  (var x int)
  (var y int)
  (var z int)
  (action init (setf x 0 y 0 z 0))
  (action only-x (incf x))
  (action branchy (if (> x 0) (setf x 0) (setf y 1)))
  (action matchy (match (if (> x 0) :pos :zero) (:pos (setf x 0)) (_ (setf y 1 z 1))))
  (action guarded (:requires (> y 0)) (:guard (< x 10)) (decf y))
  (action sequenced
    (setf z 1)
    (if (> x 0) (all (setf x 0) (if (> y 0) (setf y 0))) (setf y 1)))
  (action nested-partial
    (if (> x 0)
        (all (setf x 0) (if (> y 0) (setf y 0)))
        (let ((k 1)) (match (if (> k 0) :pos :zero) (:pos (setf z k)) (_ (setf x k)))))))

(defun emitted (name)
  (let ((text (emit-to-string (find-spec 'frame))))
    (let* ((start (search (format nil "action ~a" name) text))
           (end (search (format nil "~%  action") text :start2 (1+ start))))
      (subseq text start (or end (length text))))))

(deftest frame-conditions-for-untouched-vars
  (let ((text (emitted "onlyX")))
    (ok (search "x' = (x + 1)" text))
    (ok (search "y' = y" text))
    (ok (search "z' = z" text))))

(deftest frame-conditions-per-branch
  (let ((text (emitted "branchy")))
    ;; both branches must assign x and y; z is framed once at the action level
    (ok (search "if ((x > 0)) all {" text))
    (ok (= 1 (count-matches "y' = y" text)) "then-branch frames y")
    (ok (= 1 (count-matches "x' = x," text)) "else-branch frames x")
    (ok (= 1 (count-matches "z' = z" text)))))

(deftest frame-conditions-in-match
  (let ((text (emitted "matchy")))
    (ok (search "| Pos => all {" text))
    (ok (search "| _ => all {" text))
    (ok (search "y' = y," text))
    (ok (search "z' = z," text))
    (ok (search "x' = x," text))))

(deftest sibling-assignments-are-not-reframed
  (let ((text (emitted "sequenced")))
    (ok (= 1 (count-matches "z' = " text)) "z is assigned by the sibling setf only")
    (ok (= 1 (count-matches "x' = x" text)) "only the else-branch frames x")
    (ok (= 1 (count-matches "y' = y" text)) "only the inner else frames y")))

(deftest frames-added-by-a-branch-are-not-repeated-inside-it
  (let ((text (emitted "nestedPartial")))
    ;; then: x set, y framed in the inner else, z framed once by the branch
    ;; else: y framed once by the branch, each match arm frames the other of x / z
    (ok (= 2 (count-matches "y' = y" text)))
    (ok (= 2 (count-matches "z' = z" text)))
    (ok (= 1 (count-matches "x' = x" text)))))

(deftest requires-and-guards-are-conjuncts
  (let ((text (emitted "guarded")))
    (ok (search "(y > 0)," text))
    (ok (search "(x < 10)," text))
    (ok (search "y' = (y - 1)" text))))

(defun count-matches (needle haystack)
  (loop with start = 0 for pos = (search needle haystack :start2 start)
        while pos count t do (setf start (1+ pos))))

(deftest instance-module-hosts-runs
  (let ((text (emit-to-string (find-spec 'spec-protocol.examples:bank))))
    (ok (search (format nil "module BankTest {~%  import Bank(accounts = Set(\"a\", \"b\")).*~%  run happyTest") text))
    (ok (not (search "run happyTest" text :end2 (search "module BankTest" text))) "runs are not in the main module")))

(deftest annotated-params-need-return-type
  (let ((text (emit-to-string (find-spec 'spec-protocol.examples:bank))))
    (ok (search "pure def canWithdraw(b: int, n: int): bool =" text))
    (ok (search "action deposit(who: str, n: int): bool =" text))))

;;; spec-backend-quint#3: every docstring line is a /// comment.

(defspec doc-lines (:module "DocLines")
  (var x int)
  (val twice "Twice x.
val injected = 1
Third line." (* x 2))
  (action init (setf x 0)))

(deftest multi-line-doc-golden
  (ok (string= (fixture-text "doc-lines.qnt") (emit-to-string (find-spec 'doc-lines)))
      "emitted Quint matches tests/fixtures/doc-lines.qnt"))

;;; Names reach the module text unquoted: anything but a Quint identifier
;;; signals SPEC-EMIT-ERROR (no module text can be injected).

(defspec bad-module-name (:module "Np { } module Evil")
  (var x int)
  (action init (setf x 0)))

(defspec bad-var-name (:module "BadVar")
  (var |x = 1 var y| int)
  (action init (setf |x = 1 var y| 0)))

                          (defspec bad-as-name (:module "BadAs")
                            (var x int :as "x: int } module Evil { var y")
                            (action init (setf x 0)))

                          (deftest names-must-be-identifiers
                            (ok (signals (emit-to-string (find-spec 'bad-module-name)) 'spec-emit-error))
                            (ok (signals (emit-to-string (find-spec 'bad-var-name)) 'spec-emit-error))
                            (ok (signals (emit-to-string (find-spec 'bad-as-name)) 'spec-emit-error)))
