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

;;; spec-protocol#9: PUT may add a key, so it is Quint's put; SET-KEY needs the key and
;;; is Quint's set.

(defspec growing-map (:module "GrowingMap")
  (var m (map int int))
  (action init (setf m (map-lit (0 0))))
  (action step (setf m (put m (size (keys m)) 1))))

(defspec missing-key (:module "MissingKey")
  (var m (map int int))
  (action init (setf m (map-lit (0 0))))
  (action step (setf m (set-key m (size (keys m)) 1))))

(deftest map-writes-golden
  (ok (string= (fixture-text "growing-map.qnt") (emit-to-string (find-spec 'growing-map))))
  (ok (string= (fixture-text "missing-key.qnt") (emit-to-string (find-spec 'missing-key)))))

;;; spec-backend-quint#5: the order of frame lines is the emitter's own, not that of
;;; the implementation's UNION / SET-DIFFERENCE. Every branch below frames two or
;;; more vars.

(defspec frame-order (:module "FrameOrder")
  (var a int)
  (var b int)
  (var c int)
  (var d int)
  (var e int)
  (action init (setf a 0 b 0 c 0 d 0 e 0))
  (action two-way (if (> a 0) (setf a 0 c 1) (setf e 2 b 1)))
  (action three-way
          (match (if (> a 0) :pos (if (< a 0) :neg :zero))
                 (:pos (setf d 1 a 0))
                 (:neg (setf b 1 e 1 c 1))
                 (_ (setf c 2))))
  (action nested
          (setf d 1)
          (if (> a 0)
              (all (setf e 0) (if (> b 0) (setf b 0 a 1) (setf c 1)))
              (let ((k 1)) (match (if (> k 0) :pos :zero) (:pos (setf c k b k)) (_ (setf a k))))))
  (:spec-only
   (action choice
           (any (setf a 1 b 1) (setf c 1 d 1 e 1) (if (> e 0) (setf e 0) (setf a 2 d 2))))))

(deftest frame-order-golden
  (ok (string= (fixture-text "frame-order.qnt") (emit-to-string (find-spec 'frame-order)))
      "emitted Quint matches tests/fixtures/frame-order.qnt on every implementation"))

(deftest-parametrize var-union-order
    ((a b expected)
     ('() '() '())
     ('() '(x y) '(x y))
     ('(x y) '() '(x y))
     ('(x) '(y) '(y x))
     ('(x y) '(y z) '(z x y))
     ('(a b c d) '(c e f) '(d b a c e f))
     ('(c e) '(a b c d) '(d b a c e)))
  (ok (equal expected (spec-backend-quint::%var-union a b))))

(deftest-parametrize var-difference-order
    ((a b expected)
     ('() '(x) '())
     ('(x y z) '() '(x y z))
     ('(a b c d e) '(b d) '(e c a))
     ('(a b) '(a b) '()))
  (ok (equal expected (spec-backend-quint::%var-difference a b))))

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
