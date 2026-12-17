;;; misc-tests.lisp
;;;
;;; Copyright (C) 2005 Peter Graves
;;; $Id$
;;;
;;; This program is free software; you can redistribute it and/or
;;; modify it under the terms of the GNU General Public License
;;; as published by the Free Software Foundation; either version 2
;;; of the License, or (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program; if not, write to the Free Software
;;; Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA  02111-1307, USA.

(in-package #:abcl.test.lisp)

(deftest misc.dotimes.1
  (progn
    (fmakunbound 'misc.dotimes.1)
    (defun misc.dotimes.1 ()
      (let ((sum 0)) (dotimes (i 10) (setq i 42) (incf sum i)) sum))
    (misc.dotimes.1))
  420)

(deftest dotimes.1.compiled
  (progn
    (fmakunbound 'dotimes.1.compiled)
    (defun dotimes.1.compiled ()
      (let ((sum 0)) (dotimes (i 10) (setq i 42) (incf sum i)) sum))
    (compile 'dotimes.1.compiled)
    (dotimes.1.compiled))
  420)

(deftest misc.dotimes.2
  (progn
    (fmakunbound 'misc.dotimes.2)
    (defun misc.dotimes.2 (count)
      (let ((sum 0)) (dotimes (i count) (setq i 42) (incf sum i)) sum))
    (misc.dotimes.2 10))
  420)

(deftest dotimes.2.compiled
  (progn
    (fmakunbound 'dotimes.2.compiled)
    (defun dotimes.2.compiled (count)
      (let ((sum 0)) (dotimes (i count) (setq i 42) (incf sum i)) sum))
    (compile 'dotimes.2.compiled)
    (dotimes.2.compiled 10))
  420)

(deftest funcall.1
  (funcall
   (compile nil (lambda (a b c d e f) (list a b c d e f)))
   1 2 3 4 5 6)
  (1 2 3 4 5 6))

(deftest funcall.2
  (funcall
   (compile nil (lambda (a b c d e f g) (list a b c d e f g )))
   1 2 3 4 5 6 7)
  (1 2 3 4 5 6 7))

(deftest funcall.3
  (funcall
   (compile nil (lambda (a b c d e f g h) (list a b c d e f g h)))
   1 2 3 4 5 6 7 8)
  (1 2 3 4 5 6 7 8))

(deftest funcall.4
  (funcall
   (compile nil (lambda (a b c d e f g h i) (list a b c d e f g h i)))
   1 2 3 4 5 6 7 8 9)
  (1 2 3 4 5 6 7 8 9))

(deftest funcall.5
  (funcall
   (compile nil (lambda (a b c d e f g h i j) (list a b c d e f g h i j)))
   1 2 3 4 5 6 7 8 9 10)
  (1 2 3 4 5 6 7 8 9 10))

(deftest copy-list.1
  (eq (copy-list nil) nil)
  t)

(deftest read-from-string.1
  (read-from-string "(1 2 #-abcl #k(3 4))")
  (1 2)
  20)

(deftest read-from-string.2
  (read-from-string "(1 2 #+nil #k(3 4))")
  (1 2)
  19)

;; executed of the compiled expression below
;; resulted in an error on pre-0.23 versions
(defstruct mystruct slot)
(deftest ticket.107
    (funcall (compile nil
                      '(lambda ()
                         (let ((struct (make-mystruct))
                               x)
                           (setf (values (mystruct-slot struct)
                                         x)
                                 (values 42 2))))))
  42 2)

(deftest string-output-stream.seekable
    (string= "Goodbye, World! Something."
             (let ((stream (make-string-output-stream)))
               (write-string "Hello, World!   Something." stream)
               (file-position stream :start)
               (write-string "Goodbye, World!" stream)
               (get-output-stream-string stream)))
  T)

(deftest destructuring-bind.1
  (signals-error (destructuring-bind (a b &rest c) '(1) (list a b)) 'program-error)
  T)

(deftest destructuring-bind.2
  (signals-error (destructuring-bind (a . b) '() (list a b)) 'program-error)
  T)

(deftest destructuring-bind.3
  (destructuring-bind (a . b) '(1) (list a b))
  (1 NIL))

;; this used to fail during byte code verification
(deftest nth.inlined.1
    (prog1 T (compile NIL (lambda (list) (nth (lambda ()) list))))
  T)

;; these used to fail during byte code verification
(deftest throw.representation.1
    (prog1 T (compile NIL (lambda () (eql (the fixnum (throw 'foo 42)) 2))))
  T)

(deftest throw.representation.2
    (prog1 T (compile NIL (lambda () (char-code (the character (throw 'foo 42))))))
  T)

(deftest throw.representation.3
    (prog1 T (compile NIL (lambda () (if (the boolean (throw 'foo 42)) 1 2))))
  T)

(deftest package-error-package.1
    (package-error-package (nth-value 1 (ignore-errors (intern "FOO" :bar))))
  :bar)

;;; Simple LOOP requires only compound forms. Hence NIL is not
;;; permitted. Some FORMAT directives (like newline) return NIL
;;; as the form when they have nothing to add to the body.
;;; Normally this is fine since BLOCK accepts NIL as a form. On
;;; the other hand, when the newline directive is inside of an
;;; iteration directive this will produce something like
;;; (LOOP (fu) nil (bar)) which is not acceptable. To verify
;;; that this is not happening we make sure we are not getting
;;; (BLOCK NIL NIL) since this is easier to test for.
(deftest format-no-nil-form.1
    (third (second (macroexpand-1 '(formatter "~
"))))
  (block nil))

;;; MAKE-ARRAY: displaced arrays of every rank, and checks on the
;;; dimensions, the total size and the displaced index offset.
(deftest make-array.displaced.rank-0.1
  (let* ((v (vector 1 2 3))
         (a (make-array nil :displaced-to v :displaced-index-offset 2)))
    (setf (aref a) 9)
    (values (array-rank a) (aref a) v
            (multiple-value-list (array-displacement a))))
  0 9 #(1 2 9) (#(1 2 9) 2))

(deftest make-array.displaced.rank-0.2
  (let* ((v (vector 1 2 3))
         (a (make-array nil :displaced-to v)))
    (funcall (compile nil (lambda (a) (setf (aref a) 9))) a)
    (values (funcall (compile nil (lambda (a) (aref a))) a) v))
  9 #(9 2 3))

(deftest make-array.displaced.rank-2.1
  (let* ((v (vector 0 1 2 3 4 5 6))
         (a (make-array '(2 3) :displaced-to v :displaced-index-offset 1)))
    (setf (aref a 1 0) 'x)
    (values (array-dimensions a) (aref a 1 2) v))
  (2 3) 6 #(0 1 2 3 x 5 6))

(deftest make-array.negative-dimension.1
  (loop for dimensions in '(-1 (-1) (-2 3) (2 -3) (-2 -3) (0 -1) (1 1 -1))
        collect (signals-error (make-array dimensions) 'error)
        collect (signals-error (make-array dimensions
                                           :displaced-to (make-array 6))
                               'error))
  (t t t t t t t t t t t t t t))

(deftest make-array.total-size.1
  (list (signals-error (make-array '(65536 65536)) 'error)
        (signals-error (make-array (list 2 most-positive-fixnum)) 'error)
        (signals-error (make-array '(65536 65536)
                                   :displaced-to (make-array 6))
                       'error)
        (array-total-size (make-array '(65536 65536 0))))
  (t t t 0))

(deftest make-array.displaced-index-offset.1
  (let ((v (vector 1 2 3)))
    (list (signals-error (make-array 4 :displaced-to v) 'error)
          (signals-error (make-array 2 :displaced-to v
                                       :displaced-index-offset 2)
                         'error)
          (signals-error (make-array 1 :displaced-to v
                                       :displaced-index-offset -1)
                         'error)
          (signals-error (make-array '(2 2) :displaced-to v) 'error)
          (signals-error (make-array nil :displaced-to v
                                         :displaced-index-offset 3)
                         'error)
          (signals-error (make-array nil :displaced-to (vector)) 'error)
          (signals-error (make-array 4 :element-type 'character
                                       :displaced-to "abc")
                         'error)
          (signals-error (make-array 4 :element-type 'bit
                                       :displaced-to #*101)
                         'error)
          (length (make-array 0 :displaced-to v
                                :displaced-index-offset 3))))
  (t t t t t t t t 0))

;;; ADJUST-ARRAY in place updates the total size, so MAKE-ARRAY can
;;; displace into the adjusted array.
(deftest adjust-array.in-place.1
  (let ((a (make-array '(2 2) :adjustable t :initial-element 1))
        (b (make-array '(3 3) :adjustable t :initial-element 1)))
    (adjust-array a '(3 3) :initial-element 0)
    (adjust-array b '(1 2))
    (values (array-total-size a) (row-major-aref a 8)
            (length (make-array 9 :displaced-to a))
            (array-total-size b) b))
  9 0 9 2 #2a((1 1)))

(deftest adjust-array.in-place.total-size.1
  (let ((policy (java:jfield "org.armedbear.lisp.Java$Buffers" "active")))
    (unwind-protect
         (loop for name in '("NIO" "PRIMITIVE_ARRAY")
               do (setf (java:jfield "org.armedbear.lisp.Java$Buffers" "active")
                        (java:jfield "org.armedbear.lisp.Java$Buffers$AllocationPolicy"
                                     name))
               nconc (loop for type in '((unsigned-byte 8) (unsigned-byte 32))
                           for a = (make-array '(2 2) :element-type type
                                                      :adjustable t)
                           for b = (make-array '(3 3) :element-type type
                                                      :adjustable t)
                           do (adjust-array a '(3 3))
                              (adjust-array b '(1 2))
                           collect (list (array-total-size a)
                                         (length (make-array 9 :displaced-to a))
                                         (array-total-size b))))
      (setf (java:jfield "org.armedbear.lisp.Java$Buffers" "active") policy)))
  ((9 9 2) (9 9 2) (9 9 2) (9 9 2)))

;;; ADJUST-ARRAY: the same checks as MAKE-ARRAY, plus the rank.
(deftest adjust-array.negative-dimension.1
  (loop for (old new) in '((2 -1) (2 (-1)) ((2 2) (-2 3)) ((2 2) (2 -3))
                           ((2 2) (-2 -3)) ((2 2) (0 -1)) ((1 1 1) (1 1 -1)))
        collect (signals-error (adjust-array (make-array old :adjustable t) new)
                               'error)
        collect (signals-error (adjust-array (make-array old) new) 'error)
        collect (signals-error (adjust-array (make-array old :adjustable t) new
                                             :displaced-to (make-array 6))
                               'error))
  (t t t t t t t t t t t t t t t t t t t t t))

(deftest adjust-array.total-size.1
  (list (signals-error (adjust-array (make-array '(2 2) :adjustable t)
                                     '(65536 65536))
                       'error)
        (signals-error (adjust-array (make-array '(2 2))
                                     (list 2 most-positive-fixnum))
                       'error)
        (signals-error (adjust-array (make-array '(2 2) :adjustable t)
                                     '(65536 65536)
                                     :displaced-to (make-array 6))
                       'error)
        (array-total-size (adjust-array (make-array '(1 1 1)) '(65536 65536 0))))
  (t t t 0))

(deftest adjust-array.rank.1
  (list (signals-error (adjust-array (make-array '(2 2) :adjustable t) '(4))
                       'error)
        (signals-error (adjust-array (make-array '(2 2) :adjustable t)
                                     '(2 2 2))
                       'error)
        (signals-error (adjust-array (make-array '(2 2)) '(2 2 2)) 'error)
        (signals-error (adjust-array (make-array 4 :adjustable t) '(2 2))
                       'error)
        (signals-error (adjust-array (make-array 1 :adjustable t) nil) 'error)
        (signals-error (adjust-array (make-array nil :adjustable t) '(2))
                       'error))
  (t t t t t t))

(deftest adjust-array.displaced-index-offset.1
  (let ((v (vector 1 2 3)))
    (list (signals-error (adjust-array (make-array 2 :adjustable t) 5
                                       :displaced-to v)
                         'error)
          (signals-error (adjust-array (make-array 2) 4 :displaced-to v)
                         'error)
          (signals-error (adjust-array (make-array 2 :adjustable t) 2
                                       :displaced-to v
                                       :displaced-index-offset 2)
                         'error)
          (signals-error (adjust-array (make-array 2 :adjustable t) 1
                                       :displaced-to v
                                       :displaced-index-offset -1)
                         'error)
          (signals-error (adjust-array (make-array '(2 2) :adjustable t)
                                       '(2 2) :displaced-to v)
                         'error)
          (signals-error (adjust-array (make-array '(2 2) :adjustable t)
                                       '(1 2) :displaced-to v
                                       :displaced-index-offset -1)
                         'error)
          (signals-error (adjust-array (make-array nil :adjustable t) nil
                                       :displaced-to v
                                       :displaced-index-offset 3)
                         'error)
          (signals-error (adjust-array (make-array 2 :element-type 'character
                                                     :adjustable t)
                                       4 :displaced-to (copy-seq "abc"))
                         'error)
          (signals-error (adjust-array (make-array 2 :element-type 'bit
                                                     :adjustable t)
                                       4 :displaced-to (copy-seq #*101))
                         'error)
          (length (adjust-array (make-array 2 :adjustable t) 0
                                :displaced-to v
                                :displaced-index-offset 3))))
  (t t t t t t t t t 0))

(deftest adjust-array.displaced.1
  (let* ((v (vector 0 1 2 3 4 5))
         (a (make-array 2 :adjustable t))
         (b (adjust-array a 2 :displaced-to v :displaced-index-offset 1))
         (c (adjust-array (make-array '(2 2) :adjustable t) '(2 2)
                          :displaced-to v :displaced-index-offset 2)))
    (setf (aref c 1 1) 'x)
    (values (eq a b) b c v))
  t #(1 2) #2a((2 3) (4 x)) #(0 1 2 3 4 x))

(deftest adjust-array.multi-dimensional.1
  (let* ((a (make-array '(2 2) :adjustable t
                               :initial-contents '((1 2) (3 4))))
         (b (adjust-array a '(3 3) :initial-element 0))
         (c (adjust-array (make-array '(2 3) :initial-contents
                                      '((1 2 3) (4 5 6)))
                          '(2 2))))
    (values (eq a b) b c))
  t #2a((1 2 0) (3 4 0) (0 0 0)) #2a((1 2) (4 5)))

(deftest adjust-array.rank-0.1
  (let* ((a (make-array nil :adjustable t :initial-element 1))
         (b (adjust-array a nil :initial-contents 5))
         (c (adjust-array (make-array nil :displaced-to (vector 7)) nil)))
    (values (eq a b) (aref b) (array-rank c)))
  t 5 0)

(deftest adjust-array.fill-pointer.1
  (list (signals-error (adjust-array (make-array 5 :adjustable t) 4
                                     :fill-pointer 3)
                       'error)
        (let ((a (adjust-array (make-array 5 :fill-pointer 2 :adjustable t) 4
                               :fill-pointer t)))
          (list (fill-pointer a) (array-dimension a 0))))
  (t (4 4)))

;;; ADJUST-ARRAY in place: the displacement and the contents follow the
;;; new arguments.
(deftest adjust-array.in-place.2
  (let* ((v (vector 0 1 2 3 4 5))
         (a (make-array '(2 2) :adjustable t :displaced-to v)))
    (adjust-array a '(3 3) :initial-element 0)
    (values (multiple-value-list (array-displacement a)) a v))
  (nil 0) #2a((0 1 0) (2 3 0) (0 0 0)) #(0 1 2 3 4 5))

(deftest adjust-array.in-place.3
  (let* ((v (vector 0 1 2 3))
         (a (make-array '(2 2) :adjustable t))
         (b (make-array '(2 2) :adjustable t :displaced-to v)))
    (adjust-array a '(3 3) :initial-contents '((1 2 3) (4 5 6) (7 8 9)))
    (adjust-array b '(2 2) :initial-contents '((5 6) (7 8)))
    (values (array-total-size a) a
            (multiple-value-list (array-displacement b)) b v))
  9 #2a((1 2 3) (4 5 6) (7 8 9)) (nil 0) #2a((5 6) (7 8)) #(0 1 2 3))

(deftest adjust-array.in-place.4
  (loop for type in '((unsigned-byte 8) (unsigned-byte 32))
        for a = (make-array '(2 2) :element-type type :adjustable t
                                   :initial-element 1)
        do (adjust-array a '(3 3) :initial-element 0)
        collect a)
  (#2a((1 1 0) (1 1 0) (0 0 0)) #2a((1 1 0) (1 1 0) (0 0 0))))
