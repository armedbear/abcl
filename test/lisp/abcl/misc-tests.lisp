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

;;; ADJUST-ARRAY of specialised vectors and arrays, with both buffer
;;; allocation policies.
(defun call-with-buffer-policy (policy function)
  (let ((old (java:jfield "org.armedbear.lisp.Java$Buffers" "active")))
    (unwind-protect
         (progn
           (setf (java:jfield "org.armedbear.lisp.Java$Buffers" "active")
                 (java:jfield "org.armedbear.lisp.Java$Buffers$AllocationPolicy"
                              policy))
           (funcall function))
      (setf (java:jfield "org.armedbear.lisp.Java$Buffers" "active") old))))

(deftest adjust-array.specialised-vector.1
  (loop :for policy :in '("NIO" "PRIMITIVE_ARRAY")
        :collect
        (call-with-buffer-policy
         policy
         (lambda ()
           (loop :for (type value) :in '(((unsigned-byte 16) 65535)
                                         ((unsigned-byte 32) 4000000000))
                 :collect
                 (flet ((v () (make-array 2 :element-type type
                                            :initial-contents (list 1 value))))
                   (list (coerce (adjust-array (v) 4 :initial-element 7) 'list)
                         (coerce (adjust-array (v) 3) 'list)
                         (coerce (adjust-array (v) 1) 'list)
                         (equal (array-element-type (adjust-array (v) 4))
                                (array-element-type (v)))))))))
  ((((1 65535 7 7) (1 65535 0) (1) t)
    ((1 4000000000 7 7) (1 4000000000 0) (1) t))
   (((1 65535 7 7) (1 65535 0) (1) t)
    ((1 4000000000 7 7) (1 4000000000 0) (1) t))))

;;; Vectors in direct NIO buffers have no Java array behind them.
(deftest adjust-array.specialised-vector.2
  (call-with-buffer-policy
   "NIO"
   (lambda ()
     (list
      (loop :for (type value) :in '(((unsigned-byte 8) 255)
                                    ((unsigned-byte 16) 65535)
                                    ((unsigned-byte 32) 4000000000))
            :collect
            (list
             (coerce (adjust-array (make-array 2 :element-type type :nio-direct t
                                                 :initial-contents (list 1 value))
                                   4 :initial-element 7)
                     'list)
             (let ((v (make-array 2 :element-type type :nio-direct t :adjustable t
                                    :initial-contents (list 1 value))))
               (adjust-array v 3 :initial-element 7)
               (coerce v 'list))))
      (let ((v (make-array 2 :element-type '(unsigned-byte 32) :nio-direct t
                             :displaced-to (make-array 3 :element-type '(unsigned-byte 32)
                                                         :initial-contents '(1 2 3))
                             :displaced-index-offset 1)))
        (adjust-array v 2)
        (adjust-array v 3 :initial-element 7)
        (coerce v 'list)))))
  ((((1 255 7 7) (1 255 7))
    ((1 65535 7 7) (1 65535 7))
    ((1 4000000000 7 7) (1 4000000000 7)))
   (2 3 7)))

(deftest adjust-array.specialised-vector.3
  (let ((v (make-array 3 :element-type 'bit :adjustable t
                         :initial-contents '(1 0 1))))
    (adjust-array v 3 :initial-contents '(0 1 0))
    v)
  #*010)

(deftest adjust-array.specialised-array.1
  (call-with-buffer-policy
   "PRIMITIVE_ARRAY"
   (lambda ()
     (let ((a (make-array '(2 2) :element-type '(unsigned-byte 16)
                                 :initial-contents '((1 300) (65535 4)))))
       (list (aref a 0 1) (aref a 1 0)
             (aref (adjust-array a '(2 2) :initial-contents '((5 6) (7 1000))) 1 1)))))
  (300 65535 1000))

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
