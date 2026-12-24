;;;; COMBINATORICS package for Maxima
;;;;
;;;; Maxima functions to work with permutations.
;;;;  $cyclep          : predicate function for cycles.
;;;;  $permp           : predicate function for permutations.
;;;;  $permult         : permutations product.
;;;;  $perm_inverse    : inverse of a permutation.
;;;;  $permute         : permutes a list according to a permutation.
;;;;  $apply_cycles    : permutes a list according to a list of cycles.
;;;;  $perm_undecomp   : converts a list of cycles into a permutation.
;;;;  $perm_cycles     : decomposes a permutation into cycles.
;;;;  $perm_lex_rank   : permutation's position in lexicographic order.
;;;;  $perm_lex_unrank : permutation's position in lexicographic order.
;;;;  $perm_length     : minimum number of adjacent transpositions.
;;;;  $perm_decomp     : minimum set of adjacent transpositions to get p.
;;;;  $perm_parity     : parity of a permutation (0 or 1).
;;;;  $perms_lex       : lexicographic list of all n-degree permutations
;;;;                     or permutations within some ranks.
;;;;  $perm_lex_next   : finds next permutation in lexicographic order.
;;;;  $perm_rank       : permutation's position in Trotter-Johnson order.
;;;;  $perm_unrank     : permutation's position in Trotter-Johnson order.
;;;;  $perms           : n-degree permutations in mimimum-change order
;;;;                     (Trotter-Johnson) or permutations within some ranks.
;;;;  $perm_next       : finds next permutation in Trotter-Johnson order.
;;;;  $random_perm     : generates a random permutation of degree n.
;;;;
;;;; NOTATION
;;;;  pm    : a permutation as a maxima list
;;;;  pa    : a permutation as a lisp array
;;;;  lpm   : a lisp list of pm's (in reverse order)
;;;;  lmpm  : a maxima list of pm's
;;;;  cm    : a cycle as a maxima list
;;;;  ca    : a cycle as a lisp array
;;;;  lcm   : a lisp list of cycles as maxima lists
;;;;  lmcm  : a maxima list of cycles as maxima lists
;;;;
;;;; USEFUL COMMANDS
;;;;  Turn a pa into a pm:
;;;;       (concatenate 'list `((mlist simp)) pa)
;;;;
;;;;  Turn an lpm into a maxima list
;;;;       `((mlist simp) ,@(nreverse lpm))
;;;;
;;;; MACROS
;;;;  Apply transposition [i,j] to a pa (i and j from 1 to n)
;;;;       (array-transposition pa i j)
;;;;
;;;;  Apply transposition [i,i+1] to a pa (i from 1 to n-1)
;;;;       (array-adjacent-transposition pa i)
;;;;
;;;;  Turn a pa into a pm and push it to the top of an lpm
;;;;       (push-array-mlist pa lpm)
;;;;
;;;; Copyright (C) 2017 Jaime Villate
;;;;
;;;; This program is free software; you can redistribute it and/or
;;;; modify it under the terms of the GNU General Public License
;;;; as published by the Free Software Foundation; either version 2
;;;; of the License, or (at your option) any later version.
;;;;
;;;; This program is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;;; GNU General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU General Public License
;;;; along with this program; if not, write to the Free Software
;;;; Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston,
;;;; MA  02110-1301, USA

(in-package :maxima)
(macsyma-module combinatorics)

(defmacro push-array-mlist (pa lpm)
  `(push (concatenate (quote list) (quote ((mlist simp))) ,pa) ,lpm))

(defmacro array-adjacent-transposition (pa i)
  `(rotatef (aref ,pa (1- ,i)) (aref ,pa ,i)))

(defmacro array-transposition (pa i j)
  `(rotatef (aref ,pa (1- ,i)) (aref ,pa (1- ,j))))

;;; $cyclep returns true if its argument is a maxima list of length n or
;;; lower, whose elements are integers between 1 and n, without repetitions.

(defmfun $cyclep (cm n)
  ;; a cycle must be a maxima list
  (or (and (integerp n) (>= n 0)) (return-from $cyclep nil))
  (or ($listp cm) (return-from $cyclep nil))
  (dolist (i (rest cm))
    ;; cycle elements must be positive integers, less or equal to n
    (or (and (integerp i) (plusp i) (<= i n)) (return-from $cyclep nil))
    ;; and cannot be repeated
    (or (< (count i (rest cm)) 2) (return-from $cyclep nil)))
    t)

(defmfun $array_cyclep (cm n)
  ;; an array cycle must be an array
  (or (and (integerp n) (>= n 0)) (return-from $array_cyclep nil))
  (or (arrayp cm) (return-from $array_cyclep nil))
  (dotimes (i (length cm))
    (let ((j (aref cm i)))
      ;; cycle elements must be nonnegative integers, less than n
      (or (and (integerp j) (not (minusp j)) (< j n)) (return-from $array_cyclep nil))))
  ;; and cannot be repeated
  (let ((cm-sorted (sort (copy-seq cm) '<)))
    (dotimes (i (1- (length cm-sorted)))
      (if (eql (aref cm-sorted (1+ i)) (aref cm-sorted i))
        (return-from $array_cyclep nil))))
  t)

;;; $permp returns true if its argument is a maxima list of length n,
;;; whose elements are the integers 1, 2, ...n, without repetitions.

(defmfun $permp (pm)
  (or ($listp pm) (return-from $permp nil))
  (let ((n ($length pm)))
    ;; a permutation of degree n is also a valid cycle of degree n
    ($cyclep pm n)))

;;; $array_permp returns true if its argument is a Lisp vector (1-d array) of length n,
;;; whose elements are the integers 0, 1, 2, ..., n - 1, without repetitions.

(defmfun $array_permp (pm)
  (or (vectorp pm) (return-from $array_permp nil))
  (let ((n (length pm)))
    ;; a permutation of degree n is also a valid cycle of degree n
    ($array_cyclep pm n)))

(defun check-perm (pm caller)
  (let ((s "~M: argument should be a permutation; found: ~M"))
    (or ($permp pm) (merror (intl:gettext s) caller pm))))

(defun check-perm-array (pm caller)
  (let ((s "~M: argument should be a permutation; found: ~M"))
    (or ($array_permp pm) (merror (intl:gettext s) caller pm))))

(defun check-cycle (cm n caller)
  (let ((s "~M: argument should be a cycle of degree ~M; found: ~M"))
    (or ($cyclep cm n) (merror (intl:gettext s) caller n cm))))

(defun check-cycle-array (cm n caller)
  (let ((s "~M: argument should be an array cycle of degree ~M; found: ~M"))
    (or ($array_cyclep cm n) (merror (intl:gettext s) caller n cm))))

(defun check-list-or-set (lsm caller)
  (let ((s "~M: argument should be a list or set; found: ~M"))
    (or ($listp lsm) ($setp lsm) (merror (intl:gettext s) caller lsm))))

(defun check-list (lm caller)
  (let ((s "~M: argument should be a list; found: ~M"))
  (or ($listp lm) (merror (intl:gettext s) caller lm))))

(defun check-array (lm caller)
  (let ((s "~M: argument should be an array; found: ~M"))
  (or (arrayp lm) (merror (intl:gettext s) caller lm))))

(defun check-list-length (lm n caller)
  (let ((s "~M: argument should be a list of length ~M; found: ~M"))
  (or (eql ($length lm) n) (merror (intl:gettext s) caller n lm))))

(defun check-pos-integer (n caller)
  (let ((s "~M: argument must be a positive integer; found: ~M"))
  (or (and (integerp n) (> n 0)) (merror (intl:gettext s) caller n))))

(defun check-integer-n1-n2 (r n1 n2 caller)
  (let ((s "~M: argument must be an integer between ~M and ~M; found: ~M"))
    (or (and (integerp r) (>= r n1) (<= r n2))
        (merror (intl:gettext s) caller n1 n2 r))))

(defun array-1- (pa)
  (dotimes (i (length pa)) (setf (aref pa i) (1- (aref pa i))))
  pa)

(defun array-1+ (pa)
  (dotimes (i (length pa)) (setf (aref pa i) (1+ (aref pa i))))
  pa)

;; probably want to call this anywhere an array permutation is needed
(defun array-perm-from-list (pm)
  (let ((pm-array (coerce (rest pm) 'vector)))
    (dotimes (i (length pm-array))
      (setf (aref pm-array i) (1- (aref pm-array i))))
    pm-array))

;; probably want to call this anywhere a list permutation is needed
(defun list-perm-from-array (pm)
  (cons '(mlist) (mapcar '1+ (coerce pm 'list))))

;;; $permute permutes the elements of list (or set) lsm according
;;; to the permutation pm
(defmfun $permute_list (pm lsm)
  (check-perm pm "permute") 
;  (check-list-or-set lsm "permute")
  (check-list-length lsm ($length pm) "permute")
  (let ((result nil))
    (dolist (j (reverse (rest pm)))
      (setq result (cons (nth j lsm) result)))
    (cons (car lsm) result)))

(defmfun $permute_array (pm lsm)
  (let ((result (make-array (length lsm))))
    (dotimes (j (length pm))
      (setf (aref result j) (aref lsm (aref pm j))))
    result))

(defmfun $permute_via_permute_array (pm lsm)
  (let*
    ((n (1- (length pm)))
     (pm-array (make-array n))
     (lsm-array (make-array n)))
    (do
      ((i 0 (1+ i))
       (pm (rest pm) (rest pm))
       (lsm (rest lsm) (rest lsm)))
      ((= i n)
       (let ((result) (result-array ($permute_array pm-array lsm-array)))
         (dotimes (i n) (push (aref result-array i) result))
         (cons '(mlist) (reverse result))))
      (setf (aref pm-array i) (1- (car pm))) ;; 0-based indexing for Lisp array vs 1-based indexing for Maxima list
      (setf (aref lsm-array i) (car lsm)))))

#+nil (defmfun $permute (pm lsm) ($permute_list pm lsm))

#-nil (defmfun $permute (pm lsm) ($permute_via_permute_array pm lsm))

;;; $permult multiplies permutation pm by the permutations in list lmpm
(defmfun $permult_list (pm &rest lmpm)
  (check-perm pm "permult") 
  (let ((n ($length pm)) (rm (copy-list pm)))
    ;; multiplies the current product, rm, by each of the permutations in lmpm
    (dolist (qm lmpm)
      (check-list-length qm n "permult")
      (check-perm qm "permult") 
      ;; the new product, rm, is the current product, rm, times
      ;; permutation qm: rm = [qm[rm[1]], qm[rm[2]], ..., qm[rm[n]]]
      (loop for j from 1 to n do
           (setf (nth j rm) (nth (nth j rm) qm))))
    rm))

(defmfun $permult_array (pm &rest lmpm)
  (if lmpm
    (let ((product-perm pm))
      (dolist (pm1 lmpm)
        (setq product-perm ($permute_array product-perm pm1)))
      product-perm)
    (copy-seq pm)))

#+nil (defmfun $permult (pm &rest lmpm) (apply '$permult_list pm lmpm))

(defmfun $permult_via_permult_array (pm &rest lmpm)
  (let*
    ((n (1- (length pm)))
     (pm-array (make-array n))
     (lmpm-arrays (loop for x in lmpm collect (make-array n))))
    (do
      ((i 0 (1+ i))
       (pm (rest pm) (rest pm))
       (lmpm-list-tuples (apply 'mapcar 'list (mapcar 'rest lmpm)) (rest lmpm-list-tuples)))
      ((= i n)
       (let ((result) (result-array (apply '$permult_array pm-array lmpm-arrays)))
         (dotimes (i n) (push (1+ (aref result-array i)) result))
         (cons '(mlist) (reverse result))))
      ;; 0-based indexing for Lisp array vs 1-based indexing for Maxima list
      (setf (aref pm-array i) (1- (car pm)))
      (let ((lmpm-1 (car lmpm-list-tuples)))
        (mapcar (lambda (a x) (setf (aref a i) (1- x))) lmpm-arrays lmpm-1)))))

#-nil (defmfun $permult (pm &rest lmpm) (apply '$permult_via_permult_array pm lmpm))
  
;;; $perm_inverse computes the inverse of permutation p
(defmfun $perm_inverse_list (pm)
      (check-perm pm "perm_inverse") 
  (let ((inverse (copy-list pm)))
    ;; if the element pm[j] of the permutation is equal to i, then
    ;; the element inverse[i] of the inverse should be equal to j.
    (dotimes (j ($length pm))
      (setf (nth (nth (1+ j) pm) inverse) (1+ j)))
    inverse))

(defmfun $perm_inverse_array (pm)
  (let ((inverse (copy-seq pm)))
    (dotimes (j (length pm))
      (setf (aref inverse (aref pm j)) j))
    inverse))

(defmfun $perm_inverse_via_perm_inverse_array (pm)
  (let*
    ((n (1- (length pm)))
     (pm-array (make-array n)))
    (do
      ((i 0 (1+ i))
       (pm (rest pm) (rest pm)))
      ((= i n)
       (let ((result) (result-array ($perm_inverse_array pm-array)))
         (dotimes (i n) (push (1+ (aref result-array i)) result))
         (cons '(mlist) (reverse result))))
      (setf (aref pm-array i) (1- (car pm)))))) ;; 0-based indexing for Lisp array vs 1-based indexing for Maxima list

#+nil (defmfun $perm_inverse (pm) ($perm_inverse_list pm))

#-nil (defmfun $perm_inverse (pm) ($perm_inverse_via_perm_inverse_array pm))

;;; $apply_cycles permutes the elements of list (or set) lsm according to the
;;; list of cycles lmcm, applying the cycles on the end of the list first

(defmfun $apply_cycles_list (lmcm lsm)
  (check-list lmcm "apply_cycles")
  (check-list-or-set lsm "apply_cycles")
  (let ((n ($length lsm)) (r (copy-list lsm)) m tmp)
    ;; iterate the cycles, the last in the list first
    (dolist (cm (reverse (rest lmcm)))
      (check-cycle cm n "apply_cycles")
      (setq m ($length cm))
      (setq tmp (nth (nth 1 cm) r))
      (loop for i from 1 to (1- m) do
           (setf (nth (nth i cm) r) (nth (nth (1+ i) cm) r)))
      (setf (nth (nth m cm) r) tmp))
    r))

(defmfun $apply_cycles_array (lmcm lsm)
  (check-array lmcm "apply_cycles")
  (check-array lsm "apply_cycles")
  (let ((n (length lsm)) (r (copy-seq lsm)) m tmp)
    ;; iterate the cycles, the last in the list first
    (dotimes (j (length lmcm))
      (let ((cm (aref lmcm (- (1- (length lmcm)) j))))
        (check-cycle-array cm n "apply_cycles")
        #+nil (format t "HEY apply_cycles_array, j = ~d, CM = ~s, R = ~s~%" j cm r)
        (setq m (length cm))
        (setq tmp (aref r (aref cm 0)))
        #+nil (format t "HEY apply_cycles_array, TMP = ~s~%" tmp)
        (loop for i from 1 to (1- m) do
              #+nil (format t "HEY apply_cycles_array, I = ~d, (AREF CM (1- I)) = ~s, (AREF CM I) = ~s~%" i (aref cm (1- i)) (aref cm i))
              (setf (aref r (aref cm (1- i))) (aref r (aref cm i))))
        (setf (aref r (aref cm (1- m))) tmp)))
    r))

(defmfun $apply_cycles_via_apply_cycles_array (lmcm lsm)
  (let*
    ((lmcm-list (rest lmcm))
     (lmcm-array (make-array (length lmcm-list)))
     (lsm-array (coerce (rest lsm) 'vector)))
    (dotimes (i (length lmcm-array))
      (setf (aref lmcm-array i) (coerce (mapcar '1- (rest (car lmcm-list))) 'vector))
      (setq lmcm-list (rest lmcm-list)))
    (let
      ((result ($apply_cycles_array lmcm-array lsm-array)))
      (cons '(mlist) (coerce result 'list)))))

#+nil (defmfun $apply_cycles (lmcm lsm) ($apply_cycles_list lmcm lsm))

#-nil (defmfun $apply_cycles (lmcm lsm) ($apply_cycles_via_apply_cycles_array lmcm lsm))

;;; $perm_undecomp converts a list of cycles into a permutation,
;;; equal to their product, by applying $apply_cycles to [1, 2,..., n]

(defmfun $perm_undecomp_list (lmcm n)
  (check-list lmcm "perm_undecomp")
  (check-pos-integer n "perm_undecomp")
  ($apply_cycles
   lmcm `((mlist simp) ,@(loop for i from 1 to n collecting i))))

(defmfun $perm_undecomp_array (lmcm n)
  (check-array lmcm "perm_undecomp")
  (check-pos-integer n "perm_undecomp")
  (let ((perm-identity (make-array n)))
    (dotimes (i n) (setf (aref perm-identity i) i))
    ($apply_cycles_array lmcm perm-identity)))

(defmfun $perm_undecomp_via_perm_undecomp_array (lmcm n)
  (let*
    ((lmcm-list (rest lmcm))
     (lmcm-array (make-array (length lmcm-list))))
    (dotimes (i (length lmcm-array))
      (setf (aref lmcm-array i) (coerce (mapcar '1- (rest (car lmcm-list))) 'vector))
      (setq lmcm-list (rest lmcm-list)))
    (let
      ((result ($perm_undecomp_array lmcm-array n)))
      (cons '(mlist) (mapcar '1+ (coerce result 'list))))))

#+nil (defmfun $perm_undecomp (lmcn n) ($perm_undecomp_list lmcm n))

#-nil (defmfun $perm_undecomp (lmcm n) ($perm_undecomp_via_perm_undecomp_array lmcm n))

;;; $perm_cycles decomposes permutation p into a product of canonical
;;; cycles: with lower indices first.
(defmfun $perm_cycles_list (pm)
  (check-perm pm "perm_cycles")
  (let* (i j k cm (n ($length pm)) (result '((mlist simp)))
         (v (make-array n :element-type 'bit :initial-element 1)))
    ;; the i'th bit in bit array v equal to 1 means index i+1 has not been
    ;; added to any cycles. The next cycle will then start where the first
    ;; value of 1 is found in v
    (while (position 1 v)
      (setf i (position 1 v) (bit v i) 0)
      ;; i= v index where a 1 was found. j=i+1 first index in the current
      ;; cycle. k=next index in the current cycle
      (setq j (1+ i) k j cm `((mlist simp) ,j))
      ;; if p[k] is different from k, there's a non-trivial cycle
      (while (/= (nth k pm) j)
        (setf k (nth k pm) cm (append cm (list k)) (bit v (1- k)) 0))
      ;; a trivial cycle with just one index (length 2) will not be saved
      (and (> (length cm) 2) (setq result (append result (list cm)))))
    result))

(defmfun $perm_cycles_array (pm)
  (check-perm-array pm "perm_cycles")
  (let* (i j k cm (n (length pm)) result
         (v (make-array n :element-type 'bit :initial-element 1)))
    ;; the i'th bit in bit array v equal to 1 means index i+1 has not been
    ;; added to any cycles. The next cycle will then start where the first
    ;; value of 1 is found in v
    (while (position 1 v)
      (setf i (position 1 v) (bit v i) 0)
      ;; i= v index where a 1 was found. j=i+1 first index in the current
      ;; cycle. k=next index in the current cycle
      (setq j i k j cm (list j))
      ;; if p[k] is different from k, there's a non-trivial cycle
      (while (/= (aref pm k) j)
        (setf k (aref pm k) cm (append cm (list k)) (bit v k) 0))
      ;; a trivial cycle with just one index (length 2) will not be saved
      (and (> (length cm) 1) (setq result (append result (list cm)))))
    (let ((result-array (make-array (length result))))
      (dotimes (i (length result))
        (setf (aref result-array i) (coerce (car result) 'vector))
        (setq result (rest result)))
      result-array)))

(defmfun $perm_cycles_via_perm_cycles_array (pm)
  (let ((pm-array (coerce (rest pm) 'vector)))
    (dotimes (i (length pm-array))
      (setf (aref pm-array i) (1- (aref pm-array i))))
    (let ((result ($perm_cycles_array pm-array)))
      (cons '(mlist) (mapcar (lambda (l) (cons '(mlist) (mapcar '1+ (coerce l 'list)))) (coerce result 'list))))))

#+nil (defmfun $perm_cycles (pm) ($perm_cycles_list pm))

#-nil (defmfun $perm_cycles (pm) ($perm_cycles_via_perm_cycles_array pm))

;;; $perm_lex_rank finds the position of the given permutation in
;;; the lexicographic ordering of permutations (from 1 to n!).
;;; Algorithm 2.15: from Kreher & Stinson (1999). Combinatorial Algorithms.

(defmfun $perm_lex_rank_list (pm)
  (check-perm pm "perm_lex_rank") 
  (let ((r 1) (n ($length pm)) (qm (copy-list pm)))
    (loop for j from 1 to n do
         (incf r (* (1- (nth j qm)) (factorial (- n j))))
         (loop for i from (1+ j) to n do
              (when (> (nth i qm) (nth j qm))
                (setf (nth i qm) (1- (nth i qm))))))
    r))

(defmfun $perm_lex_rank_array (pm)
  (check-perm-array pm "perm_lex_rank") 
  (let ((r 0) (n (length pm)) (qm (copy-seq pm)))
    (loop for j from 0 to (1- n) do
         (incf r (* (aref qm j) (factorial (- n (1+ j)))))
         (loop for i from (1+ j) to (1- n) do
              (when (> (aref qm i) (aref qm j))
                (setf (aref qm i) (1- (aref qm i))))))
    r))

#+nil (defmfun $perm_lex_rank (pm) ($perm_lex_rank_list pm))

(defmfun $perm_lex_rank_via_perm_lex_rank_array (pm)
  (let ((pm-array (array-perm-from-list pm)))
    (1+ ($perm_lex_rank_array pm-array))))

#-nil (defmfun $perm_lex_rank (pm) ($perm_lex_rank_via_perm_lex_rank_array pm))

;;; $perm_length finds the minimum number of adjacent transpositions
;;; necessary to write permutation p as a product of adjacent transpositions.

(defmfun $perm_length_list (pm)
  (check-perm pm "perm_length") 
  (let ((d 0) (n ($length pm)) (qm (copy-list pm)))
    (loop for j from 1 to n do
         (incf d (* (1- (nth j qm))))
      (loop for i from (1+ j) to n do
        (when (> (nth i qm) (nth j qm))
          (setf (nth i qm) (1- (nth i qm))))))
    d))

(defmfun $perm_length_array (pm)
  (check-perm-array pm "perm_length") 
  (let ((d 0) (n (length pm)) (qm (copy-seq pm)))
    (loop for j from 0 to (1- n) do
         (incf d (* (aref qm j)))
      (loop for i from (1+ j) to (1- n) do
        (when (> (aref qm i) (aref qm j))
          (setf (aref qm i) (1- (aref qm i))))))
    d))

(defmfun $perm_length_via_perm_length_array (pm)
  (let ((pm-array (array-perm-from-list pm)))
    ($perm_length_array pm-array)))

#+nil (defmfun $perm_length (pm) ($perm_length_list pm))

#-nil (defmfun $perm_length (pm) ($perm_length_via_perm_length_array pm))

;;; $perm_decomp finds the minimum set of adjacent transpositions
;;; whose product equals permutation pm.

(defmfun $perm_decomp_list (pm)
  (check-perm pm "perm_decomp") 
  (let (lcm (n ($length pm)) (qm (copy-list pm)))
    (loop for j from 1 to (1- n) do
         (when (>= (1- (nth j qm)) 1)
           (loop for i from (+ (- (nth j qm) 2) j) downto j do
                (setq lcm (cons `((mlist simp) ,i ,(1+ i)) lcm))))
         (loop for k from (1+ j) to n do
              (when (> (nth k qm) (nth j qm))
                (setf (nth k qm) (1- (nth k qm))))))
    (cons '(mlist simp) lcm)))

(defmfun $perm_decomp_array (pm)
  (check-perm-array pm "perm_decomp") 
  (let (lcm (n (length pm)) (qm (copy-seq pm)))
    (loop for j from 0 to (- n 2) do
         (when (>= (aref qm j) 0)
           (loop for i from (+ (1- (aref qm j)) j) downto j do
                (push (list i (1+ i)) lcm)))
         (loop for k from (1+ j) to (1- n) do
              (when (> (aref qm k) (aref qm j))
                (setf (aref qm k) (1- (aref qm k))))))
    (let ((result-array (make-array (length lcm))) (i 0))
      (dolist (pq (reverse lcm))
        (setf (aref result-array i) (coerce pq 'vector))
        (incf i))
      result-array)))

#+nil (defmfun $perm_decomp (pm) ($perm_decomp_list pm))

(defmfun $perm_decomp_via_perm_decomp_array (pm)
  (let*
    ((pm-array (array-perm-from-list pm))
     (result ($perm_decomp_array pm-array))
     (result-list))
    (dotimes (i (length result))
      (push (coerce (aref result i) 'list) result-list))
    (cons '(mlist) (mapcar (lambda (pq) (cons '(mlist) (mapcar '1+ pq))) (reverse result-list)))))

#-nil (defmfun $perm_decomp (pm) ($perm_decomp_via_perm_decomp_array pm))

;;; $perm_parity finds the parity of permutation p (0 or 1).

(defmfun $perm_parity_list (pm)
  (check-perm pm "perm_parity") 
  (perm-parity-list ($length pm) (rest pm)))

;;; perm-parity finds the parity of n first elements of p (lisp list)
;;; Algorithm 2.19 from Kreher & Stinson (1999). Combinatorial Algorithms.

(defun perm-parity-list (n p)
  (let (i (c 0) (a (make-array n :element-type 'bit :initial-element 0)))
    (dotimes (j n)
      (when (= (bit a j) 0)
        (incf c)
        (setf (bit a j) 1 i j)
        (while (/= (1- (nth i p)) j)
          (setf i (1- (nth i p)) (bit a i) 1))))
    (mod (- n c) 2)))

(defmfun $perm_parity_array (pm)
  (check-perm-array pm "perm_parity")
  (perm-parity-array (length pm) pm))

(defun perm-parity-array (n p)
  (let (i (c 0) (a (make-array n :element-type 'bit :initial-element 0)))
    (dotimes (j n)
      (when (= (bit a j) 0)
        (incf c)
        (setf (bit a j) 1 i j)
        (while (/= (aref p i) j)
          (setf i (aref p i) (bit a i) 1))))
    (mod (- n c) 2)))

#+nil (defmfun $perm_parity (pm) ($perm_parity_list pm))
          
(defmfun $perm_parity_via_perm_parity_array (pm)
  (let ((pm-array (coerce (rest pm) 'vector)))
    (dotimes (i (length pm-array))
      (setf (aref pm-array i) (1- (aref pm-array i))))
    ($perm_parity_array pm-array)))

#-nil (defmfun $perm_parity (pm) ($perm_parity_via_perm_parity_array pm))

;;; $perms_lex returns a list of permutations of degree n in lexicographic order

(defmfun $perms_lex_list (n &optional r0 rf)
  (check-pos-integer n "perms_lex")
  (when r0 (check-integer-n1-n2 r0 1 (factorial n) "perms_lex"))
  (when rf (check-integer-n1-n2 rf r0 (factorial n) "perms_lex"))
  (let ((pa (make-array n :element-type 'fixnum)) lpm)
    (if r0
        (progn
          (perm-lex-unrank n r0 pa)
          (push-array-mlist pa lpm)
          (when rf
            (dotimes (j (- rf r0))
              (perm-lex-next n pa)
              (push-array-mlist pa lpm))))
        (progn
          (dotimes (i n) (setf (aref pa i) (1+ i)))
          (push-array-mlist pa lpm)
          (while (perm-lex-next n pa)
            (push-array-mlist pa lpm))))
    `((mlist simp) ,@(nreverse lpm))))

(defmfun $perms_lex_array (n &optional r0 rf)
  (check-pos-integer n "perms_lex")
  (when r0 (check-integer-n1-n2 r0 0 (1- (factorial n)) "perms_lex"))
  (when rf (check-integer-n1-n2 rf r0 (1- (factorial n)) "perms_lex"))
  (let*
    ((pa (make-array n :element-type 'fixnum))
     (n-perms (if (and r0 rf) (1+ (- rf r0)) (if r0 1 (factorial n))))
     (lpm (make-array n-perms))
     (j 0))
    (if r0
        (progn
          (perm-lex-unrank n (1+ r0) pa)
          (setf (aref lpm j) (array-1- (copy-seq pa)))
          (incf j)
          (when rf
            (dotimes (k (- rf r0))
              (perm-lex-next n pa)
              (setf (aref lpm j) (array-1- (copy-seq pa)))
              (incf j))))
        (progn
          (dotimes (i n) (setf (aref pa i) (1+ i)))
          (setf (aref lpm j) (array-1- (copy-seq pa)))
          (incf j)
          (while (perm-lex-next n pa)
            (setf (aref lpm j) (array-1- (copy-seq pa)))
            (incf j))))
    lpm))

(defmfun $perms_lex (n &optional r0 rf) ($perms_lex_list n r0 rf))

;;; $perm_lex_next finds the next permutation in lexicographic order

(defmfun $perm_lex_next_list (pm)
  (check-perm pm "perm_lex_next") 
  (let* ((n ($length pm)) (pa (make-array n :element-type 'fixnum)))
    (setq pa (coerce (rest pm) '(vector fixnum)))
    (unless (perm-lex-next n pa)
      (return-from $perm_lex_next_list nil))
    (concatenate 'list '((mlist simp)) pa)))

(defmfun $perm_lex_next_array (pm)
  (check-perm-array pm "perm_lex_next") 
  (let*
    ((n (length pm))
     (pa (make-array n :element-type 'fixnum)))
    (dotimes (i n) (setf (aref pa i) (1+ (aref pm i))))
    (unless (perm-lex-next n pa)
      (return-from $perm_lex_next_array nil))
    (array-1- pa)))

(defmfun $perm_lex_next (pm) ($perm_lex_next_list pm))

;;; $perm_lex_unrank finds the n-degree permutation with lexicographic rank r

(defmfun $perm_lex_unrank_list (n r)
  (check-pos-integer n "perm_lex_unrank")
  (check-integer-n1-n2 r 1 (factorial n) "perm_lex_unrank")
  (let ((pa (make-array n :element-type 'fixnum)))
    (perm-lex-unrank n r pa)
    (concatenate 'list `((mlist simp)) pa)))

(defmfun $perm_lex_unrank_array (n r)
  (check-pos-integer n "perm_lex_unrank")
  (check-integer-n1-n2 r 0 (1- (factorial n)) "perm_lex_unrank")
  (let ((pa (make-array n :element-type 'fixnum)))
    (perm-lex-unrank n (1+ r) pa)
    (array-1- pa)))

(defmfun $perm_lex_unrank (n r) ($perm_lex_unrank_list n r))

;;; perm-lex-next finds next permutation in the lexicographic order.
;;; Based on Algorithm 2.14 from Kreher & Stinson (1999). Combinatorial
;;; Algorithms.
(defun perm-lex-next (n pa)
  (declare (type (simple-array fixnum *) pa))
  (declare (type fixnum n))
  (let ((i (1- n)) (j n))
    (while (and (> i 0) (< (aref pa i) (aref pa (1- i))))
      (decf i))
    (when (= i 0) (return-from perm-lex-next nil))
    (while (< (aref pa (1- j)) (aref pa (1- i)))
      (decf j))
    (array-transposition pa i j)
    (dotimes (k (floor (/ (- n i) 2)))
      (array-transposition pa (+ k i 1) (- n k)))
    pa))

;;; perm-lex-unrank finds the n-degree permutation of in position
;;; r (from 1 to n!) in the lexicographic ordering of permutations.
;;; Algorithm 2.16: from Kreher & Stinson (1999). Combinatorial Algorithms.
(defun perm-lex-unrank (n r pa)
  (declare (type (simple-array fixnum *) pa))
  (declare (type fixnum n))
  (declare (type fixnum r))
  (let (d)
    (setf (aref pa (1- n)) 1)
    (dotimes (j (1- n))
      (setq d (/ (mod (1- r) (factorial (+ j 2))) (factorial (1+ j))))
      (decf r (* d (factorial (1+ j))))
      (setf (aref pa (- n j 2)) (1+ d))
      (loop for i from (- n j 1) to (1- n) do
           (when (> (aref pa i) d)
             (setf (aref pa i) (1+ (aref pa i))))))
    pa))

;;; $perms returns a list of the permutations of order n
;;; in Trotter-Johnson ordering, using a simpler algorithm

(defmfun $perms_list (n &optional r0 rf)
  (check-pos-integer n "perms")
  (when r0 (check-integer-n1-n2 r0 1 (factorial n) "perms"))
  (when rf (check-integer-n1-n2 rf r0 (factorial n) "perms"))
  (let ((pa (make-array n :element-type 'fixnum)) lpm)
    (if r0
        (progn
          (perm-unrank n r0 pa)
          (push-array-mlist pa lpm)
          (when rf
            (loop for r from r0 to (- rf 1) do
                 (array-adjacent-transposition pa (transposition-next n r))
                 (push-array-mlist pa lpm))))
        (progn
          (dotimes (i n) (setf (aref pa i) (1+ i)))
          (push-array-mlist pa lpm)
          (loop for r from 1 to (1- (factorial n)) do
               (array-adjacent-transposition pa (transposition-next n r))
               (push-array-mlist pa lpm))))
    `((mlist simp) ,@(nreverse lpm))))

(defmfun $perms_array (n &optional r0 rf)
  (check-pos-integer n "perms")
  (when r0 (check-integer-n1-n2 r0 0 (1- (factorial n)) "perms"))
  (when rf (check-integer-n1-n2 rf r0 (1- (factorial n)) "perms"))
  (let*
    ((pa (make-array n :element-type 'fixnum))
     (n-perms (if (and r0 rf) (1+ (- rf r0)) (if r0 1 (factorial n))))
     (lpm (make-array n-perms))
     (j 0))
    (if r0
        (progn
          (perm-unrank n (1+ r0) pa)
          (setf (aref lpm j) (array-1- (copy-seq pa)))
          (incf j)
          (when rf
            (loop for r from r0 to (- rf 1) do
                 (array-adjacent-transposition pa (transposition-next n (1+ r)))
                 (setf (aref lpm j) (array-1- (copy-seq pa)))
                 (incf j))))
        (progn
          (dotimes (i n) (setf (aref pa i) (1+ i)))
          (setf (aref lpm j) (array-1- (copy-seq pa)))
          (incf j)
          (loop for r from 1 to (1- (factorial n)) do
               (array-adjacent-transposition pa (transposition-next n r))
               (setf (aref lpm j) (array-1- (copy-seq pa)))
               (incf j))))
    lpm))

(defmfun $perms (n &optional r0 rf) ($perms_list n r0 rf))

;;; $perm_unrank finds the n-degree permutation with Trotter-Johnson rank r

(defmfun $perm_unrank_list (n r)
  (check-pos-integer n "perm_unrank")
  (check-integer-n1-n2 r 1 (factorial n) "perm_unrank")
  (let ((pa (make-array n :element-type 'fixnum)))
    (perm-unrank n r pa)
    (concatenate 'list `((mlist simp)) pa)))

(defmfun $perm_unrank_array (n r)
  (check-pos-integer n "perm_unrank")
  (check-integer-n1-n2 r 0 (1- (factorial n)) "perm_unrank")
  (let ((pa (make-array n :element-type 'fixnum)))
    (perm-unrank n (1+ r) pa)
    (array-1- pa)
    pa))

(defmfun $perm_unrank (n r) ($perm_unrank_list n r))

;;; $perm_rank finds the position of the given permutation in
;;; the Trotter-Johnson ordering of permutations (from 1 to n!).
;;; Algorithm 2.17: from Kreher & Stinson (1999). Combinatorial Algorithms.

(defmfun $perm_rank_list (pm)
  (check-perm pm "perm_rank") 
  (let (i k (r 1) (n ($length pm)))
    (loop for j from 2 to n do
         (setq k 1 i 1)
         (while (/= (nth i pm) j)
           (and (< (nth i pm) j) (incf k))
           (incf i))
         (if (= (mod r 2) 1)
             (setq r (- (+ (* j r) 1) k))
             (setq r (+ (* j (1- r)) k))))
    r))

(defmfun $perm_rank_array (pm)
  (check-perm-array pm "perm_rank") 
  (let (i k (r 1) (n (length pm)))
    (loop for j from 2 to n do
         (setq k 1 i 0)
         (while (/= (1+ (aref pm i)) j)
           (and (< (1+ (aref pm i)) j) (incf k))
           (incf i))
         (if (= (mod r 2) 1)
             (setq r (- (+ (* j r) 1) k))
             (setq r (+ (* j (1- r)) k))))
    (1- r)))

#+nil (defmfun $perm_rank (pm) ($perm_rank_list pm))

(defmfun $perm_rank_via_perm_rank_array (pm)
  (let ((pm-array (array-perm-from-list pm)))
    (1+ ($perm_rank_array pm-array))))

#-nil (defmfun $perm_rank (pm) ($perm_rank_via_perm_rank_array pm))

;;; perm-unrank returns the n-degree permutation in position r
;;; (from 1 to n!) in the Trotter-Johnson ordering of permutations.
;;; Algorithm 2.18: from Kreher & Stinson (1999). Combinatorial Algorithms.
(defun perm-unrank (n r pa)
  (declare (type (simple-array fixnum *) pa))
  (declare (type fixnum n))
  (declare (type fixnum r))
  (let (r1 (r2 0) k)
    (setf (aref pa 0) 1)
    (loop for j from 2 to n do
         (setq r1 (floor (/ (* (1- r) (factorial j)) (factorial n))))
         (setq k (- r1 (* j r2)))
         (if (= (mod r2 2) 0)
             (progn
               (loop for i from (1- j) downto (- j k) do
                    (setf (aref pa i) (aref pa (1- i))))
               (setf (aref pa (- j k 1)) j)) 
             (progn
               (loop for i from (1- j) downto (1+ k) do
                    (setf (aref pa i) (aref pa (1- i))))
               (setf (aref pa k) j)))
         (setq r2 r1))))
 
;;; transposition-next finds the first index of the adjacent transposition
;;; to be applied to the n-degree permutation of Trotter-Johnson rank r, in
;;; order to get the permutation of rank r+1 (r must be between 1 and n!-1)
(defun transposition-next (n r)
  (let ((d 0) m k)
    (setf (values m k) (floor r n))
    (while (= k 0)
      (setq  r m)
      (decf n)
      (when (= (mod m 2) 1) (incf d))
      (setf (values m k) (floor r n)))
    (if (= (mod m 2) 0)
        (+ (- n k) d)
        (+ k d))))

;;; $perm_next finds the next permutation in Trotter-Johnson ordering

(defmfun $perm_next_list (pm)
  (check-perm pm "perm_next") 
  (let ((n ($length pm)) (r ($perm_rank pm)) (qm (copy-list pm)) i)
    (when (= r (factorial n)) (return-from $perm_next_list nil))
    (setq i (transposition-next n r))
    (rotatef (nth i qm) (nth (1+ i) qm))
    qm))

(defmfun $perm_next_array (pm)
  (check-perm-array pm "perm_next") 
  (let ((n (length pm)) (r (1+ ($perm_rank_array pm))) (qm (copy-seq pm)) i)
    (when (= r (factorial n)) (return-from $perm_next_array nil))
    (setq i (transposition-next n r))
    (rotatef (aref qm (1- i)) (aref qm i))
    qm))

#+nil (defmfun $perm_next (pm) ($perm_next_list pm))

(defmfun $perm_next_via_perm_next_array (pm)
  (let*
    ((pm-array (array-perm-from-list pm))
     (result ($perm_next_array pm-array)))
    (when result (list-perm-from-array result))))

#-nil (defmfun $perm_next (pm) ($perm_next_via_perm_next_array pm))

;;; $random_perm generates a random permutation of degree n, using algorithm
;;; 5.4 from Reingold, Nievergelt and Deo. Combinatorial algorithms: theory and
;;; practice. 1977

(defmfun $random_perm_list (n)
  (check-pos-integer n "random_perm")
  (let ((pm (cons '(mlist) (loop for i from 1 to n collecting i))))
    (loop for i from n downto 2 do
         (rotatef (nth i pm) (nth (1+ ($random i)) pm)))
    pm))

(defmfun $random_perm_array (n)
  (check-pos-integer n "random_perm_array")
  (let ((pm (make-array n :element-type 'fixnum)))
    (dotimes (i n) (setf (aref pm i) i))
    (loop for i from (1- n) downto 1 do
         (rotatef (aref pm i) (aref pm ($random (1+ i)))))
    pm))

(defmfun $random_perm_via_random_perm_array (n)
  (let ((array-pm ($random_perm_array n)) list-pm)
    (dotimes (i n) (push (1+ (aref array-pm i)) list-pm))
    (cons '(mlist) (reverse list-pm))))

#-nil (defmfun $random_perm (n) ($random_perm_via_random_perm_array n))

#+nil (defmfun $random_perm (n) ($random_perm_list n))
