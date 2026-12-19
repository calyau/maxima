;; -*-  Mode: Lisp; Package: Maxima; Syntax: Common-Lisp; Base: 10 -*- ;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;     The data in this file contains enhancements.                   ;;;;;
;;;                                                                    ;;;;;
;;;  Copyright (c) 1984,1987 by William Schelter,University of Texas   ;;;;;
;;;     All rights reserved                                            ;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;     (c) Copyright 1982 Massachusetts Institute of Technology         ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(in-package :maxima)

(macsyma-module compar)

(load-macsyma-macros mrgmac)

(declare-top (special success))

(defvar *debug-compar* nil
  "Enables debugging code for this file.")

(defvar %initiallearnflag nil)

(defmvar complexsign nil
  "If T, COMPAR attempts to work in a complex mode.
	  This scheme is only very partially developed at this time."
  no-reset)

(defmvar $signbfloat t)
(defmvar $askexp)
(defmvar $assume_pos nil)
(defmvar $assume_pos_pred nil)

(defmvar factored nil)

;; The *LOCAL-SIGNS* variable contains a list of facts that are local to the
;; current evaluation. These are stored in the assume database (in the global
;; context) by asksign1 when the user answers questions. A "top-level"
;; evaluation is run by MEVAL* and that function calls CLEARSIGN when it
;; finishes to discard them.
(defmvar *local-signs* nil)

;; SIGN, MINUS, ODDS and EVENS are set together by the sign code (SIGN1 and the
;; SIGN-<OP> handlers) and must be kept mutually consistent. For a weak result,
;; it is NOT enough to set SIGN: ASKSIGN1 and SIGN-MTIMES read the other three.
;; Model the expression whose sign was just computed as
;;
;;     (MINUS ? -1 : 1) * product(ODDS) * product(EVENS)^2,
;;
;; so the invariant maintained is
;;
;;     SIGN = (MINUS ? flip) sign(product(ODDS) * product(EVENS)^2).
;;
;; SIGN:  The sign class: $POS, $NEG, $ZERO, or the weak $PZ (>= 0), $NZ (<= 0),
;;        $PN (# 0), $PNZ (unknown); also $COMPLEX/$IMAGINARY in complex mode.
;; ODDS:  Factors whose sign genuinely matters (odd multiplicity); their product
;;        carries the sign. For a weak result ($PZ/$NZ/$PN/$PNZ), record here
;;        the sub-expression(s) ASKSIGN should actually ask the user about.
;; EVENS: Factors that are non-negative by construction (even power, square, or
;;        abs): Each factor E enters as E^2, so only whether it is zero matters,
;;        never its sign. ASKSIGN treats these as "nonzero => pos".
;; MINUS: T iff the true sign is the flip of that product (a negative value was
;;        factored out), NIL otherwise.
;;
;; ASKSIGN1 questions the user about product(ODDS) * product(EVENS)^2 and then
;; flips by MINUS, so all four must describe the WHOLE expression SIGN refers
;; to, not a leftover sub-part, and not stale values left by an earlier call.
;; They are NOT optional: A handler that sets a weak SIGN without setting them
;; makes ASKSIGN ask about the wrong thing.
;;
(defmvar sign nil)
(defmvar minus nil)
(defmvar odds nil)
(defmvar evens nil)

(defvar $useminmax t)

(defvar *inconsistent-declarations*
  ;; Note that the following list of inconsistent type declaration pairs
  ;; intentionally omits cases that can be detected by the inferencing engine,
  ;; e.g., ($even . $odd). Similarly, the pair ($imaginary . $real) also covers
  ;; $rational, $irrational, $integer, $even and $odd on the right hand side via
  ;; inferencing.
  '(($integer . $noninteger)
    ($noninteger . $integer)
    ($even . $noninteger)
    ($odd . $noninteger)
    ($rational . $imaginary)   ; Maxima doesn't seem to think of zero
    ($irrational . $imaginary) ; as an imaginary number,
    ($real . $imaginary)       ; therefore these pairs are all
    ($imaginary . $real)       ; inconsistent.
    ($increasing . $decreasing)
    ($decreasing . $increasing)
    ($symmetric . $antisymmetric)
    ($antisymmetric . $symmetric)
    ($oddfun . $evenfun)
    ($evenfun . $oddfun)
    ($lassociative . $rassociative)
    ($rassociative . $lassociative))
  "Pairs of declarations that cannot both hold, excluding those that the
  inferencing engine can detect")

(defvar *compsplt-for-sign* nil
  "T only while COMPSPLT is splitting in order to derive a sign")

;; Remove this (nil'ed out) function after a while.  We should be
;; using POWER instead of POW.
#+nil
(defmacro pow (&rest x)
  `(power ,@x))

(defun lmul (l)
  (simplify (cons '(mtimes) l)))

(defun conssize (x)
  (if (atom x)
      0
      (do ((x (cdr x) (cdr x))
	   (sz 1))
	  ((null x) sz)
	(incf sz (1+ (conssize (car x)))))))

;;;  Functions for creating, activating, manipulating, and killing contexts

;;; This "turns on" a context, making its facts visible.

(defmfun $activate (&rest args)
  (dolist (c args)
    (cond ((not (symbolp c)) (nc-err '$activate c))
	  ((member c (cdr $activecontexts) :test #'eq))
	  ((member c (cdr $contexts) :test #'eq)
	   (setq $activecontexts (mcons c $activecontexts))
	   (activate c))
	  (t (merror (intl:gettext "activate: no such context ~:M") c))))
  '$done)

;;; This "turns off" a context, keeping the facts, but making them invisible

(defmfun $deactivate (&rest args)
  (dolist (c args)
    (cond ((not (symbolp c)) (nc-err '$deactivate c))
	  ((member c (cdr $contexts) :test #'eq)
	   (setq $activecontexts ($delete c $activecontexts))
	   (deactivate c))
	  (t (merror (intl:gettext "deactivate: no such context ~:M") c))))
  '$done)

;;; This function prints out a list of the facts in the specified context.
;;; No argument implies the current context.

(defmfun $facts (&optional (ctxt $context))
  (if (member ctxt (cdr $contexts))
      (facts1 ctxt t)
      (facts2 ctxt)))

(defun facts1 (con &optional hide-derived)
  (contextmark)
  (do ((l (zl-get con 'data) (cdr l))
       (nl)
       (u))
      ((null l) (cons '(mlist) nl))
    (when (and (visiblep (car l))
               (not (and hide-derived (zl-get (car l) 'derived))))
      (push (intext (caaar l) (cdaar l)) nl))))

;; Look up facts from the database which contain expr. expr can be a symbol or 
;; a more general expression.
(defun facts2 (expr)
  (labels ((among (x l)
             (cond ((null l) nil)
                   ((or (atom l) (mnump l)) (alike1 x l))
                   ((alike1 x l) t)
                   (t
                    (do ((ll (cdr l) (cdr ll)))
                        ((null ll) nil)
                      (if (among x (car ll)) (return t)))))))
  (do ((facts (cdr ($facts $context)) (cdr facts))
       (ans))
      ((null facts) (return (cons '(mlist) (reverse ans))))
    (when (or (among expr (cadar facts))
              (among expr (caddar facts)))
      (push (car facts) ans)))))

(defun intext (rel body)
  (setq body (mapcar #'doutern body))
  (cond ((eq 'kind rel) (cons '($kind) body))
	((eq 'par rel) (cons '($par) body))
	((eq 'mgrp rel) (cons '(mgreaterp) body))
	((eq 'mgqp rel) (cons '(mgeqp) body))
	((eq 'meqp rel) (cons '($equal) body))
	((eq 'mnqp rel) (list '(mnot) (cons '($equal) body)))))

(defprop $context asscontext assign)

;;; This function switches contexts, creating one if necessary.

(defun asscontext (xx y)
  (declare (ignore xx))
  (cond ((not (symbolp y)) (nc-err "context assignment" y))
	((eq y '$global)
	 (merror (intl:gettext "context: ~M cannot be made the current context.") y))
	((member y $contexts :test #'eq) (setq context y $context y))
	(t ($newcontext y))))

;;; This function actually creates a context whose subcontext is $GLOBAL.
;;; It also switches contexts to the newly created one.
;;; If no argument supplied, then invent a name via gensym and use that.

(defmfun $newcontext (&rest args)
  (if (null args)
    ($newcontext ($gensym "context")) ;; make up a name and try again
    (if (> (length args) 1)
      (merror "newcontext: found more than one argument.")
      (let ((x (first args)))
        (cond
          ((not (symbolp x)) (nc-err '$newcontext x))
          ((member x $contexts :test #'eq)
           (mtell (intl:gettext "newcontext: context ~M already exists.") x) nil)
          (t
            (setq $contexts (mcons x $contexts))
            (putprop x '($global) 'subc)
            (setq context x $context x)))))))

;;; This function creates a supercontext.  If given one argument, it
;;; makes the current context be the subcontext of the argument.  If
;;; given more than one argument, the first is assumed the name of the
;;; supercontext and the rest are the subcontexts.
;;; If no arguments supplied, then invent a name via gensym and use that.

(defmfun $supcontext (&rest x)
  (cond ((null x) ($supcontext ($gensym "context"))) ;; make up a name and try again
	((caddr x) (merror (intl:gettext "supcontext: found more than two arguments.")))
	((not (symbolp (car x))) (nc-err '$supcontext (car x)))
	((member (car x) $contexts :test #'eq)
	 (merror (intl:gettext "supcontext: context ~M already exists.") (car x)))
	((and (cadr x) (not (member (cadr x) $contexts :test #'eq)))
	 (merror (intl:gettext "supcontext: no such context ~M") (cadr x)))
	(t (setq $contexts (mcons (car x) $contexts))
	   (putprop (car x) (ncons (or (cadr x) $context)) 'subc)
	   (setq context (car x) $context (car x)))))

;;; This function kills a context or a list of contexts

(defmfun $killcontext (&rest args)
 (let ((done t))
  (dolist (c args)
    (if (symbolp c)
	  (unless (killcontext c) (setq done nil))
	  (nc-err '$killcontext c)))
  (db-gc)
  (if done '$done '$not_done)))

(defun killallcontexts ()
  (mapcar #'killcontext (cdr $contexts))
  (setq $context '$initial context '$initial current '$initial
	$contexts '((mlist) $initial $global))
  ;;The DB variables
  ;;conmark, conunmrk, conindex, connumber, and contexts
  ;;concern garbage-collectible contexts, and so we're
  ;;better off not resetting them.
  (defprop $global 1 cmark) (defprop $initial 1 cmark)
  (defprop $initial ($global) subc)
  (db-gc))

(defun killcontext (x)
  "Kills the context X and returns T. Complains and returns NIL when X is not a
  context or is currently active, and returns NIL for the global context."
  (cond ((not (member x $contexts :test #'eq))
	 (mtell (intl:gettext "killcontext: no such context ~M.") x)
	 nil)
	((eq x '$global) nil)
	((eq x '$initial)
	 (mapc #'remov (zl-get '$initial 'data))
	 (remprop '$initial 'data)
	 t)
	;; Refuse killing X if the current context or another activated context is
	;; built on it. After CONTEXTMARK, the CMARK of X counts the current and
	;; the activated contexts that are X or built on X.
	((and (not (eq $context x))
	      (progn (contextmark)
	             (< (if (member x (cdr $activecontexts)) 1 0)
	                (or (zl-get x 'cmark) 0)))) ; missing CMARK -> zero
	 (mtell (intl:gettext "killcontext: context ~M is currently active.") x)
	 nil)
        (t (if (member x $activecontexts)
               ;; X may have been activated. Deactivate it before deleting.
               ($deactivate x))
	   (setq $contexts ($delete x $contexts))
	   (cond ((and (eq x $context)
		       (equal ;;replace eq ?? wfs
			(zl-get x 'subc) '($global)))
		  (setq $context '$initial)
		  (setq context '$initial))
		 ((eq x $context)
		  (setq $context (car (zl-get x 'subc)))
		  (setq context (car (zl-get x 'subc)))))
	   (killc x)
	   t)))

(defun nc-err (fn x)
  (merror (intl:gettext "~M: context name must be a symbol; found ~M") fn x))

;; Simplification and evaluation of boolean expressions
;;
;; Simplification of boolean expressions:
;;
;; and and or are declared nary. The sole effect of this is to allow Maxima to
;; flatten nested expressions, e.g., a and (b and c) => a and b and c
;; (The nary declaration does not make and and or commutative, and and and or
;; are not otherwise declared commutative.)
;;
;; and: if any argument simplifies to false, return false
;;  otherwise omit arguments which simplify to true and simplify others
;;  if only one argument remains, return it
;;  if none remain, return true
;;
;; or: if any argument simplifies to true, return true
;;  otherwise omit arguments which simplify to false and simplify others
;;  if only one argument remains, return it
;;  if none remain, return false
;;
;; not: if argument simplifies to true / false, return false / true
;;  otherwise reverse sense of comparisons (if argument is a comparison)
;;  otherwise return not <simplified argument>
;;
;; Evaluation (MEVAL) of boolean expressions:
;; same as simplification except evaluating (MEVALP) arguments instead of simplifying
;; When prederror = true, complain if expression evaluates to something other than T / NIL
;; (otherwise return unevaluated boolean expression)
;;
;; Evaluation (MEVALP) of boolean expressions:
;; same as simplification except evaluating (MEVALP) arguments instead of simplifying
;; When prederror = true, complain if expression evaluates to something other than T / NIL
;; (otherwise return unevaluated boolean expression)
;;
;; Simplification of "is" expressions:
;; if argument simplifies to true/false, return true/false
;; otherwise return is (<simplified argument>)
;;
;; Evaluation of "is" expressions:
;; if argument evaluates to true/false, return true/false
;; otherwise return unknown if prederror = false, else trigger an error
;;
;; Simplification of "maybe" expressions:
;; if argument simplifies to true/false, return true/false
;; otherwise return maybe (<simplified expression>)
;;
;; Evaluation of "maybe" expressions:
;; if argument evaluates to true/false, return true/false
;; otherwise return unknown

(defprop $is simp-$is operators)
(defprop %is simp-$is operators)
(defprop $maybe simp-$is operators)
(defprop %maybe simp-$is operators)

					; I'VE ASSUMED (NULL Z) => SIMPLIFIY ARGUMENTS
					; SAME WITH SIMPCHECK (SRC/SIMP.LISP)
					; SAME WITH TELLSIMP-GENERATED SIMPLIFICATION FUNCTIONS
					; SAME WITH SIMPLIFICATION OF %SIN
					; PRETTY SURE I'VE SEEN OTHER EXAMPLES AS WELL
					; Z SEEMS TO SIGNIFY "ARE THE ARGUMENTS SIMPLIFIED YET"

(defun maybe-simplifya (x z)
  (if z x (simplifya x z)))

(defun maybe-simplifya-protected (x z)
  (let ((errcatch t) ($errormsg nil))
    (ignore-errors (maybe-simplifya x z) x)))

(defun simp-$is (x yy z)
  (declare (ignore yy))
  (let ((a (maybe-simplifya (cadr x) z)))
    (if (or (eq a t) (eq a nil))
	a
	`((,(caar x) simp) ,a))))

(defmspec $is (form)
  (oneargcheck form)
  (destructuring-bind (answer patevalled)
      (mevalp1 (cadr form))
    (cond ((member answer '(t nil) :test #'eq) answer)
	  ;; I'D RATHER HAVE ($PREDERROR ($THROW `(($PREDERROR) ,PATEVALLED))) HERE
	  ($prederror (pre-err patevalled))
	  (t '$unknown))))

(defmspec $maybe (form)
  (oneargcheck form)
  (let* ((pat (cadr form))
	 (x (let (($prederror nil)) (mevalp1 pat)))
	 (ans (car x)))
    (if (member ans '(t nil) :test #'eq)
	ans
	'$unknown)))

(defun is (pred)
  (let (($prederror t))
    (mevalp pred)))

					; The presence of OPERS tells SIMPLIFYA to call OPER-APPLY,
					; which calls NARY1 to flatten nested "and" and "or" expressions
					; (due to $NARY property of MAND and MOR, declared elsewhere).

(putprop 'mand t 'opers)
(putprop 'mor t 'opers)

(putprop 'mnot 'simp-mnot 'operators)
(putprop 'mand 'simp-mand 'operators)
(putprop 'mor 'simp-mor 'operators)

(defun simp-mand (x yy z)
  (declare (ignore yy))
  (do ((l (cdr x) (cdr l))
       (a)
       (simplified))
      ((null l)
       (cond ((= (length simplified) 0) t)
	     ((= (length simplified) 1) (car simplified))
	     (t (cons '(mand simp) (reverse simplified)))))
    (setq a (maybe-simplifya (car l) z))
    (cond ((null a) (return nil))
	  ((eq a '$unknown) (unless (member '$unknown simplified :test #'eq) (push a simplified)))
	  ((not (member a '(t nil) :test #'eq)) (push a simplified)))))

(defun simp-mor (x yy z)
  (declare (ignore yy))
  (do ((l (cdr x) (cdr l))
       (a)
       (simplified))
      ((null l)
       (cond ((= (length simplified) 0) nil)
	     ((= (length simplified) 1) (car simplified))
	     (t (cons '(mor simp) (reverse simplified)))))
    (setq a (maybe-simplifya (car l) z))
    (cond ((eq a t) (return t))
	  ((eq a '$unknown) (unless (member '$unknown simplified :test #'eq) (push a simplified)))
	  ((not (member a '(t nil) :test #'eq)) (push a simplified)))))

					; ALSO CUT STUFF ABOUT NOT EQUAL => NOTEQUAL AT TOP OF ASSUME

(defun simp-mnot (x yy z)
  (declare (ignore yy))
  (let ((arg (maybe-simplifya (cadr x) z)))
    (if (atom arg)
	(cond ((or (eq arg t) (eq arg '$true))
	       nil)
	      ((or (eq arg nil) (eq arg '$false))
	       t)
	      ((eq arg '$unknown)
	       '$unknown)
	      (t `((mnot simp) ,arg)))
	(let ((arg-op (caar arg)) (arg-arg (cdr arg)))
	  ;;(setq arg-arg (mapcar #'(lambda (a) (maybe-simplifya a z)) arg-arg))
          (cond ((eq arg-op 'mlessp)
                 (simplify `((mgeqp) ,@arg-arg)))
                ((eq arg-op 'mleqp)
                 (simplify `((mgreaterp) ,@arg-arg)))
                ((eq arg-op 'mequal)
                 (simplify `((mnotequal) ,@arg-arg)))
                ((eq arg-op '$equal)
                 (simplify `(($notequal) ,@arg-arg)))
                ((eq arg-op 'mnotequal)
                 (simplify `((mequal) ,@arg-arg)))
                ((eq arg-op '$notequal)
                 (simplify `(($equal) ,@arg-arg)))
                ((eq arg-op 'mgeqp)
                 (simplify `((mlessp) ,@arg-arg)))
                ((eq arg-op 'mgreaterp)
                 (simplify `((mleqp) ,@arg-arg)))
		((eq arg-op 'mnot)
		 (car arg-arg))
		;; Distribute negation over conjunction and disjunction;
		;; analogous to '(- (a + b)) --> - a - b.
		((eq arg-op 'mand)
		 (let ((L (mapcar #'(lambda (e) `((mnot) ,e)) arg-arg)))
		   (simplifya `((mor) ,@L) nil)))
		((eq arg-op 'mor)
		 (let ((L (mapcar #'(lambda (e) `((mnot) ,e)) arg-arg)))
		   (simplifya `((mand) ,@L) nil)))
		(t `((mnot simp) ,arg)))))))

;; =>* N.B. *<=
;; The translator depends on some stuff in here.
;; Check it out in the transl module ACALL before proceeding.

(defun mevalp (pat)
  (let* ((x (mevalp1 pat))
	 (ans (car x))
	 (patevalled (cadr x)))
    (cond ((member ans '(t ()) :test #'eq) ans)
	  ;; I'D RATHER HAVE ($PREDERROR ($THROW `(($PREDERROR) ,PATEVALLED))) HERE
	  ($prederror (pre-err patevalled))
	  (t (or patevalled ans)))))

(defun mevalp1 (pat)
  (let (patevalled ans)
    (setq ans
          (cond ((and (not (atom pat))
                      (member (caar pat) '(mnot mand mor) :test #'eq))
                 (cond ((eq 'mnot (caar pat)) (is-mnot #'mevalp (cadr pat)))
                       ((eq 'mand (caar pat)) (is-mand #'mevalp (cdr pat)))
                       (t (is-mor #'mevalp (cdr pat)))))
                ((atom (setq patevalled (specrepcheck (meval pat))))
                 patevalled)
                ((member (caar patevalled) '(mnot mand mor) :test #'eq)
                 (return-from mevalp1 (mevalp1 patevalled)))
                (t
                 (mevalp2 patevalled
                          (caar patevalled)
                          (cadr patevalled)
                          (caddr patevalled)))))
    (list ans patevalled)))

(defun mevalp2 (patevalled pred arg1 arg2)
  (cond ((eq 'mequal pred) (like arg1 arg2))
	((eq '$equal pred) (meqp arg1 arg2))
	((eq 'mnotequal pred) (not (like arg1 arg2)))
	((eq '$notequal pred) (mnqp arg1 arg2))
	((eq 'mgreaterp pred) (mgrp arg1 arg2))
	((eq 'mlessp pred) (mgrp arg2 arg1))
	((eq 'mgeqp pred) (mgqp arg1 arg2))
	((eq 'mleqp pred) (mgqp arg2 arg1))
	(t (isp (munformat patevalled)))))

(defun pre-err (pat)
  (merror (intl:gettext "Unable to evaluate predicate ~M") pat))

(defun is-mnot (pred-eval pred)
  (setq pred (funcall pred-eval pred))
  (cond ((eq t pred) nil)
	((not pred))
	(t (pred-reverse pred))))

(defun pred-reverse (pred)
  (take '(mnot) pred))
 
(defun is-mand (pred-eval pl)
  (do ((dummy)
       (npl))
      ((null pl) (cond ((null npl))
		       ((null (cdr npl)) (car npl))
		       (t (cons '(mand) (nreverse npl)))))
    (setq dummy (funcall pred-eval (car pl)) pl (cdr pl))
    (cond ((eq t dummy))
	  ((null dummy) (return nil))
	  (t (push dummy npl)))))

(defun is-mor (pred-eval pl)
  (do ((dummy)
       (npl))
      ((null pl) (cond ((null npl) nil)
		       ((null (cdr npl)) (car npl))
		       (t (cons '(mor) (nreverse npl)))))
    (setq dummy (funcall pred-eval (car pl)) pl (cdr pl))
    (cond ((eq t dummy) (return t))
	  ((null dummy))
	  (t (push dummy npl)))))

(defmspec $assume (x)
  (setq x (cdr x))
  (do ((nl)) ((null x) (cons '(mlist) (nreverse nl)))
    (cond ((atom (car x)) (push (assume (meval (car x))) nl))
	  ((eq 'mand (caaar x))
	   (mapc #'(lambda (l) (push (assume (meval l)) nl))
		 (cdar x)))
	  ((eq 'mnot (caaar x))
	   (push (assume (meval (pred-reverse (cadar x)))) nl))
	  ((eq 'mor (caaar x))
	   (merror (intl:gettext "assume: argument cannot be an 'or' expression; found ~M") (car x)))
	  ((eq (caaar x) 'mequal)
	   (merror (intl:gettext "assume: argument cannot be an '=' expression; found ~M~%assume: maybe you want 'equal'.") (car x)))
	  ((eq (caaar x) 'mnotequal)
	   (merror (intl:gettext "assume: argument cannot be a '#' expression; found ~M~%assume: maybe you want 'not equal'.") (car x)))
	  (t (push (assume (meval (car x))) nl)))
    (setq x (cdr x))))

(defun assume (pat)
  (if (and (not (atom pat))
	   (eq (caar pat) 'mnot)
	   (not (atom (cadr pat)))
	   (eq (caaadr pat) '$equal))
      (setq pat `(($notequal) ,@(cdadr pat))))
  (cond ((not (learnablep pat)) '$meaningless)
	((eq (caar pat) '$kind) (assume-kind pat))
	(t
	 (let ((dummy (let ($assume_pos) (car (mevalp1 pat)))))
	   (cond ((eq dummy t) '$redundant)
		 ((null dummy) '$inconsistent)
		 ((atom dummy) '$meaningless)
		 (t (learn pat t)))))))

(defun assume-kind (pat)
  "assume() on a kind(x, property) expression, restricted to the features that
  facts() can emit, so that the output of facts() can be fed back to assume()."
  (let ((var (getopr (cadr pat)))
	(prop (caddr pat)))
    (cond
      ((not (member prop (cdr $features) :test #'eq))
       '$meaningless)
      ((truep (list 'kind var prop))
       '$redundant)
      ((declaration-inconsistent-p var prop)
       '$inconsistent)
      (t
       (meval `(($declare) ,var ,prop)) pat))))

(defvar *learnable-operators*
  '(mlessp mleqp mgreaterp mgeqp mequal $equal mnotequal $notequal $kind)
  "Operators of the expressions that LEARN can add to or remove from the
  database.")

(defun learnablep (pat)
  (and (not (atom pat))
       (not (atom (car pat)))
       (or (member (caar pat) *learnable-operators* :test #'eq)
	   (zl-get (caar pat) 'learn)
	   (zl-get (caar pat) 'unlearn))))

(defun learn (pat flag)
  (setq pat (subst-aliases pat))
  (cond ((atom pat))
        ;; Check for abs function in pattern.
        ((and (not limitp)
              (learn-abs pat flag)))
        ;; Check for constant expression in pattern.
        ((and (not limitp)
              (not *exact-signs*)
              (learn-numer pat flag)))
	((zl-get (caar pat) (if flag 'learn 'unlearn))
	 (funcall (zl-get (caar pat) (if flag 'learn 'unlearn)) pat))
	((eq (caar pat) 'mgreaterp) (daddgr flag (sub (cadr pat) (caddr pat))))
	((eq (caar pat) 'mgeqp) (daddgq flag (sub (cadr pat) (caddr pat))))
	((member (caar pat) '(mequal $equal) :test #'eq)
	 (daddeq flag (sub (cadr pat) (caddr pat))))
	((member (caar pat) '(mnotequal $notequal) :test #'eq)
	 (daddnq flag (sub (cadr pat) (caddr pat))))
	((eq (caar pat) 'mleqp) (daddgq flag (sub (caddr pat) (cadr pat))))
	((eq (caar pat) 'mlessp) (daddgr flag (sub (caddr pat) (cadr pat))))
	((eq (caar pat) '$kind)
	 (unless flag (unkind (getopr (second pat)) (third pat)))
	 pat)))

;;; When abs(x)<a is in the pattern, where a is a positive expression,
;;; then learn x<a and -x<a too, as derived facts.

(defun learn-abs (pat flag)
  (let (tmp pats approximate)
    (when (and (isinop pat 'mabs)
               ;; Check the sign of a only when learning: It may be unknown by
               ;; the time of unlearning, which removes only derived facts.
               (or (and (member (caar pat) '(mlessp mleqp))
                        (setq tmp (isinop (cadr pat) 'mabs))
                        (or (not flag)
                            (member ($sign (caddr pat)) '($pos $pz))))
                   (and (member (caar pat) '(mgreaterp mgeqp))
                        (or (not flag)
                            (member ($sign (cadr pat)) '($pos $pz)))
                        (setq tmp (isinop (caddr pat) 'mabs))))
               ;; The derived facts follow from the pattern if replacing
               ;; abs(x) by -abs(x) does not increase the smaller side minus
               ;; the larger side, as for abs(x) + c < a or k*abs(x) < a with
               ;; k > 0, but not for 2 - abs(x) < 1, that is abs(x) > 1. Use
               ;; CSIGN, as the replacement can make the difference complex.
               ;; Test this only when learning, too. The derived facts are
               ;; approximate if only a numerical value decides the test.
               (or (not flag)
                   (let* ((d (if (member (caar pat) '(mlessp mleqp))
                                 (sub (cadr pat) (caddr pat))
                                 (sub (caddr pat) (cadr pat))))
                          (s (sub d ($substitute (neg tmp) tmp d))))
                     (or (member (let ((*exact-signs* t)) ($csign s))
                                 '($pos $pz $zero))
                         (and (member ($csign s) '($pos $pz $zero))
                              (setq approximate t)))))
               (setq pats (list ($substitute (cadr tmp) tmp pat)
                                ($substitute (mul -1 (cadr tmp)) tmp pat)))
               ;; abs(x) < a holds iff x < a and -x < a both hold, so learn
               ;; both. Always learn, but unlearn only if both are known here.
               ;; Otherwise this fact has no derived facts here, as one of the
               ;; tests above failed when it was learned, and unlearning would
               ;; remove those of another fact.
               (or flag
                   (every #'(lambda (p)
                              (eq t (mevalp2 p (caar p) (cadr p) (caddr p))))
                          pats)))
      (let ((*derived-fact* t)
            (*approximate-fact* (or *approximate-fact* approximate)))
        (dolist (p pats)                ; learn additional facts
          (learn p flag))))
    nil))

;;; The value of a constant expression which can be numerically evaluated is
;;; learned as a derived fact.

(defun learn-numer (pat flag)
  (let (dum expr patnew)
    (do ((x (cdr pat) (cdr x)))
        ((null x) (setq patnew (reverse patnew)))
      (setq dum (constp (car x))
            expr (car x))
      (cond ((or (numberp (car x))
                 (ratnump (car x))))
            ((eq dum 'bigfloat)
             (if (prog2
                    (setq dum ($bfloat (car x)))
                    ($bfloatp dum))
                 (setq expr dum)))
            ((eq dum 'float)
             (if (and (setq dum (numer (car x)))
                      (numberp dum))
                 (setq expr dum)))
            ((and (member dum '(numer symbol) :test #'eq)
                  (prog2 
                     (setq dum (numer (car x)))
                     (or (null dum)
                         (and (numberp dum)
                              (prog2 
                                  (setq expr dum)
                                  (< (abs dum) 1.0e-6))))))
             (cond ($signbfloat
                    (and (setq dum ($bfloat (car x)))
                         ($bfloatp dum)
                         (setq expr dum))))))
      (setq patnew (cons expr patnew)))
    (setq patnew (cons (car pat) patnew))
    (when (and (not (alike (cdr pat) (cdr patnew)))
               (or (not (mnump (cadr patnew)))    ; not both sides of the
                   (not (mnump (caddr patnew))))) ; relation can be number
      (let ((*derived-fact* t) (*approximate-fact* t))
        (learn patnew flag)))           ; learn additional fact
    nil))

(defmspec $forget (x)
  (setq x (cdr x))
  (do ((nl))
      ((null x) (db-gc) (cons '(mlist) (nreverse nl)))
    (cond ((atom (car x)) (push (forget (meval (car x))) nl))
	  ((eq 'mand (caaar x))
	   (mapc #'(lambda (l) (push (forget (meval l)) nl)) (cdar x)))
	  ((eq 'mnot (caaar x))
	   (push (forget (meval (pred-reverse (cadar x)))) nl))
	  ((eq 'mor (caaar x))
	   (merror (intl:gettext "forget: argument cannot be an 'or' expression; found ~M") (car x)))
	  (t (push (forget (meval (car x))) nl)))
    (setq x (cdr x))))

(defun forget (pat)
  (cond (($listp pat)
	 (cons '(mlist simp) (mapcar #'forget1 (cdr pat))))
	(t (forget1 pat))))

(defun forget1 (pat)
  (cond ((and (not (atom pat))
	      (eq (caar pat) 'mnot)
	      (not (atom (cadr pat)))
	      (eq (caaadr pat) '$equal))
	 (setq pat `(($notequal) ,@(cdadr pat)))))
  (if (learnablep pat)
    (let* ((*fact-removed* nil)
	       (*fact-protected* nil)
	       (result (learn pat nil)))
      (cond
        (*fact-removed* result)
        (*fact-protected* '$not_done)
        (t '$redundant)))
    '$meaningless))

(defun restore-facts (factl)		; used by SAVE
  (dolist (fact factl)
    (cond ((eq (caar fact) '$kind)
	   (declarekind (cadr fact) (caddr fact))
	   (add2lnc (getop (cadr fact)) $props))
	  ((eq (caar fact) '$par))
	  (t (assume fact)))))

(defmacro compare (a b)
  `(sign1 (sub* ,a ,b)))

(defun maximum (l)
  (maximin l '$max))

(defun minimum (l)
  (maximin l '$min))

(defmspec mand (form)
  (setq form (cdr form))
  (do ((l form (cdr l))
       (x)
       (unevaluated))
      ((null l)
       (cond ((= (length unevaluated) 0) t)
	     ((= (length unevaluated) 1) (car unevaluated))
	     (t (cons '(mand) (reverse unevaluated)))))
    (setq x (mevalp (car l)))
    (cond ((null x) (return nil))
	  ((not (member x '(t nil) :test #'eq)) (push x unevaluated)))))

(defmspec mor (form)
  (setq form (cdr form))
  (do ((l form (cdr l))
       (x)
       (unevaluated))
      ((null l)
       (cond ((= (length unevaluated) 0) nil)
	     ((= (length unevaluated) 1) (car unevaluated))
	     (t (cons '(mor) (reverse unevaluated)))))
    (setq x (mevalp (car l)))
    (cond ((eq x t) (return t))
	  ((not (member x '(t nil) :test #'eq)) (push x unevaluated)))))

(defmspec mnot (form)
  (setq form (cdr form))
  (let ((x (mevalp (car form))))
    (if (member x '(t nil) :test #'eq)
	(not x)
	`((mnot) ,x))))

;;;Toplevel functions- $askequal, $asksign, and $sign.
;;;Switches- LIMITP If TRUE $ASKSIGN and $SIGN will look for special
;;;		     symbols such as EPSILON, $INF, $MINF and attempt
;;;		     to do the correct thing. In addition calls to
;;;		     $REALPART and $IMAGPART are made to assure that
;;;		     the expression is real.
;;;
;;;		  if NIL $ASKSIGN and $SIGN assume the expression
;;;		     given is real unless it contains an $%I, in which
;;;		     case they call $RECTFORM.

(setq limitp nil)

(defmfun $askequal (a b)
  (setq a (subst-aliases a) b (subst-aliases b))
  (let ((answer (meqp (sratsimp a) (sratsimp b))) ; presumably handles mbags and extended reals.
	(question `((mtext) ,(intl:gettext "Is ") ,a
		    ,(intl:gettext " equal to ") ,b ,(intl:gettext "?"))))
    (cond ((eq answer t) '$yes)
	  ((eq answer nil) '$no)
	  (t
	   (setq answer (retrieve question
                              (if $ask_hide_prompt 'noprint)
                              (list '($equal) a b)))
	   (cond ((member answer '($no |$n| |$N|) :test #'eq)
		  (tdpn (sub b a))
		  '$no)
		 ((member answer '($yes |$y| |$Y|) :test #'eq)
		  (tdzero (sub a b))
		  '$yes)
		 (t  
		  (invalid-answer question answer)
		  (mtell (intl:gettext "Acceptable answers are yes, y, Y, no, n, N. ~%"))
		  ($askequal a b)))))))
	   
(defmfun $asksign (exp)
  (let ((exp (subst-aliases exp)) sign minus odds evens factored)
    (asksign01 (cond (limitp (restorelim exp))
		     ((among '$%i exp) ($rectform exp))
		     (t exp)))))

(defun asksign-p-or-n (e)
 (let ((fact (assume `(($notequal) ,e 0))))
   (unwind-protect ($asksign e)
     (forget fact))))

(defun asksign01 (a)
  (let ((e (sign-prep a)))
    (cond ((eq e '$pnz) '$pnz)
	  ((member (setq e (asksign1 e)) '($pos $neg) :test #'eq) e)
	  (limitp (eps-sign a))
	  (t '$zero))))

;; Return T if %i occurs in X outside of abs(...), whose value is always real.
;; TODO: Generalize this to any REAL-VALUED or declared $REAL function.
(defun %i-outside-abs-p (x)
  (cond ((atom x) (eq x '$%i))
        ((specrepp x) (not (free x '$%i)))
        ((eq (caar x) 'mabs) nil)
        (t (some #'%i-outside-abs-p (cdr x)))))

;; csign returns t if x appears to be complex.
;; Else, it returns the sign.
(defun csign (x)
  (or (%i-outside-abs-p x)
      (let (sign-imag-errp limitp) (catch 'sign-imag-err ($sign x)))))

;;; $csign works like $sign but switches the sign-functions into a complex
;;; mode. In complex mode complex and imaginary expressions give the results
;;; imaginary or complex.

(defmfun $csign (z)
  (let ((*complexsign* t)
        (limitp nil))
    ($sign z)))

(defmfun $sign (x)
  (let ((x (subst-aliases (specrepcheck x)))
	sign minus odds evens factored)
    (sign01 (cond (limitp (restorelim x))
		  (*complexsign*
		   ;; No rectform in Complex mode. Rectform ask unnecessary
		   ;; questions about complex expressions and can not handle
		   ;; imaginary expressions completely. Thus $csign can not
		   ;; handle something like (1+%i)*(1-%i) which is real.
		   ;; After improving rectform, we can change this. (12/2008)
		   (when *debug-compar*
		     (format t "~&$SIGN with ~A~%" x))
		   x)
		  ((not (free x '$%i)) ($rectform x))
		  (t x)))))

(defun sign01 (a)
  (let ((e (sign-prep a)))
    (cond ((eq e '$pnz) '$pnz)
	  (t (setq e (sign1 e))
	     (if (and limitp (eq e '$zero)) (eps-sign a) e)))))

;;; Preparation for asking questions from DEFINT or LIMIT.
(defun sign-prep (x)
  (if limitp
      (destructuring-let (((rpart . ipart) (trisplit x)))
			 (cond ((and (equal (sratsimp ipart) 0)
				     (free rpart '$infinity))
				(setq x (nmr (sratsimp rpart)))
				(if (free x 'prin-inf)
				    x
				    ($limit x 'prin-inf '$inf '$minus)))
			       (t '$pnz)))	       ; Confess ignorance if COMPLEX.
      x))

;; don't ask about internal variables created by gruntz
(defun has-int-symbols (e)
  (cond ((and (symbolp e) (get e 'internal))
	 t)
	((atom e) nil)
	(t (or (has-int-symbols (car e))
	       (has-int-symbols (cdr e))))))

;; The expression that the gensym E from MAKE-NEW-VAR stands for, or NIL.
;; A gensym declared complex or imaginary stands for itself: IRINTE, CONJUGATE
;; and RISPLIT treat it as a complex variable, and so do signs, facts and
;; features. Then the declaration of a gensym made for an expression in it
;; does not depend on the form that its alias simplifies to.
(defun alias-of (e)
  (and (symbolp e) (not (decl-complexp e)) (get e 'alias-expression)))

;; A gensym from MAKE-NEW-VAR has the expression it stands for as its
;; ALIAS-EXPRESSION property. Signs, facts, features and questions involving
;; the gensym are those of the expression, since the entry points of that code
;; replace the gensym by the expression with SUBST-ALIASES, which
;; resimplifies the parts of E that change.
(defun subst-aliases (e)
  (cond ((not *alias-expressions*) e)
        ((alias-of e) (subst-aliases (alias-of e)))
        ((atom e) e)
        (t (recur-apply #'subst-aliases e))))

;; The limit of A as EPS, which is '$ZEROA or '$ZEROB, goes to 0 from direction
;; DIR. limit() rejects '$ZEROA and '$ZEROB as its variable, since they're
;; constants, so use a fresh variable.
(defun infinitesimal-limit (a eps dir)
  (let ((v (gensym)))
    (maxima-substitute eps v ($limit (maxima-substitute v eps a) v 0 dir))))

;;; Do substitutions for special symbols.
(defun nmr (a)
  (unless (free a '$zeroa) (setq a (infinitesimal-limit a '$zeroa '$plus)))
  (unless (free a '$zerob) (setq a (infinitesimal-limit a '$zerob '$minus)))
  (unless (free a 'z**) (setq a ($limit a 'z** 0 '$plus)))
  (unless (free a '*z*) (setq a ($limit a '*z* 0 '$plus)))
  (unless (free a 'epsilon) (setq a ($limit a 'epsilon 0 '$plus)))
  a)  ;;; Give A back.

;;; Get the sign of EPSILON-like terms.  Could be made MUCH hairier.
(defun eps-sign (b)
  (let (temp1 temp2 temp3 free1 free2 free3 limitp)
    ;; unset limitp to prevent infinite recursion
    (cond ((not (free b '$zeroa))
	   (setq temp1 (eps-coef-sign b '$zeroa)))
	  (t (setq free1 t)))
    (cond ((not (free b '$zerob))
	   (setq temp2 (eps-coef-sign b '$zerob)))
	  (t (setq free2 t)))
    (cond ((not (free b 'epsilon))
	   (setq temp3 (eps-coef-sign b 'epsilon)))
	  (t (setq free3 t)))
    (cond ((and free1 free2 free3) '$zero)
	  ((or (not (null temp1)) (not (null temp2)) (not (null temp3)))
	   (cond ((and (null temp1) (null temp2)) temp3)
		 ((and (null temp2) (null temp3)) temp1)
		 ((and (null temp1) (null temp3)) temp2)
		 (t (merror (intl:gettext "asksign: internal error."))))))))

(defun eps-coef-sign (exp epskind)
  (let ((eps-power ($lopow exp epskind)) eps-coef)
    (cond ((and (not (equal eps-power 0))
		(not (equal (setq eps-coef (ratcoeff exp epskind eps-power))
			    0))
		(eq (ask-integer eps-power '$integer) '$yes))
	   (cond ((eq (ask-integer eps-power '$even) '$yes)
		  ($sign eps-coef))
		 ((eq (ask-integer eps-power '$odd) '$yes)
		  (setq eps-coef ($sign eps-coef))
		  (cond ((or (and (eq eps-coef '$pos)
				  (or (eq epskind 'epsilon)
				      (eq epskind '$zeroa)))
			     (and (eq eps-coef '$neg)
				  (or (alike1 epskind (mul2* -1 'epsilon))
				      (eq epskind '$zerob))))
			 '$pos)
			(t '$neg)))
		 (t (merror (intl:gettext "sign or asksign: insufficient information.")))))
	  (t (let ((deriv (sdiff exp epskind)) deriv-sign)
	       (cond ((not (eq (setq deriv-sign ($sign deriv)) '$zero))
		      (total-sign epskind deriv-sign))
		     ((not
		       (eq (let ((deriv (sdiff deriv epskind)))
			     (setq deriv-sign ($sign deriv)))
			   '$zero))
		      deriv-sign)
		     (t (merror (intl:gettext "sign or asksign: insufficient data.")))))))))

;;; The above code does a partial Taylor series analysis of something
;;; that isn't a polynomial.

(defun total-sign (epskind factor-sign)
  (cond ((or (eq epskind '$zeroa) (eq epskind 'epsilon))
	 (cond ((eq factor-sign '$pos) '$pos)
	       ((eq factor-sign '$neg) '$neg)
	       ((eq factor-sign '$zero) '$zero)))
	((eq epskind '$zerob)
	 (cond ((eq factor-sign '$pos) '$neg)
	       ((eq factor-sign '$neg) '$pos)
	       ((eq factor-sign '$zero) '$zero)))))

(defun asksign (x)
  (setq x ($asksign x))
  (cond ((eq '$pos x) '$positive)
	((eq '$neg x) '$negative)
	((eq '$pnz x) '$pnz)	 ;COMPLEX expression encountered here.
	(t '$zero)))

;; The sign of E that an earlier answer of the user about X implies, where E
;; is a nonzero rational multiple of X, or NIL. A question takes its form from
;; the order of the variables in VARLIST, so a question about the same
;; quantity can come in another form, as c*(c*d-e) after c*(e-c*d).
(defun local-sign-of-multiple (e)
  ;; The simplifier may call SIGN, which sets these, and RAT would report
  ;; each float it replaces.
  (let (sign minus odds evens factored varlist genvar ($ratprint nil))
    (dolist (l *local-signs*)
      ;; The quotient fails where X is zero but not simplified to it, as a
      ;; discriminant can be.
      (let ((r (ignore-rat-err (sratsimp (div e (car l))))))
        (when (and (mnump r) (not (zerop1 r)))
          (return (if (mminusp r)
                    (flip (cdr l))
                    (cdr l))))))))

;; When asksign is called on an expression that involves a symbol with the
;; internal property and Maxima's sign function can only determine that the
;; sign is pnz, nz, or similar, asksign1 returns '$pnz. This causes asksign01,
;; and ultimately $asksign, to return zero. Lesson: be circumspect about calling
;; asksign on an expression that might involve a symbol with the internal property.
(defun asksign1 ($askexp)
  (let ($radexpand)
    (sign1 $askexp))
  (cond
    ((member sign '($pos $neg $zero $imaginary) :test #'eq) sign)
    ((has-int-symbols $askexp) '$pnz)
    (t
     (let ((domain sign) (squared nil))
       (cond
         ((null odds)
          (setq $askexp (lmul evens)
                domain '$znz
                squared t))
         (t
          (if minus (setq sign (flip sign) domain (flip domain)))
          (setq $askexp
                (lmul (nconc odds (mapcar #'(lambda (l) (power l 2)) evens))))))
       (setq sign (or (cdr (assol $askexp *local-signs*))
                      (local-sign-of-multiple $askexp)))
       (ensure-sign $askexp domain squared)))))

(defun match-sign (sgn domain expression squared)
  "If SGN makes sense for DOMAIN store the result (see ENSURE-SIGN) and return
it. Otherwise, return NIL. If SQUARED is true, we are actually looking for the
sign of the square, so any negative results are converted to positive."
  ;; The entries in BEHAVIOUR are of the form
  ;;   (MATCH DOMAINS REGISTRAR SIGN SIGN-SQ)
  ;;
  ;; The algorithm goes as follows:
  ;;
  ;; Look for SGN in MATCH. If found, use REGISTRAR to store SIGN for the
  ;; expression and then return SIGN if SQUARED is false or SIGN-SQ if it is
  ;; true.
  (let* ((behaviour
          '((($pos |$P| |$p| $positive) (nil $znz $pz $pn $pnz) tdpos $pos $pos)
            (($neg |$N| |$n| $negative) (nil $znz $nz $pn $pnz) tdneg $neg $pos)
            (($zero |$Z| |$z| 0 0.0) (nil $znz $pz $nz $pnz) tdzero $zero $zero)
            (($pn $nonzero $nz $nonz $non0) ($znz) tdpn $pn $pos)))
         (hit (find-if (lambda (bh)
                         (and (member sgn (first bh) :test #'equal)
                              (member domain (second bh) :test #'eq)))
                       behaviour)))
    (when hit
      (let ((registrar (third hit))
            (found-sign (if squared (fifth hit) (fourth hit))))
        (funcall registrar expression)
        (setq sign
              (if minus (flip found-sign) found-sign))))))

(defun ensure-sign (expr &optional domain squared)
  "Try to determine the sign of EXPR. If DOMAIN is not one of the special values
described below, we try to tell whether EXPR is positive, negative or zero. It
can be more specialised ($pz => positive or zero; $nz => negative or zero; $pn
=> positive or negative; $znz => zero or nonzero).

If SQUARED is true, then we're actually interested in the sign of EXPR^2. As
such, a nonzero sign should be regarded as positive.

When calling ENSURE-SIGN, set the special variable SIGN to the best current
guess for the sign of EXPR. The function returns the sign, calls one of (TDPOS
TDNEG TDZERO TDPN) to store it, and also sets SIGN."
  (let ((question (list '(mtext)
                        "Is " expr
                        (or (second
                             (assoc domain
                                    '(($znz " zero or nonzero?")
                                      ($pz  " positive or zero?")
                                      ($nz  " negative or zero?")
                                      ($pn  " positive or negative?"))))
                            " positive, negative or zero?")))
        (subject (list (if (eq domain '$znz) '($zero) '($sign)) expr))
        (asked nil))
    (loop
       (let ((new-sign (match-sign sign domain expr squared)))
         (when new-sign (return new-sign)))
       (when asked
         (invalid-answer question sign))
       (setf sign (retrieve question (if $ask_hide_prompt 'noprint) subject)
             asked t))))

;; During one evaluation phase asksign writes answers from the user into the
;; global context '$initial. These facts are removed by clearsign after
;; finishing the evaluation phase. clearsign is called from the top-level
;; evaluation function meval*. The facts which have to be removed are stored
;; in the global variable *local-signs*.

(defun clearsign ()
  (let ((context '$initial))
    (dolist (cons-pair *local-signs*)
      (destructuring-bind (x . sgn) cons-pair
        (cond
          ((eq '$pos sgn) (daddgr nil x))
          ((eq '$neg sgn) (daddgr nil (neg x)))
          ((eq '$zero sgn) (daddeq nil x))
          ((eq '$pn sgn) (daddnq nil x))
          ((eq '$pz sgn) (daddgq nil x))
          ((eq '$nz sgn) (daddgq nil (neg x))))))
    (setf *local-signs* nil)))

(setf (get '$und 'sysconst) t)
(setf (get '$ind 'sysconst) t)
(setf (get '$zeroa 'sysconst) t)
(setf (get '$zerob 'sysconst) t)

;; There have been some conversations about NaN on the list, but
;; the issue hasn't been settled.

(defvar indefinites `($und $ind))

;; Other than sums, products, and lambda forms, meqp knows nothing
;; about dummy variables. Because of the way niceindices chooses names
;; for the sum indices, it's necessary to locally assign a new value to
;; niceindicespref.

(defun meqp-by-csign (z a b)
 ;; $NICEINDICES completely rebuilds the expression and canonicalizes
 ;; the dummy variables of sums and products. Only pay that price when
 ;; our expression actually contains a sum or product.
 (when (amongl '(%sum %product) z)
  (let (($niceindicespref `((mlist) ,(gensym) ,(gensym) ,(gensym))))
    (setq z ($niceindices z))))
 (progn
    (setq z (if ($constantp z) ($rectform z) (sratsimp z)))
    (let ((sgn ($csign z))
          (dunno `(($equal) ,a ,b)))
      (cond ((eq '$zero sgn) t)
            ((memq sgn '($pos $neg $pn)) nil)

            ;; previously checked also for (linearp z '$%i))
            ((memq sgn '($complex $imaginary))
             ;; We call trisplit here, which goes back to general evaluation and
             ;; could cause an infinite recursion. To make sure that doesn't
             ;; happen, use the with-safe-recursion macro.
             (handler-case
                 (with-safe-recursion meqp-by-csign z
                   (let* ((ri-parts (trisplit z))
                          ;; No need to call $CSIGN again on realpart(Z) if
                          ;; that's just Z, because we already know that it's
                          ;; not '$ZERO from the call above.
                          (rsgn (unless (alike1 (car ri-parts) z)
                                  ($csign (car ri-parts))))
                          (isgn (if (zerop1 (cdr ri-parts))
                                  '$zero ($csign (cdr ri-parts)))))
                     (cond ((and (eq '$zero rsgn)
                                 (eq '$zero isgn)) t)

                           ((or (memq rsgn '($neg $pos $pn))
                                (memq isgn '($neg $pos $pn))) nil)

                           (t dunno))))
               (unsafe-recursion () dunno)))

            (t dunno)))))

;; For each fact of the form equal(a,b) in the active context, do e : ratsubst(b,a,e).

(defun equal-facts-simp (e)
  (let ((f (margs ($facts))))
    (dolist (fi f e)
      (if (op-equalp fi '$equal)
	  (setq e ($ratsubst (nth 2 fi) (nth 1 fi) e))))))

(defun maxima-declared-arrayp (x)
  (and
   (symbolp x)
   (mget x 'array)
   (get (mget x 'array) 'array)))

(defun maxima-undeclared-arrayp (x)
  (and
   (symbolp x)
   (mget x 'hashar)
   (get (mget x 'hashar) 'array)))

;; A helper for MEQP. It must not call MEQP by itself!
(defun provably-nonzero-p (e)
  (cond
    ((mnump e)
     (not (zerop1 e)))
    ((mtimesp e)
     (every #'provably-nonzero-p (cdr e)))
    ((mexptp e)
     (and (free-infp e)
          (or (and (mnump (third e)) (mnegp (third e)))
          (eq t (mnqp (second e) 0)))))))

(defun meqp (a b &optional (csign t))
  ;; Check for some particular types before falling into the general case.
  ;; With CSIGN = NIL, the final $CSIGN test is made only if SRATSIMP and
  ;; EQUAL-FACTS-SIMP rewrite A - B. This can be used in cases where other
  ;; code has already tried to determine the sign, but couldn't decide equality.
  (cond ((stringp a)
	 (and (stringp b) (equal a b)))
	((stringp b) nil)
	((arrayp a)
	 (and (arrayp b) (array-meqp a b)))
	((arrayp b) nil)
	((maxima-declared-arrayp a)
	 (and (maxima-declared-arrayp b) (maxima-declared-array-meqp a b)))
	((maxima-declared-arrayp b) nil)
	((maxima-undeclared-arrayp a)
	 (and (maxima-undeclared-arrayp b) (maxima-undeclared-array-meqp a b)))
	((maxima-undeclared-arrayp b) nil)
	(t
	 ;; Bind the SIGN specials: DCOMPARE sets them, and MEQP is called from
	 ;; inside sign computations that must keep their own.
	 (let ((z) sign minus odds evens)
	   (setq a (specrepcheck a))
	   (setq b (specrepcheck b))
	   (cond ((or (like a b)) (not (member a indefinites)))
		 ((or (member a indefinites) (member b indefinites)
		      (member a *infinities*) (member b *infinities*)) nil)
		 ((and (symbolp a) (or (eq t a) (eq nil a) (get a 'sysconst))
		       (symbolp b) (or (eq t b) (eq nil b) (get b 'sysconst))) nil)
		 ((or (mbagp a) (mrelationp a) (mbagp b) (mrelationp b))
		  (cond ((and (or (and (mbagp a) (mbagp b)) (and (mrelationp a) (mrelationp b)))
			      (eq (mop a) (mop b)) (= (length (margs a)) (length (margs b))))
			 (setq z (list-meqp (margs a) (margs b)))
			 (if (or (eq z t) (eq z nil)) z `(($equal) ,a ,b)))
			(t nil)))
		 ((and (op-equalp a 'lambda) (op-equalp b 'lambda)) (lambda-meqp a b))
		 (($setp a) (set-meqp a b))
		 ;; 0 isn't in the range of an exponential function, and a power
		 ;; with a negative exponent is undefined at a zero base, not zero.
		 ((or (and (zerop1 b) (provably-nonzero-p a))
		      (and (zerop1 a) (provably-nonzero-p b)))
		  nil)

		;; Two numbers: Answer arithmetically. Not merely a shortcut - ZEROP1 of the
		;; simplified difference uses float contagion, so equal(0.1, 1/10) is true,
		;; whereas the database compares exactly via RGRP and would call them different.
		;; Also keeps DCOMPARE from clobbering ODDS/EVENS/MINUS, since MEQP is reached
		;; from inside sign computations.
		 ((and (mnump a) (mnump b)) (zerop1 (sub a b)))

		 ;; lookup in assumption database
		 ((and (dcompare a b) (eq '$zero sign)))	; dcompare sets sign
		 ((memq sign '($pos $neg $pn)) nil)

		 ;; if database lookup failed, apply all equality facts
		 (t (let* ((d (sub a b))
			   (z (equal-facts-simp (sratsimp d))))
		      (if (or csign (not (alike1 z d)))
			  (meqp-by-csign z a b)
			  `(($equal) ,a ,b)))))))))

;; Two arrays are equal (according to MEQP)
;; if (1) they have the same dimensions,
;; and (2) their elements are MEQP.

(defun array-meqp (p q)
  (and
   (equal (array-dimensions p) (array-dimensions q))
   (progn
     (dotimes (i (array-total-size p))
       (let ((z (let ($ratprint)
		  (declare (special $ratprint))
		  (meqp (row-major-aref p i) (row-major-aref q i)))))
	 (cond ((eq z nil) (return-from array-meqp nil))
	       ((eq z t))
	       (t (return-from array-meqp `(($equal) ,p ,q))))))
     t)))

(defun maxima-declared-array-meqp (p q)
  (array-meqp (get (mget p 'array) 'array) (get (mget q 'array) 'array)))

(defun maxima-undeclared-array-meqp (p q)
  (and
   (alike1 (mfuncall '$arrayinfo p) (mfuncall '$arrayinfo q))
   (let ($ratprint)
     (declare (special $ratprint))
     (meqp ($listarray p) ($listarray q)))))

(defun list-meqp (p q)
  (let ((z))
    (cond ((or (null p) (null q)) (and (null p) (null q)))
	  (t
	   (setq z (meqp (car p) (car q)))
	   (cond ((eq z nil) nil)
		 ((or (eq z '$unknown) (op-equalp z '$equal))
		  ;; An unequal pair further on still makes P and Q unequal.
		  (if (null (list-meqp (cdr p) (cdr q))) nil z))
		 (t (list-meqp (cdr p) (cdr q))))))))

(defun lambda-meqp (a b)
  (let ((z))
    (cond ((= (length (second a)) (length (second b)))
	   (let ((x) (n ($length (second a))))
	     (dotimes (i n (push '(mlist) x)) (push (gensym) x))
	     (setq z (meqp (mfuncall '$apply a x) (mfuncall '$apply b x)))
	     (if (or (eq t z) (eq nil z)) z `(($equal) ,a ,b))))
	  (t nil))))

(defun set-meqp (a b)
  (let ((aa (equal-facts-simp a))
	(bb (equal-facts-simp b)))
    (cond ((or (not ($setp bb))
	       (and ($emptyp aa) (not ($emptyp bb)))
	       (and ($emptyp bb) (not ($emptyp aa))))
	   nil)
	  ((and (= (length aa) (length bb))
		(every #'(lambda (p q) (eq t (meqp p q))) (margs aa) (margs bb))) t)
	  ((set-not-eqp (margs aa) (margs bb)) nil)
	  (t `(($equal) ,a ,b)))))

(defun set-not-eqp (a b)
  (catch 'done
    (dolist (ak a)
      (if (every #'(lambda (s) (eq nil (meqp ak s))) b) (throw 'done t)))
    (dolist (bk b)
      (if (every #'(lambda (s) (eq nil (meqp bk s))) a) (throw 'done t)))
    (throw 'done nil)))

;; MGRP-GENERAL applies when sign of A - B (possibly complex) makes sense.

(defun mgrp-general (a b)
  (setq a (sub a b))
  (let ((sgn (csign a)))
    (cond ((eq sgn '$pos) t)
	  ((eq sgn t) nil) ;; csign thinks a - b isn't real
	  ((member sgn '($neg $zero $nz) :test #'eq) nil)
	  (t `((mgreaterp) ,a 0)))))

(defun mgrp (a b)
  (cond
    ((or (stringp a) (stringp b))
     (if (and (stringp a) (stringp b)) (not (null (string< b a)))
       (when $prederror
         (merror (intl:gettext "greater than: arguments are incomparable; found: ~:M, ~:M") a b))))
     (t (mgrp-general a b))))

(defun mlsp (x y)
  (mgrp y x))

;; MGQP-GENERAL applies when sign of A - B (possibly complex) makes sense.

(defun mgqp-general (a b)
  (setq a (sub a b))
  (let ((sgn (csign a)))
    (cond ((member sgn '($pos $zero $pz) :test #'eq) t)
	  ((eq sgn t) nil) ;; csign thinks a - b isn't real
	  ((eq sgn '$neg) nil)
	  (t `((mgeqp) ,a 0)))))

(defun mgqp (a b)
  (cond
    ((or (stringp a) (stringp b))
     (if (and (stringp a) (stringp b)) (not (null (string<= b a)))
       (when $prederror
         (merror (intl:gettext "greater than or equal: arguments are incomparable; found: ~:M, ~:M") a b))))
     (t (mgqp-general a b))))

(defun mnqp (x y &optional (csign t))
  (let ((b (meqp x y csign)))
    (cond ((eq b '$unknown) b)
	  ((or (eq b t) (eq b nil)) (not b))
	  (t `(($notequal) ,x ,y)))))

(defun c-$pn (o e)
  (list '(mnot) (c-$zero o e)))

(defun c-$zero (o e)
  (list '($equal) (lmul (nconc o e)) 0))

(defun c-$pos (o e)
  (cond ((null o) (list '(mnot) (list '($equal) (lmul e) 0)))
	((null e) (list '(mgreaterp) (lmul o) 0))
	(t (setq e (mapcar #'(lambda (l) (power l 2)) e))
	   (list '(mgreaterp) (lmul (nconc o e)) 0))))

(defun c-$pz (o e)
  (cond ((null o) (list '(mnot) (list '($equal) (lmul e) 0)))
	((null e) (list '(mgeqp) (lmul o) 0))
	(t (setq e (mapcar #'(lambda (l) (power l 2)) e))
	   (list '(mgeqp) (lmul (nconc o e)) 0))))

(defun sign* (x)
  (let (sign minus odds evens)
    (sign1 x)))

(defun infsimp* (e)
  (if (or ($mapatom e) (and (free e '$inf) (free e '$minf)))
      e
      (infsimp e)))

;; Like WITH-COMPSPLT, but runs COMPSPLT-EQ instead
(defmacro with-compsplt-eq ((lhs rhs x) &body forms)
  `(multiple-value-bind (,lhs ,rhs) (compsplt-eq ,x)
     ,@forms))

;; Call FORMS with LHS and RHS bound to the splitting of EXPR by COMPSPLT.
(defmacro with-compsplt ((lhs rhs expr) &body forms)
  `(multiple-value-bind (,lhs ,rhs) (compsplt ,expr)
     ,@forms))

(defun sign-float (x)
  "Maxima sign of a double-float x. Returns one of '$zero, '$pos, '$neg, or '$und (for NaN)"
  (cond ((not (= x x)) '$und)   ; NaN check
        ((zerop x) '$zero) ; ignores signed zero
        ((minusp x) '$neg) ; x < 0
        ((plusp x) '$pos)  ; x > 0
        (t (merror "sign-float called on ~M ~%" x))))

(defun sign-complex-float (x)
  (multiple-value-bind (is-complex re im) (complex-number-p x #'floatp)
    (cond
      (is-complex  ;including the pure real case too
       (cond
         ((zerop im) (sign-float re)) ;imaginary part is zero, return sign of real part
         ((and *complexsign* (zerop re)) '$imaginary) ; real part is zero, imaginary part nonzero, return imaginary
         (*complexsign* '$complex) ;input is complex, return complex
         (t (imag-err x)))) ;throw error for sign of complex
      (t nil)))) ;x isn't a float or a complex float, return nil

(defun sign1 (x)
 ;; RISPLIT binds $DOMAIN to '$COMPLEX for its simplifications, but the signs
 ;; asked for there are those of real values, under the domain outside of it.
 (let (($domain (or *risplit-domain* $domain)))
  (setq x (specrepcheck x))
  (setq x (infsimp* x))

  (let ((sgn (sign-complex-float x)))
   (when sgn 
    (setq sign sgn)
     (return-from sign1 sgn))

  (when (and *complexsign* (atom x) (eq x '$infinity))
    ;; In Complex Mode the sign of infinity is complex.
    (when *debug-compar* (format t "~& in sign1 detect $infinity.~%"))
    (return-from sign1 '$complex))
  (if (member x '($und $ind $infinity) :test #'eq)
      (if limitp '$pnz (merror (intl:gettext "sign: sign of ~:M is undefined.") x)))
  (prog (dum exp)
     (setq dum (constp x) exp x)
     (cond ((or (numberp x) (ratnump x)))
	   (*exact-signs*)
	   ((eq dum 'bigfloat)
	    (if (prog2 (setq dum ($bfloat x)) ($bfloatp dum))
		(setq exp dum)))
	   ((eq dum 'float)
	    (if (and (setq dum (numer x)) (numberp dum)) (setq exp dum)))
	   ((and (member dum '(numer symbol) :test #'eq)
		 (prog2 (setq dum (numer x))
		     (or (null dum)
			 (and (numberp dum)
			      (prog2 (setq exp dum)
				  (< (abs dum) 1.0e-6))))))
	    (cond ($signbfloat
		   (and (setq dum ($bfloat x)) ($bfloatp dum) (setq exp dum)))
		  (t (setq sign '$pnz evens nil odds (ncons x) minus nil)
		     (return sign)))))
     (or (and (not (atom x)) (not (mnump x)) (equal x exp)
	      (let (s o e m (*compsplt-for-sign* t))
                (with-compsplt (lhs rhs x)
                  (dcompare lhs rhs)
                  (cond ((member sign '($pos $neg) :test #'eq))
                        ((eq sign '$pnz) nil)
                        (t (setq s sign o odds e evens m minus)
                           (sign x)
                           (if (not (strongp sign s))
                               (if (and (eq sign '$pnz) (eq s '$pn))
                                   (setq sign s)
                                   (setq sign s odds o evens e minus m)))
                           ;; The facts and the form of X can each rule out
                           ;; a different sign, as 0 >= abs(x) and abs(x) >= 0
                           ;; do. Then only the sign they share is left.
                           (let ((meet (weak-sign-meet sign s)))
                             (when meet
                               (setq sign meet odds o evens e minus m)))
                           t)))))
	 (sign exp))
     (return sign)))))

(defun numer (x)
  (let (($numer t) ; currently, no effect on $float, but proposed to
        ($ratprint nil)
        result)
    ;; Catch a Lisp error, if a floating point overflow occurs.
    (setq result (let ((errset nil)) (errset ($float x))))
    (if result (car result) nil)))

(defun constp (x)
  (cond ((floatp x) 'float)
	((numberp x) 'numer)
	((symbolp x) (if (member x '($%pi $%e $%phi $%gamma $%catalan) :test #'eq) 'symbol))
    ((atom x) nil)
	((eq (caar x) 'rat) 'numer)
	((eq (caar x) 'bigfloat) 'bigfloat)
	((specrepp x) (constp (specdisrep x)))
	(t (do ((l (cdr x) (cdr l)) (dum) (ans 'numer))
	       ((null l) ans)
	     (setq dum (constp (car l)))
	     (cond ((eq dum 'float) (return 'float))
		   ((eq dum 'numer))
		   ((eq dum 'bigfloat) (setq ans 'bigfloat))
		   ((eq dum 'symbol)
		    (if (eq ans 'numer) (setq ans 'symbol)))
		   (t (return nil)))))))

(mapcar #'(lambda (s) (putprop (first s) (second s) 'sign-function))
	(list
	 (list 'mtimes 'sign-mtimes)
	 (list 'mplus 'sign-mplus)
	 (list 'mexpt 'sign-mexpt)
	 (list '%log 'sign-log)
	 (list 'mabs 'sign-mabs)
	 (list '$min #'(lambda (x) (sign-minmax (caar x) (cdr x))))
	 (list '$max #'(lambda (x) (sign-minmax (caar x) (cdr x))))
	 (list '%csc 'sign-csc/sec/csch/coth)
     (list '%sec 'sign-csc/sec/csch/coth)
	 (list '%csch 'sign-csc/sec/csch/coth)
	 (list '%coth 'sign-csc/sec/csch/coth)
	 (list '%acos 'sign-asin/acos/atanh)
	 (list '%asin 'sign-asin/acos/atanh)
	 (list '%atan 'sign-atan/asinh)
	 (list '%acot 'sign-acot)
	 (list '%asinh 'sign-atan/asinh)
	 (list '%acosh 'sign-acosh)
	 (list '%atanh 'sign-asin/acos/atanh)
	 (list '%asec 'sign-asec/acsc/asech/acsch/acoth)
	 (list '%acsc 'sign-asec/acsc/asech/acsch/acoth)
	 (list '%acsch 'sign-asec/acsc/asech/acsch/acoth)
	 (list '%asech 'sign-asec/acsc/asech/acsch/acoth)
	 (list '%acoth 'sign-asec/acsc/asech/acsch/acoth)
	 (list '%tan 'sign-tan/cot)
	 (list '%cot 'sign-tan/cot)
	 (list '%signum #'(lambda (x) (sign (cadr x))))
	 (list '%erf #'(lambda (x) (sign (cadr x))))
	 (list '$li #'(lambda (x) 
			(let ((z (first (margs x))) (n (cadadr x)))
			  (if (and (mnump n) (eq t (mgrp z 0)) (eq t (mgrp 1 z))) (sign z) (sign-any x)))))))

;; The REAL-RANGE property of a function that is real for every real
;; argument, and for carg for every argument: The bounds of its values as a
;; list (LO HI), each end NIL for no bound, else (BOUND INCLUSIVE-P), where
;; BOUND is in simplified form and INCLUSIVE-P indicates whether the bound can
;; actually be attained.
;; A bound is not required to be tight, only true. SIGNDIFF-SPECIAL reads it to
;; compare f(x)-c with zero, through SIGN-FROM-RANGE, and SIGN-FROM-SUM-RANGE
;; to bound a sum of such values.
(mapc #'(lambda (s) (putprop (first s) (second s) 'real-range))
  '((%sin ((-1 t) (1 t)))
    (%cos ((-1 t) (1 t)))
    (%signum ((-1 t) (1 t)))
    (%cosh ((1 t) nil))
    (%sech ((0 nil) (1 t)))
    (%erf ((-1 nil) (1 nil)))
    (%erfc ((0 nil) (2 nil)))
    (%tanh ((-1 nil) (1 nil)))
    (%atan ((((mtimes simp) ((rat simp) -1 2) $%pi) nil)
            (((mtimes simp) ((rat simp) 1 2) $%pi) nil)))
    (%atan2 ((((mtimes simp) -1 $%pi) nil) ($%pi t)))
    (%carg ((((mtimes simp) -1 $%pi) nil) ($%pi t)))))

;; The sign of f-C for a function f whose values lie in RANGE, see the
;; REAL-RANGE property, or NIL when the range does not decide it.
(defun sign-from-range (range c)
  (destructuring-bind (lo hi) range
    (or (and lo
             (case (sign* (sub c (car lo)))
               ($neg '$pos)
               (($zero $nz) (if (cadr lo) '$pz '$pos))))
        (and hi
             (case (sign* (sub c (car hi)))
               ($pos '$neg)
               (($zero $pz) (if (cadr hi) '$nz '$neg)))))))

;; The REAL-RANGE of E when E calls a function with that property and the range
;; applies: carg is real for every argument, the others for real arguments.
(defun real-range-of (e)
  (let ((range (and (not (atom e)) (get (caar e) 'real-range))))
    (and range
         (or (eq (caar e) '%carg)
             (every #'(lambda (a) (zerop1 ($imagpart a))) (cdr e)))
         range)))

;; If each term of the sum X is a real constant or a number times a call with
;; a REAL-RANGE, and the bounds these give the sum decide its sign, set SIGN
;; and return T, as SIGNSUM does. Otherwise return NIL.
(defun sign-from-sum-range (x)
  (let ((lo 0) (lo-incl t) (hi 0) (hi-incl t) ranged)
    (dolist (term (cdr x))
      (let* ((k (if (and (mtimesp term) (mnump (cadr term)) (null (cdddr term)))
                  (cadr term)
                  1))
             (range (real-range-of (if (eql k 1) term (caddr term)))))
        (cond (range
               ;; A negative factor swaps the ends of the range.
               (destructuring-bind (tlo thi) (if (mnegp k) (reverse range) range)
                 (setq ranged t
                       lo (and lo tlo (add lo (mul k (car tlo))))
                       lo-incl (and lo-incl (cadr tlo))
                       hi (and hi thi (add hi (mul k (car thi))))
                       hi-incl (and hi-incl (cadr thi)))))
              ((and (constp term)
                    (or (real-arg-p term) (zerop1 ($imagpart term))))
               (setq lo (and lo (add lo term))
                     hi (and hi (add hi term))))
              (t
               (return-from sign-from-sum-range nil)))))
    (let ((s (and ranged (or (and lo (case (sign* lo)
                                       ($pos '$pos)
                                       ($zero (if lo-incl '$pz '$pos))))
                             (and hi (case (sign* hi)
                                       ($neg '$neg)
                                       ($zero (if hi-incl '$nz '$neg))))))))
      (when s
        (setq sign s minus nil odds (list x) evens nil)
        t))))


(defun sign (x)
  (cond ((mnump x) (setq sign (rgrp x 0) minus nil odds nil evens nil))
	((and *complexsign* (symbolp x) (eq x '$%i))
	 ;; In Complex Mode the sign of %i is $imaginary.
	 (setq sign '$imaginary minus nil odds nil evens nil))
	((symbolp x) (if (eq x '$%i) (imag-err x)) (sign-any x))
	((atom x)
	 ;; Numbers and symbols are the only atoms for which sign is defined.
	 ;; If we get this far, any atom triggers an error.
	 (merror (intl:gettext "sign: sign undefined for ~M") x))
	((specrepp x) (sign (specdisrep x)))
	((and (symbolp (caar x)) (get (caar x) 'sign-function))
	 (funcall (get (caar x) 'sign-function) x))
	((and ($subvarp (mop x)) (get (mop (mop x)) 'sign-function))
	 (funcall (get (mop (mop x)) 'sign-function) x))
	(t
	  (let ((kind (kind-any-of (caar x) '($posfun $oddfun))))
		(cond
		  ((eq kind '$posfun) (sign-posfun x))
		  ((eq kind '$oddfun) (sign-oddfun x))
		  (t (sign-any x)))))))

(defun sign-any (x)
 ;; Find out whether X is a symbol or a (subscripted) function that is declared
 ;; complex or imaginary. DECL-COMPLEX-KIND returns the strongest type, and it
 ;; returns NIL for non-symbols.
 (let ((complex-kind (decl-complex-kind (if (atom x)
                                          x
                                          (if (mqapplyp x)
                                            (subfunname x)
                                            (caar x))))))
  (cond ((eq complex-kind '$imaginary)
          ;; A symbol or a (subscripted) function that's declared imaginary.
          (if *complexsign*
            (setq sign '$imaginary minus nil evens nil odds (ncons x))
            ;; In non-complex mode, imaginary -> error.
            (imag-err x)))
        ((and *complexsign* (eq complex-kind '$complex))
          ;; A symbol or a (subscripted) function that's declared complex.
          (setq sign '$complex minus nil evens nil odds (ncons x)))
	(t
	 (dcompare x 0)
	 (cond ((and *complexsign*
		     (member sign '($pnz $pn))
		     (not (atom x))
		     (not (real-call-p x)))
		;; The facts leave open whether the call is real, and nothing
		;; shows that it is.
		(setq sign '$complex minus nil evens nil odds (ncons x)))
	       (t
		(if (and $assume_pos
			 (member sign '($pnz $pz $pn) :test #'eq)
			 (if $assume_pos_pred
			     (let ((*x* x))
			       (declare (special *x*))
			       (is '(($assume_pos_pred) *x*)))
			     (mapatom x)))
		    (setq sign '$pos))
		(setq minus nil evens nil
		      odds (if (not (member sign '($pos $neg $zero) :test #'eq))
			       (ncons x)))))))))

;; While REAL-CALL-P runs, tables of what COMPLEX-MODE-SIGN and REAL-ARG-P
;; have found, keyed by EQ, so that a subexpression shared by the arguments of
;; several calls is looked at once.
(defvar *sign-memo* nil)
(defvar *real-memo* nil)

;; The sign of E in Complex Mode, which tells whether E is real. An error gives
;; $COMPLEX. The sign of a constant comes from its form only, by *EXACT-SIGNS*.
;; A numerical value can have the wrong sign, after cancellation, or be rounded
;; to zero or to a real value, and that would decide whether E is real or in a
;; function's real domain.
(defun complex-mode-sign (e)
  (multiple-value-bind (memo found)
      (if *sign-memo* (gethash e *sign-memo*) (values nil nil))
    (if found
        memo
        (let ((sgn (let ((*complexsign* t) ($errormsg nil)
                         (*exact-signs* t))
                     (or (car (errcatch (sign* e))) '$complex))))
          (when *sign-memo*
            (setf (gethash e *sign-memo*) sgn))
          sgn))))

;; Whether the argument A of a function call is real as far as Complex Mode
;; can tell. An atom that has no sign, such as a string, and und and ind are
;; left to the function. A call that SIGN hands to SIGN-ANY is decided as
;; SIGN-ANY decides it, without the work of taking its sign, and a call of
;; sin or cos as REAL-SIN/COS-P decides it. Any other expression is real if its
;; sign says so.
(defun real-arg-p (a)
  (cond ((atom a)
         (or (not (symbolp a))
             (member a '($und $ind))
             (not (member (complex-mode-sign a) '($complex $imaginary)))))
        ((sign-any-call-p a)
         (multiple-value-bind (memo found)
             (if *real-memo* (gethash a *real-memo*) (values nil nil))
           (if found
               memo
               (let ((real (real-sign-any-call-p a)))
                 (when *real-memo*
                   (setf (gethash a *real-memo*) real))
                 real))))
        ((member (caar a) '(%sin %cos))
         (if *real-memo*
             (real-sin/cos-p a)
             (let ((*sign-memo* (make-hash-table :test 'eq))
                   (*real-memo* (make-hash-table :test 'eq)))
               (real-sin/cos-p a))))
        (t (not (member (complex-mode-sign a) '($complex $imaginary))))))

;; Whether the call A of sin or cos is real in Complex Mode. It is for a real
;; argument, which takes far less work to find than the sign of A, which
;; compares the argument with multiples of %pi. Otherwise the sign decides.
(defun real-sin/cos-p (a)
  (multiple-value-bind (memo found) (gethash a *real-memo*)
    (if found
        memo
        (setf (gethash a *real-memo*)
              (or (real-call-p-1 a)
                  (not (member (complex-mode-sign a)
                               '($complex $imaginary))))))))

;; Whether SIGN takes the sign of the expression X, not an atom, in SIGN-ANY.
(defun sign-any-call-p (x)
  (and (not (mnump x))
       (not (specrepp x))
       (symbolp (caar x))
       (not (get (caar x) 'sign-function))
       (not (and ($subvarp (mop x)) (get (mop (mop x)) 'sign-function)))
       (not (kind-any-of (caar x) '($posfun $oddfun)))))

;; Whether the call X, which SIGN-ANY signs, is real in Complex Mode. A
;; declaration decides first, then REAL-CALL-P, then the facts, as in SIGN-ANY.
;; A numerical value of the call never decides.
(defun real-sign-any-call-p (x)
  (let ((op (if (mqapplyp x) (subfunname x) (caar x))))
    (cond ((decl-complex-kind op) nil)
          ((real-call-p-1 x) t)
          (t (member (dcomp x 0) '($pos $neg $zero $pz $nz))))))

(defun pos-arg-p (a)
  (eq (complex-mode-sign a) '$pos))

(defun nonneg-arg-p (a)
  (member (complex-mode-sign a) '($pos $pz $zero)))

(defun pos-integer-arg-p (a)
  (and (maxima-integerp a) (pos-arg-p a)))

;; Whether the call X of a function, or of a subscripted function, is real as
;; far as Maxima can tell. A function declared real, or with the REAL-VALUED
;; property, is real for every argument, one declared complex for none, and
;; one with the REAL-VALUED-TEST property where its test says so, for a call
;; that is not subscripted. Any other function is taken to be real for real
;; arguments, as undeclared functions are, but not for others. A subscripted
;; variable is real. A call that binds a variable, such as
;; 'integrate(f(x), x, a, b), is decided by REAL-DUMMY-CALL-P. CSIGN,
;; RECTFORM and CONJUGATE all decide by this. The outermost call binds
;; *SIGN-MEMO* and *REAL-MEMO*.
(defun real-call-p (x)
  (if *sign-memo*
      (real-call-p-1 x)
      (let ((*sign-memo* (make-hash-table :test 'eq))
            (*real-memo* (make-hash-table :test 'eq)))
        (real-call-p-1 x))))

(defun real-call-p-1 (x)
  (let* ((subfunp (mqapplyp x))
         (op (if subfunp (subfunname x) (caar x)))
         (test (and (not subfunp) (safe-get op 'real-valued-test))))
    (cond ((or ($subvarp x)
               (safe-get op 'real-valued)
               (and (symbolp op) (decl-realp op)))
           t)
          ((and (symbolp op) (decl-complexp op))
           nil)
          ((member op dummy-variable-operators)
           (real-dummy-call-p x))
          (test (funcall test x))
          (t (every #'real-arg-p
                    (if subfunp
                        (append (subfunsubs x) (subfunargs x))
                        (cdr x)))))))

;; Whether the call X of an operator that binds a variable, such as
;; 'integrate(f(x), x, a, b) or 'at(f(x), x = a), is real: whether its
;; arguments are real for any value the variable takes. Facts about a variable
;; of the same name say nothing about those values, so the test takes the body
;; with the variable replaced by a new one and leaves out the places that name
;; it. The other arguments, such as the limits, must be real, and then the
;; variable is real, and an integer in a sum or product from an integer, as
;; APPARENTLY-INTEGER finds it. An indefinite integral binds no variable.
(defun real-dummy-call-p (x)
  (let ((op (caar x))
        (args (cdr x)))
    (cond ((and (eq op '%integrate) (null (cddr args)))
           (every #'real-arg-p args))
          ((eq op '%at)
           (let* ((eqs (if ($listp (cadr args)) (cdadr args) (list (cadr args))))
                  (vars (mapcar #'(lambda (e) (and (mequalp e) (cadr e))) eqs))
                  (body (car args)))
             (and (every #'(lambda (v) (and v (symbolp v))) vars)
                  (every #'real-arg-p (mapcar #'caddr eqs))
                  (progn
                    (dolist (v vars)
                      (setq body (maxima-substitute (gensym) v body)))
                    (real-arg-p body)))))
          (t
           (and (symbolp (cadr args))
                (not (get (cadr args) 'sysconst))
                (every #'real-arg-p (cddr args))
                (call-with-bound-variable
                 #'real-arg-p (car args) (cadr args)
                 (and (member op '(%sum %product))
                      (apparently-integer (caddr args)))))))))

;; FN of BODY, in which the symbol V is bound and takes real values, integer
;; ones if INTEGERP. Facts about a variable of the same name say nothing about
;; the values V takes, so FN gets BODY with V replaced by a new variable of the
;; same name, in a context of its own, which has no facts but that one, and V
;; goes back into the result without simplification, which would apply them
;; again.
(defun call-with-bound-variable (fn body v &optional integerp)
  (let ((g (make-symbol (symbol-name v))))
    (subst v g
           (with-new-context (context)
             (when integerp
               (mkind g '$integer))
             (funcall fn (maxima-substitute g v body))))))

;; FN of BODY as CALL-WITH-BOUND-VARIABLE finds it, for a result that goes back
;; into an expression, or NIL. Simplifying the expression later sees V again,
;; with whatever facts, declarations and properties it has, and could undo
;; what the new variable gave. So there is a result only for a variable V that
;; can be bound and has no properties, and that no fact mentions.
(defun bound-result (fn body v integerp)
  (and (symbolp v)
       v
       (not (get v 'sysconst))
       (null (get v 'mprops))
       (not (fact-mentions-p v))
       (call-with-bound-variable fn body v integerp)))

;; Whether the fact database has a fact about the symbol V, or about an
;; expression in which V occurs, in any context.
(defun fact-mentions-p (v)
  (or (get v 'data)
      (some #'(lambda (node) (not (freeof v (car node)))) dobjects)))

;; The REAL-VALUED-TEST property of a function that is real for some real
;; arguments but not for all: a function of the call that returns T when the
;; arguments lie where the function is known to be real, apart from poles and
;; other points where it is undefined, else NIL. It says nothing about the
;; sign. REAL-CALL-P and SIMP-CONJUGATE read it.
;; A function whose real domain has no simple test is declared complex
;; instead, among the kind declarations at the end of this file.
(defun real-if-last-arg-nonneg (e)
  (nonneg-arg-p (car (last e))))

(defun real-bessel-j-or-i (e)
  (destructuring-bind (n z) (cdr e)
    (and (real-arg-p n)
         (or (nonneg-arg-p z)
             (and (maxima-integerp n) (real-arg-p z))))))

(defun real-bessel-y-or-k (e)
  (destructuring-bind (n z) (cdr e)
    (and (real-arg-p n) (nonneg-arg-p z))))

(defun real-gamma-incomplete (e)
  (destructuring-bind (a &rest zs) (cdr e)
    (and (real-arg-p a)
         (every #'real-arg-p zs)
         (or (pos-integer-arg-p a) (every #'nonneg-arg-p zs)))))

;; Whether 1 - K*sin(t)^2, under the integral of an elliptic integral with
;; amplitude PHI, stays nonnegative for t from 0 to PHI because |PHI| <= %pi/2
;; and K*sin(PHI)^2 <= 1.
(defun sin-squared-bounded-p (k phi)
  (and (nonneg-arg-p (sub (div '$%pi 2) (take '(mabs) phi)))
       (nonneg-arg-p (sub 1 (mul k (power (take '(%sin) phi) 2))))))

;; beta_incomplete(a, b, z) is real for real a and b and z in [0, 1], below 0
;; when a is a positive integer, and above 1 when b is one.
(defun real-beta-incomplete (e)
  (destructuring-bind (a b &rest zs) (cdr e)
    (and (real-arg-p a)
         (real-arg-p b)
         (every #'real-arg-p zs)
         (or (pos-integer-arg-p a) (every #'nonneg-arg-p zs))
         (or (pos-integer-arg-p b)
             (every #'(lambda (z) (nonneg-arg-p (sub 1 z))) zs)))))

(mapc #'(lambda (s) (putprop (first s) (second s) 'real-valued-test))
  (list
   (list '%expintegral_e1 'real-if-last-arg-nonneg)
   (list '%expintegral_e
         #'(lambda (e) (and (real-arg-p (cadr e)) (nonneg-arg-p (caddr e)))))
   (list '%expintegral_li 'real-if-last-arg-nonneg)
   (list '%expintegral_ci 'real-if-last-arg-nonneg)
   (list '%expintegral_chi 'real-if-last-arg-nonneg)
   (list '%log_gamma 'real-if-last-arg-nonneg)
   (list '%plog 'real-if-last-arg-nonneg)
   (list '%bessel_j 'real-bessel-j-or-i)
   (list '%bessel_i 'real-bessel-j-or-i)
   (list '%struve_h 'real-bessel-j-or-i)
   (list '%struve_l 'real-bessel-j-or-i)
   (list '%bessel_y 'real-bessel-y-or-k)
   (list '%bessel_k 'real-bessel-y-or-k)
   (list '%gamma_incomplete 'real-gamma-incomplete)
   (list '%gamma_incomplete_lower 'real-gamma-incomplete)
   (list '%gamma_incomplete_regularized 'real-gamma-incomplete)
   (list '%gamma_incomplete_generalized 'real-gamma-incomplete)
   (list '%beta_incomplete 'real-beta-incomplete)
   (list '%beta_incomplete_regularized 'real-beta-incomplete)
   (list '%beta_incomplete_generalized 'real-beta-incomplete)
   (list '%inverse_erf
         #'(lambda (e) (and (pos-arg-p (add 1 (cadr e)))
                            (pos-arg-p (sub 1 (cadr e))))))
   (list '%inverse_erfc
         #'(lambda (e) (and (pos-arg-p (cadr e))
                            (pos-arg-p (sub 2 (cadr e))))))
   (list '%elliptic_kc #'(lambda (e) (pos-arg-p (sub 1 (cadr e)))))
   (list '%elliptic_ec #'(lambda (e) (nonneg-arg-p (sub 1 (cadr e)))))
   (list '%elliptic_f
         #'(lambda (e) (destructuring-bind (phi m) (cdr e)
                         (and (real-arg-p phi)
                              (or (pos-arg-p (sub 1 m))
                                  (sin-squared-bounded-p m phi))))))
   (list '%elliptic_e
         #'(lambda (e) (destructuring-bind (phi m) (cdr e)
                         (and (real-arg-p phi)
                              (or (nonneg-arg-p (sub 1 m))
                                  (sin-squared-bounded-p m phi))))))
   (list '%elliptic_pi
         #'(lambda (e) (destructuring-bind (n phi m) (cdr e)
                         (and (real-arg-p phi)
                              (or (pos-arg-p (sub 1 n))
                                  (sin-squared-bounded-p n phi))
                              (or (pos-arg-p (sub 1 m))
                                  (sin-squared-bounded-p m phi))))))
   (list '%jacobi_theta
         #'(lambda (e) (destructuring-bind (j z q) (cdr e)
                         (and (real-arg-p j)
                              (real-arg-p z)
                              (real-arg-p q)
                              (or (member j '(3 4)) (nonneg-arg-p q))))))
   ;; Below zero, the last argument of carlson_rc and carlson_rj gives the
   ;; Cauchy principal value, which is real.
   (list '%carlson_rc
         #'(lambda (e) (and (nonneg-arg-p (cadr e)) (real-arg-p (caddr e)))))
   (list '%carlson_rf #'(lambda (e) (every #'nonneg-arg-p (cdr e))))
   (list '%carlson_rd #'(lambda (e) (every #'nonneg-arg-p (cdr e))))
   (list '%carlson_rj
         #'(lambda (e) (and (every #'nonneg-arg-p (butlast (cdr e)))
                            (real-arg-p (car (last e))))))))

(defun sign-mtimes (x)
  ;; IM holds an imaginary factor not yet paired with another one.
  (do ((whole x) (x (cdr x)) (s '$pos) (m) (o) (e) (im))
      ((null x)
       (if (or (eq s '$complex) im)
         (setq sign (if (eq s '$complex) '$complex '$imaginary)
               minus nil evens nil odds (ncons whole))
         (sign-mtimes-finish s m o e)))
    (sign1 (car x))
    (cond ((eq sign '$zero) (return t))
	  ((and *complexsign* (eq sign '$complex))
	   ;; Found a complex factor.  We don't return immediately
	   ;; because another factor could be zero.
	   (setq s '$complex))
	  ((and *complexsign* (eq s '$complex))) ; continue the loop
	  ((and *complexsign* (eq sign '$imaginary))
	   (cond (im
		  ;; imaginary*imaginary is real, but $IMAGINARY says nothing
		  ;; about the sign of the imaginary parts, so the sign of
		  ;; their product is unknown. Keep the product in O, so that
		  ;; SIGN-MTIMES-FINISH does not take the rest for a square.
		  (setq o (cons (mul im (car x)) o) s '$pnz im nil))
		 (t (setq im (car x)))))
	  ((eq sign '$pos))
	  ((eq sign '$neg) (setq s (flip s) m (not m)))
	  ((prog2 (setq m (not (eq m minus)) o (nconc odds o) e (nconc evens e))
	       nil))
	  ((eq s sign) (when (eq s '$nz) (setq s '$pz)))
	  ((eq s '$pos) (setq s sign))
	  ((eq s '$neg) (setq s (flip sign)))
	  ((or (and (eq s '$pz) (eq sign '$nz))
	       (and (eq s '$nz) (eq sign '$pz)))
	   (setq s '$nz))
	  (t (setq s '$pnz)))
    (setq x (cdr x))))

;; Store the sign of a product, from the accumulators of SIGN-MTIMES.
;; Two ALIKE1 members of O, the factors of unknown sign, combine to a square and
;; belong in E, so do a member and its negative, with the sign flipped.
;; With nothing left in O, the product is a square times a known sign, which
;; makes x*atan(x) >= 0, and (a-b)*(atan(a)-atan(b)) as well, since both factors
;; leave a-b in O. ASKSIGN then asks whether the paired factor is zero.
(defun sign-mtimes-finish (s m o e)
  (when (member s '($pnz $pz $nz $pn))
    (let ((rest nil))
      (loop while o do
        (let ((a (pop o)))
          (cond ((member a o :test #'alike1)
                 (setq o (remove a o :test #'alike1 :count 1))
                 (push a e))
                ((member a o :test #'(lambda (u w) (alike1 (neg u) w)))
                 (setq o (remove (neg a) o :test #'alike1 :count 1)
                       m (not m))
                 (push a e))
                (t (push a rest)))))
      (setq o (nreverse rest))
      (when (and (null o) e)
        (let ((base (if (eq s '$pn) '$pos '$pz)))
          (setq s (if m (flip base) base))))))
  (setq sign s minus m odds o evens e))

(defun sign-mplus (x &aux s o e m)
  (cond ((signdiff x))
	((prog2 (setq s sign e evens o odds m minus) nil))
	((signsum x))
	((sign-from-sum-range x))
	((prog2 (cond ((strongp s sign))
		      (t (setq s sign e evens o odds m minus)))
	     nil))
	((and (not factored) (signfactor x)))
	((strongp sign s))
	(t (setq sign s evens e odds o minus m))))

;; Whether SIGNDIFF may compare the values in L as real numbers. Where
;; COMPLEX-MODE-SIGN decides whether something is real, they must be known to
;; be real: log(x) - log(2) has the sign of x - 2 only where log(x) is real,
;; and abs(z) - z is not real for z = %i.
(defun signdiff-real-p (&rest l)
  (or (not (and *complexsign* *exact-signs*))
      (every #'real-arg-p l)))

(defun signdiff (x)
  (setq sign '$pnz)
  (let ((swapped nil) (retval))
    (with-compsplt (lhs rhs x)
      (if (and (mplusp lhs) (equal rhs 0) (null (cdddr lhs)))
        (cond ((and (negp (cadr lhs)) (not (negp (caddr lhs))))
                (setq rhs (neg (cadr lhs)) lhs (caddr lhs)))
              ;; The following fixes SourceForge bug #3148
              ;; where sign(a-b) returned pnz and sign(b-a) returned pos.
			  ;; Previously, only the case (-a)+b was handled.
			  ;; Now we also handle a+(-b) by swapping lhs and rhs,
			  ;; setting a flag "swapped", running through the same code and
			  ;; then flipping the answer.
              ((and (negp (caddr lhs)) (not (negp (cadr lhs))))
                (setq rhs (cadr lhs) lhs (neg (caddr lhs)) swapped t))))
      (let (dum)
        (setq retval
          (cond ((or (equal rhs 0) (mplusp lhs)) nil)
                ((and (not (mnump rhs))
                      (member (constp rhs) '(numer symbol) :test #'eq)
                      (not *exact-signs*)
                      (numberp (setq dum (numer rhs)))
                      (prog2 (setq rhs dum) nil)))
                ((mplusp rhs) nil)
                ((and (dcompare lhs rhs) (member sign '($pos $neg $zero) :test #'eq)))
                ((and (not (atom lhs)) (not (atom rhs))
                      (eq (caar lhs) (caar rhs))
                      (kindp (caar lhs) '$increasing)
                      (signdiff-real-p lhs rhs))
                 (sign (sub (cadr lhs) (cadr rhs)))
                 t)
                ((and (not (atom lhs)) (not (atom rhs))
                      (eq (caar lhs) (caar rhs))
                      (kindp (caar lhs) '$decreasing)
                      (signdiff-real-p lhs rhs))
                 (sign (sub (cadr rhs) (cadr lhs)))
                 t)
                ((and (not (atom lhs)) (eq (caar lhs) 'mabs)
                      (alike1 (cadr lhs) rhs)
                      (signdiff-real-p rhs))
                 (setq sign '$pz minus nil odds nil evens nil) t)
                ((signdiff-special lhs rhs))))))
    ;; ODDS, EVENS and MINUS describe the swapped difference, so MINUS flips
    ;; with SIGN.
    (if swapped
      (setq sign (flip sign) minus (not minus)))
    ;; The MABS clause above and SIGNDIFF-SPECIAL blank odds/evens on a weak
    ;; sign, which makes ASKSIGN1 ask about (LMUL NIL) = 1. Restore the whole
    ;; expression so the question (and any enclosing product) refers to X.
    (when (and retval
               (null odds)
               (member sign '($pz $nz $pn $pnz)))
      (setq odds (ncons x) evens nil minus nil))
    retval))

(defvar *in-expt-of-base* nil
  "T inside EXPT-OF-BASE, whose MEQP can recurse into SIGNDIFF-SPECIAL.")

(defvar *root-rewrites* nil
  "The pairs (Q^R . S) for which SIGNDIFF-SPECIAL decides the sign of Q^R - S
  by that of Q - S^(1/R). That can lead back to the same pair, which then must
  not be rewritten again.")

(defun expt-of-base (expr q)
  "If EXPR is a power of base Q (or EXPR = Q, then the exponent is implicitly 1),
  returns the exponent (1 or k). Otherwise returns NIL.
  Equality of EXPR's base and Q or EXPR and Q is checked via MEQP."
  (let ($ratprint (*in-expt-of-base* t))
    (if (mexptp expr)
      (if (eq t (meqp (cadr expr) q))
        (caddr expr))
      (if (eq t (meqp expr q))
        1))))

(defun signdiff-special (xlhs xrhs)
  ;; xlhs may be a constant
  (let ((sgn nil) flip-sign)
    (when (or (and (realp xrhs) (minusp xrhs)
		   (not (atom xlhs)) (eq (sign* xlhs) '$pos))
					; e.g. sign(a^3+%pi-1) where a>0
	      (and (mexptp xlhs)
		   ;; e.g. sign(%e^x-1) where x>0
		   (eq (sign* (caddr xlhs)) '$pos)
		   (or (and
			;; Q^Rpos - S, S<=1, Q>1
			(member (sign* (sub 1 xrhs)) '($pos $zero $pz) :test #'eq)
			(eq (sign* (sub (cadr xlhs) 1)) '$pos))
		       (and (not (eq $domain '$complex))
			;; Qpos ^ Rpos - Spos => Qpos - Spos^(1/Rpos).
			(eq (sign* (cadr xlhs)) '$pos)
			(eq (sign* xrhs) '$pos)
			;; Do NOT apply when Spos is itself a power of Qpos (e.g. S = Q):
			;; The reduction would just toggle the exponent R <-> 1/R and recurse forever.
			;; That same-base case is handled by the exponent-comparison rule further below.
			(not *in-expt-of-base*) ; prevent endless recursion
			(not (expt-of-base xrhs (cadr xlhs)))
			(notany #'(lambda (p)
				    (and (alike1 (car p) xlhs)
					 (alike1 (cdr p) xrhs)))
				*root-rewrites*)
			(eq (let ((*root-rewrites*
				    (acons xlhs xrhs *root-rewrites*)))
			      (sign* (sub (cadr xlhs)
					  (power xrhs (div 1 (caddr xlhs))))))
			    '$pos))))
	      (and (mexptp xlhs) (mexptp xrhs)
		   ;; Q^R - Q^T, Q>1, (R-T) > 0, with real R and T
		   ;; e.g. sign(2^x-2^y) where x>y
		   (alike1 (cadr xlhs) (cadr xrhs))
		   (zerop1 ($imagpart (caddr xlhs)))
		   (zerop1 ($imagpart (caddr xrhs)))
		   (eq (sign* (sub (cadr xlhs) 1)) '$pos)
		   (eq (sign* (sub (caddr xlhs) (caddr xrhs))) '$pos)))
      (setq sgn '$pos))
    
    ;; Swap XLHS and XRHS, if necessary, so that XLHS is the function with a
    ;; known range, or the abs for the clause further below, and remember to
    ;; flip the result.
    (flet ((ranged-p (e)
             (and (not (atom e))
                  (or (get (caar e) 'real-range) (eq (caar e) 'mabs)))))
      (when (and (null sgn) (ranged-p xrhs) (not (ranged-p xlhs)))
        (psetq xlhs xrhs xrhs xlhs flip-sign (not flip-sign))))

    ;; sign(f(x) - c) for a function f whose REAL-RANGE property gives the
    ;; bounds of its values.
    (let ((range (and (null sgn) (real-range-of xlhs))))
      (when range
        (setq sgn (sign-from-range range xrhs))))

    ;; signum takes no value strictly between -1 and 1 but 0, so
    ;; signum(x) - c is nonzero for a c known to lie there and to be nonzero.
    (when (and (null sgn) (not (atom xlhs)) (eq (caar xlhs) '%signum)
               (zerop1 ($imagpart (cadr xlhs)))
               (eq (sign* (add xrhs 1)) '$pos)
               (eq (sign* (sub 1 xrhs)) '$pos)
               (member (sign* xrhs) '($pos $neg $pn)))
      (setq sgn '$pn))
    
    ;; sign(abs(a) - b) = sign_max(sign(a - b), sign(-a - b)) with real a, real b
    (when (and (null sgn)
               (not (atom xlhs))
               (eq (caar xlhs) 'mabs)
               (zerop1 ($imagpart (cadr xlhs)))
               (zerop1 ($imagpart xrhs)))
      (let* ((a (cadr xlhs))
             (b xrhs)
             (s1 (sign* (sub a b)))
             (s2 (sign* (sub (neg a) b)))
             (max-sign (sminmax '$max s1 s2)))
        ;; abs(a) - b >= -b, which the signs of a - b and -a - b need not show:
        ;; for abs(abs(x) - 1) + 1, they are pz and pnz.
        (cond ((eq (sign* (neg b)) '$pos)
               (setq sgn '$pos))
              ((not (eq max-sign '$pnz))
               (setq sgn max-sign)))))
    
    ;; For the following test, swap XLHS and XRHS, if necessary, so that XRHS is
    ;; the number, e.g. x^2 - 3 -> 3 - x^2, and remember to flip the result.
    (when (and (null sgn) (mnump xlhs) (not (mnump xrhs)))
      (psetq xlhs xrhs xrhs xlhs flip-sign (not flip-sign)))
    
    ;; sign(a^pos_int - b) = sign((if evenp(pos_int) then abs(a) else a) - b^(1/pos_int))
    ;; with real a, real b (>= 0 for evenp(pos_int)), and b^(1/pos_int) being the real root
    (when (and (null sgn)
               (mnump xrhs)
               (mexptp xlhs)
               (integerp (caddr xlhs))
               (> (caddr xlhs) 0)
               (or (oddp (caddr xlhs)) (not (mnegp xrhs)))
               (zerop1 ($imagpart (cadr xlhs))))
      (let* ((exponent (caddr xlhs))
             (root (mul (if (mnegp xrhs) -1 1) (power (ftake 'mabs xrhs) (div 1 exponent))))
             (base (cadr xlhs))
             (maybe-abs-base (if (evenp exponent) (ftake 'mabs base) base))
             (diff-sign (sign* (sub maybe-abs-base root))))
        (when (not (eq diff-sign '$pnz))
          (setq sgn diff-sign))))
    
    ;; sign(Q^m - Q^n) for Q > 0 and real m, n, treating a bare base B as B^1.
    ;;     Q > 1 => sign(m - n),
    ;; 0 < Q < 1 => sign(n - m).
    ;; Resolves e.g. sign(x^a - x) = pos for x > 1, a > 1, and always terminates.
    (when (and (null sgn)
               (not *in-expt-of-base*)) ; prevent endless recursion
      (let ((q (cond ((mexptp xlhs) (cadr xlhs))
                     ((mexptp xrhs) (cadr xrhs)))))
        (when q
          ;; Compare Q with 1 first, as each EXPT-OF-BASE costs am expensive MEQP.
          (let ((qcmp (and (eq (sign* q) '$pos) (sign* (sub q 1)))))
            (when (member qcmp '($pos $neg))
              (let ((m (expt-of-base xlhs q))
                    (n (expt-of-base xrhs q)))
                (when (and m n
                           (zerop1 ($imagpart m))
                           (zerop1 ($imagpart n)))
                  (let ((diff-sign (if (eq qcmp '$pos)
                                       (sign* (sub m n))
                                       (sign* (sub n m)))))
                    (unless (eq diff-sign '$pnz)
                      (setq sgn diff-sign))))))))))

    (when (and (null sgn) $useminmax (or (minmaxp xlhs) (minmaxp xrhs)))
      (setq sgn (signdiff-minmax xlhs xrhs)))
    (when sgn (setq sign (if flip-sign (flip sgn) sgn) minus nil odds nil evens nil)
	  t)))

;;; Look for symbols with an assumption a > n or a < -n, where n is a number.
;;; For this case shift the symbol a -> a+n in a summation and multiplication.
;;; This handles cases like a>1 and b>1 gives sign(a+b-2) -> pos.

(defun sign-shift (expr)
  (do ((l (cdr expr) (cdr l))
       (fl nil)
       (acc nil))
      ((null l) (addn acc nil))
    (cond ((symbolp (car l))
           ;; Get the facts related to the symbol (car l)
           ;; Reverse the order to test the newest facts first.
           (setq fl (reverse (cdr (facts1 (car l)))))
           (push (car l) acc)
           (dolist (f fl)
             (cond ((and (eq (caar f) 'mgreaterp)
                         (mnump (caddr f))
                         (eq ($sign (caddr f)) '$pos))
                    ;; The case a > n, where a is a symbol and n a number.
                    ;; Add the number to the list of terms.
                    (return (push (caddr f) acc)))
                   ((and (eq (caar f) 'mgreaterp)
                         (mnump (cadr f))
                         (eq ($sign (cadr f)) '$neg))
                    ;; The case a < -n, where a is a symbol and n a number.
                    ;; Add the number to the list of terms.
                    (return (push (cadr f) acc))))))
          ((mtimesp (car l))
           (let ((acctimes) (flag))
             ;; Go through the factors of the multiplication.
             (dolist (ll (cdar l))
              (let (factor-shifted)
               (cond ((symbolp ll)
                      ;; Get the facts related to the symbol (car l)
                      ;; Reverse the order to test the newest facts first.
                      (setq fl (reverse (cdr (facts1 ll))))
                      (dolist (f fl)
                        (cond ((and (eq (caar f) 'mgreaterp)
                                    (mnump (caddr f))
                                    (eq ($sign (caddr f)) '$pos))
                               ;; The case a > n, where a is a symbol and n a
                               ;; number. Add the number to the list of terms.
                               (setq flag t factor-shifted t)
                               (return (push (add ll (caddr f)) acctimes)))
                              ((and (eq (caar f) 'mgreaterp)
                                    (mnump (cadr f))
                                    (eq ($sign (cadr f)) '$neg))
                               ;; The case a < -n, where a is a symbol and n a
                               ;; number. Add the number to the list of terms.
                               (setq flag t factor-shifted t)
                               (return (push (add ll (cadr f)) acctimes)))))
                        (unless factor-shifted (push ll acctimes)))
                     (t
                      (push ll acctimes)))))
             (if flag
                 ;; If a shift has been done expand the factors.
                 (push ($multthru (muln acctimes nil)) acc)
                 (push (muln acctimes nil) acc))))
          (t
           (push (car l) acc)))))

(defun signsum (x)
 ;; SIGN-SHIFT rewrites X into an expression of the same sign, in which a
 ;; symbol with a numeric bound n (a > n > 0 or a < n < 0) stands for a - n.
 ;; ODDS, which ASKSIGN asks about, must name X itself: ORIG is X with the
 ;; terms found to be zero taken out.
 (let ((orig x))
  (setq x (sign-shift x))
  ;; x might be simplified to a single term in sign-shift.
  (unless (mplusp x) (setq x (cons '(mplus) (list x))))
  (do ((l (cdr x) (cdr l)) (s '$zero))
      ((null l) (setq sign s minus nil odds (list orig) evens nil)
       (if (eq s '$pnz) nil t))
    ;; Call sign1 and not sign, because sign1 handles constant expressions.
    (sign1 (car l))
    (cond ((and *complexsign* (eq sign '$complex))
	   ;; Found a complex expression. The sign is $complex.
	   (setq sign '$complex odds nil evens nil minus nil)
	   (return t))
	  ((and *complexsign* (eq sign '$imaginary))
        ;; Found an imaginary expression.
        ;; If the accumulated sign is $zero, it becomes $imaginary.
        ;; If the accumulated sign is already $imaginary, it remains so.
        ;; Otherwise, if the accumulated sign is anything but $imaginary,
        ;; the sign is $complex.
        (cond
          ((eq s '$zero)
            (setq s '$imaginary))
          ((not (eq s '$imaginary))
            (setq sign '$complex odds nil evens nil minus nil)
	        (return t))))
      ((or (and (eq sign '$zero)
		    (setq orig (sub orig (car l))))
	       (and (eq s sign) (not (eq s '$pn))) ; $PN + $PN = $PNZ
	       (and (eq s '$pos) (eq sign '$pz))
	       (and (eq s '$neg) (eq sign '$nz))))
	  ((or (and (member sign '($pz $pos) :test #'eq) (member s '($zero $pz) :test #'eq))
	       (and (member sign '($nz $neg) :test #'eq) (member s '($zero $nz) :test #'eq))
	       (and (eq sign '$pn) (eq s '$zero)))
	   (setq s sign))
	  ((and *complexsign* (eq s '$imaginary))
	   ;; The current term is a non-zero real, and the accumulated sign is $imaginary,
	   ;; so the total is $complex.
	   (setq sign '$complex odds nil evens nil minus nil)
	   (return t))
	  (t
	   ;; Carry on with an indeterminate total rather than stop here:
	   ;; the terms not yet reached still have to be looked at, one of
	   ;; them may be non-real, and SIGN1 reports that by throwing.
	   (setq s '$pnz))))))

(defun signfactor (x)
  (let (y (factored t))
    (setq y (or (factor-linear-sum x) (factor-if-small x)))
    (cond ((or (mplusp y) (> (conssize y) 50.))
	   (setq sign '$pnz)
	   nil)
	  ;; SIGN returns nothing useful. Return NIL, so that SIGN-MPLUS
	  ;; keeps the stronger of this sign and the one it had before.
	  (t (sign y) nil))))

(defun factor-if-small (x)
  (if (< (conssize x) 51.)
      (let ($ratprint $factor_max_degree_print_warning)
	(declare (special $ratprint)) ; Really necessary? $RATPRINT is in globals.lisp!
	(factor x)) x))

;; For a sum with rational coefficients that is linear in its kernels, as most
;; sums that reach SIGNFACTOR are, FACTOR can only pull out the numeric content
;; and make the coefficient of the last term positive. This does the same much
;; faster. It returns X when that changes nothing, and NIL for any other sum.
;; The product stays unsimplified, as MUL would distribute a content of -1.
(defun factor-linear-sum (x)
  (flet ((linear-kernel-p (e)
           (or (atom e) (not (member (caar e) '(mplus mtimes mexpt))))))
    (let ((g 0) (l 1) c)
      (dolist (term (cdr x))
        (setq c (cond ((mnump term) term)
                      ((linear-kernel-p term) 1)
                      ((and (mtimesp term) (null (cdddr term))
                            (linear-kernel-p (caddr term)))
                       (cadr term))))
        (unless (or (integerp c) (ratnump c))
          (return-from factor-linear-sum nil))
        (setq g (gcd g (num1 c)) l (lcm l (denom1 c))))
      (setq g (div (if (minusp (num1 c)) (- g) g) l))
      (if (eql g 1) x
        `((mtimes) ,g ,(addn (mapcar #'(lambda (e) (div e g)) (cdr x)) t))))))

(defun sign-mexpt (x)
  (let* ((expt (caddr x)) (base1 (cadr x))
	 (sign-expt (sign1 expt)) (sign-base (sign1 base1))
	 (base-odds odds) (base-evens evens)
	 (evod (evod expt))
	 (expt-num expt)
	 even-root)

    ;; With domain : real and an odd denominator, base^(num/denom) has the sign
    ;; of base^num, so use the parity of num (and, below, whether it is an
    ;; integer) instead. An odd num over an even denominator is an even root -
    ;; not real for a negative base, for both settings of domain. Only a base
    ;; that may be negative needs this, and EVOD can be expensive, so don't call
    ;; it otherwise.
    (when (and (null evod)
               (not (mnump expt))
               (member sign-base '($neg $nz $pn $pnz)))
      (multiple-value-bind (num denom) (with-default-quotient-dispflags
                                         (num-denom-split expt))
        (unless (eql denom 1)
          (let ((evod-denom (evod denom)))
            (cond ((and (eq evod-denom '$odd) (not (eq $domain '$complex)))
                   (setq evod (evod num)
                         expt-num num))
                  ((eq evod-denom '$even)
                   (setq even-root (eq (evod num) '$odd))))))))

    ;; The variable sign is now equal to sign-base. This is used below
    ;; in some places to avoid an assignment operation for sign.
    (prog1
    (cond ((and (eq sign-base '$zero)
		(member sign-expt '($zero $neg $nz)))
	   (dbzs-err x))
	  ((eq sign-expt '$zero) (setq sign '$pos))
	  ((eq sign-base '$zero))

	  ((and *complexsign* (or (eq sign-expt '$complex)
				  (eq sign-expt '$imaginary)
				  (eq sign-base '$complex)))
	   ;; Base is complex or exponent is complex or imaginary.
	   ;; The sign is $complex.
	   (when *debug-compar*
	     (format t "~&in SIGN-MEXPT for ~A, sign is complex.~%" x))
	   (setq sign '$complex minus nil evens nil odds (ncons x)))

	  ((and *complexsign*
		(member sign-base '($neg $nz))
		(eq (evod ($expand (mul 2 expt))) '$odd))
	   ;; Base is non-positive and the double of the exponent is odd.
	   ;; Result is imaginary.
	   (when *debug-compar*
	     (format t "~&in SIGN-MEXPT for ~A, sign is $imaginary.~%" x))
	   (setq sign '$imaginary minus nil evens nil odds (ncons x)))

	  ((and *complexsign*
		(eq sign-base '$imaginary))
	   ;; An imaginary base. Look for even or odd exponent.
	   (when *debug-compar*
	     (format t "~&in SIGN-MEXPT for ~A, base is $imaginary.~%" x))
	   (cond
	     ((eq evod '$even)
	      (let ((evod-half (evod ($expand (div expt 2)))))
	        (setq sign (cond ((eq evod-half '$even) '$pz)
	                         ((eq evod-half '$odd) '$nz)
	                         (t '$pnz)))
	        (if (eq sign '$pnz)
	          (setq minus nil odds (ncons x) evens nil)
	          (setq minus (eq sign '$nz) odds nil evens (ncons base1)))))
	     ((eq evod '$odd)
	      ;; base^(2*k+1) = base*(base^2)^k with base^2 < 0.
	      (setq sign '$imaginary
	            minus (eq (evod ($expand (div (sub expt 1) 2))) '$odd)
	            odds (ncons base1)
	            evens nil))
	     (t (setq sign '$complex minus nil evens nil odds (ncons x)))))

	  ((and *complexsign*
		(eq $domain '$complex)
		(ratnump expt)
		(member sign-base '($neg $nz $pn $pnz)))
	   ;; With domain : complex, a base that might be negative raised to a
	   ;; non-integer rational power is on the principal branch, which is
	   ;; never real. With domain : real, Maxima takes the real root
	   ;; instead, as (-8)^(1/3) simplifies to -2, and the clauses below apply.
	   (when *debug-compar*
	     (format t "~&in SIGN-MEXPT for ~A, branch is complex.~%" x))
	   (setq sign '$complex minus nil evens nil odds (ncons x)))

	  ((and *complexsign*
		(not evod)
		(not (ratnump expt))
		(not (member sign-base '($pos $pz $zero))))
	   (when *debug-compar*
	     (format t "~&in SIGN-MEXPT for ~A, base is not $pos, $pz or $zero.~%" x))
	   (setq sign (if (maxima-integerp expt-num) '$pnz '$complex)
		 minus nil evens nil odds (ncons x)))

	  (even-root
	   ;; Real mode (complex mode was handled above): An even root of a
	   ;; negative base is an error; otherwise assume the base is not
	   ;; negative, as the (RATNUMP EXPT) clause does for numbers.
	   (cond ((or (eq sign-base '$neg)
	              (and (eq sign-base '$nz) (eq sign-expt '$neg)))
	          (imag-err x))
	         ((or (eq sign-base '$pn) (eq sign-expt '$neg))
	          (setq sign '$pos))
	         ((eq sign-base '$nz) (setq sign '$zero))
	         (t (setq sign '$pz))))

	  ((eq sign-base '$pos))
	  ((eq evod '$even)
	   (cond ((eq sign-expt '$neg)
		  (setq sign '$pos minus nil evens (ncons base1) odds nil))
		 ((member sign-base '($pn $neg))
		  (setq sign '$pos minus nil
			evens (nconc odds evens)
			odds nil))
		 (t (setq sign '$pz minus nil
			  evens (nconc odds evens)
			  odds nil))))

	  ((and (eq evod '$odd) (member sign-base '($neg $nz)))
	   ;; An odd power (or odd root, see above) of a non-positive base
	   ;; has the sign of the base. A negative exponent rules out zero.
	   (when (and (eq sign-base '$nz)
	              (member sign-expt '($neg $nz)))
	     (setq sign '$neg)))

    ;; (pnz, pos, pz or pn)^(-odd/even) = pos & (pnz, pos, pz or pn)^(odd/even) = pz.
    ;; This makes, for example, sign(1/sqrt(x)) = pos & sign(sqrt(x) = pz.
    ;; In complex mode, a base that may be negative is not real here, so let
    ;; the (RATNUMP EXPT) clause below compute the sign instead.
    ((and (eq sign-expt '$neg) ($ratnump expt) ($evenp ($denom expt))
          (member sign-base '($pnz $pos $pz $pn))
          (or (not *complexsign*)
              (member sign-base '($pos $pz))))
      (setq sign '$pos))
	  ((and (member sign-expt '($neg $nz))
	        (member sign-base '($nz $pz $pnz))
	        ;; Leave rational exponents to the (RATNUMP EXPT) clause, which
	        ;; knows their parity: xnz^(-1/3) is neg, not pn.
	        (not (ratnump expt)))
	   (setq sign (if (eq sign-base '$pz) '$pos '$pn)
		 odds (ncons x) evens nil minus nil))
	  ((member sign-expt '($pz $nz $pnz))
	   (cond ((member sign-base '($neg $nz))
		  (setq odds (ncons x) evens nil minus nil sign (if (eq sign-base '$neg) '$pn '$pnz)))))
	  ((eq sign-expt '$pn)
	   (cond ((eq sign-base '$neg)
		  (setq sign '$pn odds (ncons x) evens nil minus nil))
		 ((eq sign-base '$nz)
		  (setq sign '$pnz odds (ncons x) evens nil minus nil))))
	  ((ratnump expt)
	   (cond ((and (eq $domain '$complex) (eq sign-base '$neg))
			 ;; With domain : complex, a negative base raised to a non-integer
			 ;; rational power is on the principal branch, which is never real.
			 ;; With domain : real, Maxima takes the real root instead,
			 ;; as (-8)^(1/3) simplifies to -2.
			 (imag-err x))
		 ((and (not (eq $domain '$complex)) (mevenp (cadr expt)))
		  (cond ((member sign-base '($pn $neg))
			 (setq sign-base '$pos))
			((member sign-base '($pnz $nz))
			 (setq sign-base '$pz)))
		  (setq evens (nconc odds evens) odds nil minus nil))
		 ((or (eq $domain '$complex) (mevenp (caddr expt)))
		  ;; No real value for a negative base: An even root, or any non-integer
		  ;; power with domain : complex.
		  (cond (*complexsign*
			 (when (not (member sign-base '($pos $pz)))
			   ;; In Complex Mode the sign is $complex.
			   (setq sign-base (setq sign-expt '$complex)
				 minus nil evens nil odds (ncons x))))
			(complexsign
			 ;; The only place the variable complexsign
			 ;; is used. Unfortunately, one routine in
			 ;; to_poly.lisp in /share/to_poly_solve depends on
			 ;; this piece of code. Perhaps we can remove
			 ;; the dependency. (12/2008)
			 (setq sign-base (setq sign-expt '$pnz)))
			((eq sign-base '$neg) (imag-err x))
			((eq sign-base '$pn)
			 (setq sign-base '$pos))
			((eq sign-base '$nz)
			 (setq sign-base '$zero))
			(t (setq sign-base '$pz)))))
	   (cond ((eq sign-expt '$neg)
		  ;; $ZERO here came from $NZ. A negative exponent rules out zero, leaving a
		  ;; negative base: Not real -> error (we're in real mode here).
		  (cond ((eq sign-base '$zero) (imag-err x))
			((eq sign-base '$pz)
			 (setq sign-base '$pos))
			((eq sign-base '$nz)
			 (setq sign-base '$neg))
			((eq sign-base '$pnz)
			 (setq sign-base '$pn)))))
	   (setq sign sign-base))
	  ((member sign-base '($neg $nz))
	   (cond ((eq evod '$odd))
		 (*complexsign*
		  (setq sign '$complex minus nil evens nil odds (ncons x)))
		 ((eq sign-base '$neg)
		  (setq sign '$pn odds (ncons x) evens nil minus nil))
		 (t (setq sign '$pnz odds (ncons x) evens nil minus nil)))))
      ;; A clause that leaves SIGN at SIGN-BASE also leaves ODDS and EVENS
      ;; describing the base. Unless the power is odd, or a rational power
      ;; that the RATNUMP clause has handled, base^expt need not have the
      ;; sign of the base, so let $ASKSIGN ask about X itself.
      (when (and (eq odds base-odds)
                 (eq evens base-evens)
                 (not (eq evod '$odd))
                 (not (ratnump expt))
                 (member sign '($pn $pnz)))
        (setq minus nil evens nil odds (ncons x))))))

;;; Determine the sign of log(expr). This function changes the special variable sign.

(defun sign-log (x)
 (let* ((arg (cadr x))
        (dummy (sign1 arg)) ;; SIGN sets SIGN, MINUS, ODDS, EVENS, describing ARG.
        (arg-sign sign))   ;; Its return value is meaningless.
  (declare (ignore dummy))
  (setq sign
	(cond ((eq sign '$zero) (log0-err x)) ; log(0) is undefined.
          ((member sign '($pos $pz)) ; accept $PZ - we already handled definitely 0
	       ;; log(ARG) has the sign of ARG - 1. Where that sign leaves open
	       ;; whether ARG = 1, ask MEQP, which can decide more cases.
	       (let ((s (csign (sub arg 1))))
		 (if (member s '($pos $neg $zero $pn))
		   s
		   ;; For a weak sign of ARG - 1, the second try in MEQP can possibly be
		   ;; skipped, so pass NIL as the third argument to MEQP in that case.
		   (let ((one (meqp arg 1 (not (member s '($pz $nz $pnz))))))
		     (cond ((eq one t) '$zero) ; log(1) = 0.
			   ((member s '($pz $nz)) s)
			   ((not one) '$pn)
			   (t '$pnz))))))
	      ((and  *complexsign* (eql 1 (cabs arg))) '$imaginary)
	      (*complexsign* '$complex)
	      ((member sign '($pnz $pn)) '$pnz)
	      (t (imag-err x))))
  ;; If SIGN isn't '$POS, '$NEG or '$ZERO, $ASKSIGN will ask for the sign of the
  ;; expression described by MINUS, ODDS and EVENS. Set them to name an
  ;; expression of the same sign as log(ARG). For a nonnegative ARG, that is
  ;; ARG - 1, and the fact stored by $ASKSIGN then is about ARG itself, and not
  ;; only the logarithm. Where ARG may be negative, it has to be log(ARG) itself.
  ;; (It would be nice if $ASKSIGN could store different facts based on what the
  ;; user answers: Answering log(ARG) > 0 could then store ARG > 1.)
  (setq minus nil evens nil
        odds (unless (member sign '($pos $neg $zero))
               (ncons (if (member arg-sign '($pos $pz)) (sub arg 1) x))))))

(defvar *sign-mabs-args* nil
  "The arguments of abs() that SIGN-MABS is testing with MNQP.")

(defun sign-mabs (x)
  (let ((*complexsign* t) arg-sign)
    (sign (cadr x))
    (setq arg-sign sign)
    (cond ((member sign '($pos $zero) :test #'eq))
	  ((member sign '($neg $pn) :test #'eq) (setq sign '$pos))
	  ;; abs(nonzero) > 0. If SIGN found nothing ('$PNZ), pass NIL as the third
	  ;; argument to MNQP, allowing it to skip a redundant second $CSIGN call.
	  ;; MNQP can need the sign of abs() of the same argument again, as when
	  ;; it applies an equal() fact, so do not test it again then.
	  ((and (not (member (cadr x) *sign-mabs-args* :test #'alike1))
		(eq t (let ((*sign-mabs-args* (cons (cadr x) *sign-mabs-args*)))
			(mnqp 0 (cadr x) (not (eq sign '$pnz))))))
	   (setq sign '$pos))
	  ;; A non-real argument leaves no factors in ODDS and EVENS that
	  ;; $ASKSIGN could ask about, so let it ask about abs() itself.
	  ((member arg-sign '($complex $imaginary))
	   (setq sign '$pz minus nil evens (ncons x) odds nil))
	  (t (setq sign '$pz minus nil evens (nconc odds evens) odds nil)))))

(defun sign-asin/acos/atanh (x)
  (cond ((and *complexsign*
              (eq (caar x) '%acos)
              (eq t (mgrp (cadr x) 1))) ; x > 1 proven
         ;; acos(x) = %i*acosh(x) for x > 1, so it's imaginary.
         ;; asin and atanh are merely complex part off [-1, 1].
         (setq sign '$imaginary))
        ((and *complexsign*
	      (or (not (eq t (mgqp (cadr x) -1)))
		  (not (eq t (mgqp 1 (cadr x)))))) ; x < -1 or x > 1
	 (setq sign '$complex))
        ((and (not *complexsign*)
              (or (eq t (mgrp (cadr x) 1))
                  (eq t (mlsp (cadr x) -1)))) ; x > 1 or x < -1
         ;; Provably off [-1, 1], where none of the three is real.
         (imag-err x))
	((not (eq (caar x) '%acos))
	 (sign-oddfun x))
	((eq t (mlsp (cadr x) 1)) ; x < 1
	 (sign-posfun x))
	(t ; x <= 1
	 (setq sign '$pz))))

(defun sign-acosh (x)
  (cond ((and *complexsign*
              (eq t (mgqp (cadr x) -1))
              (eq t (mlsp (cadr x) 1))) ; -1 <= x < 1 proven
         ;; acosh(x) = %i*acos(x) there, so it's imaginary.
         (setq sign '$imaginary))
        ((and *complexsign* (not (eq t (mgqp (cadr x) 1)))) ; x >= 1 not proven
         (setq sign '$complex))
        ((and (not *complexsign*) (eq t (mlsp (cadr x) 1))) ; x < 1 proven
         ;; Provably non-real.
         (imag-err x))
	((eq t (mgrp (cadr x) 1)) ; x > 1
	 (sign-posfun x))
	(t ; x >= 1
	 (setq sign '$pz))))

;; The functions asec, acsc, asech, acoth and acsch are reciprocal argument
;; forms of functions whose sign SIGN already knows: asec(x) = acos(1/x),
;; acsc(x) = asin(1/x), asech(x) = acosh(1/x), acoth(x) = atanh(1/x) and
;; acsch(x) = asinh(1/x).
;;
(defun sign-asec/acsc/asech/acsch/acoth (x)
  (if (eq '$zero (sign* (cadr x)))
    ;; Of these five, acoth(0) = -%i*%pi/2 is the only one defined at zero.
    ;; The others should have been caught by the simplifier already before
    ;; reaching this code, but better safe than sorry. At zero, there's a
    ;; division by zero in their logarithmic form, so use DBZS-ERR.
    (if (eq (caar x) '%acoth)
      (if *complexsign*
        (setq sign '$imaginary)
        (imag-err x))
      (dbzs-err x))
    ;; Not zero. Rewrite asec(x) = acos(1/x) etc., and call SIGN on that.
    ;; Don't go through the simplifier, because a tellsimp rule might be in
    ;; place that undoes the rewrite, which would cause endless recursion.
    (let ((f (get (get (get (caar x) '$inverse) 'recip) '$inverse)))
      (sign `((,f) ,(inv (cadr x)))))))

;; acot(x) = atan(1/x) for x # 0, and acot(0) = %pi/2. So for real x, acot(x)
;; is positive for x >= 0, negative for x < 0, and never zero.
(defun sign-acot (x)
  (let ((arg (cadr x)) arg-sign)
    (sign arg)
    (setq arg-sign sign)
    (setq sign (case arg-sign
                 (($pos $zero $pz) '$pos)
                 ($neg '$neg)
                 (($pn $nz $pnz) '$pn)
                 (($complex $imaginary) '$complex)
                 (t arg-sign))
          minus nil
          evens nil
          ;; For $ASKSIGN: a nonzero ARG has the sign of acot(ARG).
          odds (when (eq sign '$pn)
                 (ncons (if (eq arg-sign '$pn) arg x))))))

;; atan(%i*y) = %i*atanh(y) and asinh(%i*y) = %i*asin(y) are imaginary only
;; for -1 <= y <= 1, so the rule of SIGN-ODDFUN that takes the sign of the
;; argument does not carry over to imaginary arguments.
(defun sign-atan/asinh (x)
  (sign-oddfun x)
  (when (eq sign '$imaginary)
    (setq sign '$complex minus nil odds nil evens nil)))

;; tan(%i*y) = %i*tanh(y) and cot(%i*y) = -%i*coth(y) are imaginary, and tan
;; and cot of other non-real arguments are complex.
(defun sign-tan/cot (x)
  (case (and *complexsign* (sign* (cadr x)))
    ($imaginary (setq sign '$imaginary minus nil odds nil evens nil))
    ($complex (setq sign '$complex minus nil odds nil evens nil))
    (t (sign-oddfun x))))

;; This code handles sign(sin(x)), where -%pi <= x <= %pi. Of course, at the 
;; expense of a great deal of additional complexity, this code could catch far 
;; more cases.

;; Like all sign functions, it works by setting the value of the special variable 
;; sign.

;; The sign of sin(constant expression) is supposed to be handled elsewhere,
;; so we don't consider that case here. But running the testsuite,
;; sometimes sign-sin receives a constant expression. This code could 
;; handle this case, but I think that's fixing a bug in the wrong place.

;; The general simplifier converts sin(%i*a) to %i*sinh(a), so I don't 
;; think this code needs to handle the case of sin(x), where x is purely imaginary. 

;; This code could handle sin({zerob, zeroa, ind}), but it doesn't.

;; Finally, sometimes the argument to sin is not simplified; for example,
;; running the testsuite sometimes this code receives the expression sin(1/(1/x)).
;; We could simplify it, but I think that it would be better to fix the code 
;; so that the input to sign-sin is always simplified.
(defun sign-sin (e) ; e = sin(x)
     (let ((x (cadr e)) (y 0))
       ;; When *complexsign* is true, find the rectangular form of 
       ;; the argument to sin, unless it is known to be real.
       (when (and *complexsign* (not (real-arg-p x)))
          (setq x (risplit x))
          (setq y (cdr x)
                x (car x)))
       (cond 
             ;; When y = 0 and -%pi <= x <= %pi, sign(sin(x)) = sign(x) 
             ((and (eql y 0)
                   (eq t (mgqp x (mul -1 '$%pi))) 
                   (eq t (mgqp '$%pi x)))
                (sign x)
                ;; sin(x) = 0 at the closed endpoints x = -%pi and %pi, so a
                ;; strict interior sign weakens to include zero when x can reach
                ;; the nearer endpoint; a nonzero-but-unsigned x ($pn) that can
                ;; reach an endpoint likewise weakens to $pnz.
                (cond ((and (eq sign '$pos) (not (eq t (mgrp '$%pi x))))
                       (setq sign '$pz odds (ncons e) evens nil minus nil))
                      ((and (eq sign '$neg) (not (eq t (mgrp x (mul -1 '$%pi)))))
                       (setq sign '$nz odds (ncons e) evens nil minus nil))
                      ((eq sign '$pn)
                       (unless (and (eq t (mgrp '$%pi x))
                                    (eq t (mgrp x (mul -1 '$%pi))))
                         (setq sign '$pnz))
                       (setq odds (ncons e) evens nil minus nil))
                      ((member sign '($pz $nz $pnz))
                       (setq odds (ncons e) evens nil minus nil))))
              ;; When *complexsign* is true & y # 0, set sign to complex.
              ;; To test y # 0, we'll use (not (eql y 0)))
              ((and *complexsign* (not (eql y 0)))
                (setf sign '$complex))
			        (t (setf sign '$pnz))))
		nil)
(putprop '%sin 'sign-sin 'sign-function)

(defun sign-cos (e) ; e = cos(x)
     (let ((x (cadr e)) (y 0))
       ;; When *complexsign* is true, find the rectangular form of 
       ;; the argument to cos, unless it is known to be real.
       (when (and *complexsign* (not (real-arg-p x)))
          (setq x (risplit x))
          (setq y (cdr x)
                x (car x)))
       (cond 
          ;; When y = 0 and -%pi/2 <= x <= 3 %pi/2, sign(cos(x)) = sign(%pi/2-x)
          ((and (eql y 0)
                (eq t (mgqp x (div '$%pi -2))) 
                (eq t (mgqp (div (mul 3 '$%pi) 2) x)))
            (sign (sub (div '$%pi 2) x))
            ;; cos(x) = 0 at the closed endpoints x = -%pi/2 and 3*%pi/2, so a
            ;; strict interior sign weakens to include zero when x can reach
            ;; that endpoint; a nonzero-but-unsigned x ($pn) that can reach an
            ;; endpoint likewise weakens to $pnz.
            (cond ((and (eq sign '$pos) (not (eq t (mgrp x (div '$%pi -2)))))
                   (setq sign '$pz odds (ncons e) evens nil minus nil))
                  ((and (eq sign '$neg) (not (eq t (mgrp (div (mul 3 '$%pi) 2) x))))
                   (setq sign '$nz odds (ncons e) evens nil minus nil))
                  ((eq sign '$pn)
                   (unless (and (eq t (mgrp x (div '$%pi -2)))
                                (eq t (mgrp (div (mul 3 '$%pi) 2) x)))
                     (setq sign '$pnz))
                   (setq odds (ncons e) evens nil minus nil))
                  ((member sign '($pz $nz $pnz))
                   (setq odds (ncons e) evens nil minus nil))))
          ((and *complexsign* (not (eql y 0)))
              (setf sign '$complex))
			    (t (setf sign '$pnz))))
		nil)
(putprop '%cos 'sign-cos 'sign-function)

;; When Maxima can deduce that when -1<x<=0, then ceiling(x) simplifies to 0. So this
;; case is simplified away before it gets to this function.
(defun sign-ceiling (x)
   (setq x (cadr x)) ; ceiling(x) --> x
   (setf sign (cond ((eq t (mgrp x 0)) '$pos)  ; ceiling(> 0) = pos
                    ((eq t (mgrp x -1)) '$pz)  ; ceiling(> -1) = pz
                    ((eq t (mgqp -1 x)) '$neg) ; ceiling(<= -1) = neg
                    ((eq t (mgrp 0 x)) '$nz)   ; ceiling( < 0) = nz
                    (t '$pnz))))
(putprop '$ceiling 'sign-ceiling 'sign-function)

(defun sign-floor (x)
   (setq x (cadr x)) ; floor(x) --> x
   (setf sign (cond ((eq t (mgqp x 1)) '$pos) ;floor(>= 1) = pos
                    ((eq t (mgqp x 0)) '$pz)  ;floor(>= 0) = pz
                    ((eq t (mgrp 0 x)) '$neg) ;floor(< 0) = neg
                    ((eq t (mgqp 0 x)) '$nz)  ;floor(<= 0) = nz
                    (t '$pnz))))
(putprop '$floor 'sign-floor 'sign-function)

;;; Compare min/max

;;; Macros used in simp min/max
;;; If op is min, use body; if not, negate sign constants in body
;;; Used to avoid writing min and max code separately: just write the min code
;;; in such a way that its dual works for max
(defmacro minmaxforms (op &rest body)
  `(if (eq ,op '$min)
       ,@body
       ,@(sublis '(($neg . $pos)
		   ($nz . $pz)
		   ($pz . $nz)
		   ($pos . $neg)
		   ;;($zero . $zero)
		   ;;($pn . $pn)
		   ;;($pnz . $pnz)
		   ;;
		   ($max . $min)
		   ($min . $max)
		   ;;
		   ($inf . $minf)
		   ($minf . $inf))
		 body)))

(defun sign-minmax (op args)
  (do ((sgn (minmaxforms op '$pos)	;identity element for min
	    ;; max and min are defined only for real arguments, so a nonreal
	    ;; sign of an argument says nothing about the sign of the call.
	    (sminmax op sgn (let ((s (sign* (car l))))
			      (if (member s '($complex $imaginary)) '$pnz s))))
       (end (minmaxforms op '$neg))
       (l args (cdr l)))
      ((or (null l) (eq sgn end))
       (setq minus nil
	     odds (if (not (member sgn '($pos $neg $zero) :test #'eq))
		      (ncons (cons (list op) args)))
	     evens nil
	     sign sgn))))

;; sign(op(a,b)) = sminmax(sign(a),sign(b))
;; op is $min/$max; s1/s2 in neg, nz, zero, pz, pos, pn, pnz
(defun sminmax (op s1 s2)
  (minmaxforms
   op
   ;; Many of these cases don't come up in simplified expressions,
   ;; since e.g. sign(a)=neg and sign(b)=pos implies min(a,b)=a
   ;; the order of these clauses is important
   (cond ((eq s1 '$pos) s2)
	 ((eq s2 '$pos) s1)
	 ((eq s1 s2) s1)
	 ((or (eq s1 '$neg) (eq s2 '$neg)) '$neg)
	 ((or (eq s1 '$nz) (eq s2 '$nz)) '$nz)
	 ((eq s1 '$zero) (if (eq s2 '$pz) '$zero '$nz))
	 ((eq s2 '$zero) (if (eq s1 '$pz) '$zero '$nz))
	 (t '$pnz))))

(defun minmaxp (ex)
  (cond ((atom ex) nil)
	((member (caar ex) '($min $max) :test #'eq) (caar ex))
	(t nil)))

(defun signdiff-minmax (l r)
  ;; sign of l-r; nil if unknown (not PNZ)
  (let* ((lm (minmaxp l))
	 (rm (minmaxp r))
	 (ll (if lm (cdr l)))
	 (rr (if rm (cdr r)))) ;distinguish between < and <= argument lists of min/max
    (minmaxforms
     (or rm lm)
     (cond ((eq lm rm)			; min(a,...) - min(b,...)
	    (multiple-value-bind (both onlyl onlyr) (intersect-info ll rr)
	      (declare (ignore both))
	      (cond ((null onlyl) '$pz)	; min(a,b) - min(a,b,c)
		    ((null onlyr) '$nz)	; min(a,b,c) - min(a,b)
		    ;; TBD: add processing for full onlyl/onlyr case
		    (t nil))))
	   ;; TBD: memalike and set-disjointp are crude approx.
	   ((null lm) (if (memalike l rr) '$pz)) ; a - min(a,b)
	   ((null rm) (if (memalike r ll) '$nz)) ; min(a,b) - a
	   (t				; min/max or max/min
	    (if (not (set-disjointp ll rr)) '$pz)))))) ; max(a,q,r) - min(a,s,t)

(defun intersect-info (a b)
  (let ((both nil)
	(onlya nil)
	(onlyb nil))
    (do-merge-asym
	a b
	#'like
	#'$orderlessp
	#'(lambda (x) (push x both))
	#'(lambda (x) (push x onlya))
	#'(lambda (x) (push x onlyb)))
    (values
     (reverse both)
     (reverse onlya)
     (reverse onlyb))))

;;; end compare min/max

(defun sign-posfun (xx)
  ;; A function declared $POSFUN is positive for real arguments, and for all if
  ;; it is also declared $REAL. Take the signs of the arguments anyways, to not
  ;; swallow errors (IMAG-ERR, division by zero, log(0)).
  ;; If any argument is non-real, return $COMPLEX.
  (setq sign (let* ((realp (or (get (caar xx) 'real-valued) ; 2 ways to declare
                               (kindp (caar xx) '$real)))   ; a function real
                    (sgns (mapcar #'(lambda (a)
                                      (if realp
                                        (let ((sign-imag-errp nil))
                                          (catch 'sign-imag-err (sign* a)))
                                        (sign* a)))
                                  (margs xx))))
               (if (and (not realp)
                        (intersection sgns '($imaginary $complex)))
                 '$complex
                 '$pos))
	minus nil
	odds nil
	evens nil))

(defun sign-oddfun (x)
 (let ((kind (kind-any-of (caar x) '($increasing $decreasing))))
  (cond ((eq kind '$increasing)
         ; Take the sign of the argument
         (sign (cadr x)))
        ((eq kind '$decreasing)
         ; Take the sign of negative of the argument
         (sign (neg (cadr x))))
        (t
         ; If the sign of the argument is zero, then we're done (the sign of
         ; the function value is the same).  Otherwise, punt to SIGN-ANY.
         (sign (cadr x))
         (unless (eq sign '$zero)
           (sign-any x))))))

;; The sign function of csc, sec, csch and coth, each the reciprocal of the
;; function its RECIP property names: sign(f(x)) = sign(1/g(x)). It does not
;; suit cot, which is zero where tan has poles.
(defun sign-csc/sec/csch/coth (x)
  (sign (inv (ftake (get (caar x) 'recip) (cadr x)))))

(defun imag-err (x)
  (if sign-imag-errp
      (merror (intl:gettext "sign: argument cannot be non-real; found ~M") x)
      (throw 'sign-imag-err t)))

(defun dbzs-err (x)
  (merror (intl:gettext "sign: division by zero in ~M") x))

(defun log0-err (x)
  (merror (intl:gettext "sign: encountered log(0) in ~M") x))

;; Return true iff e is an expression with operator op1, op2,...,or opn.

(defun op-equalp (e &rest op)
  (and (consp e) (consp (car e)) (some #'(lambda (s) (equal (caar e) s)) op)))

;; Return true iff the operator of a is a Maxima relation operator.

(defun mrelationp (a)
  (op-equalp a 'mlessp 'mleqp 'mequal 'mnotequal 'mgeqp 'mgreaterp))

;; This version of featurep applies ratdisrep to the first argument.  This
;; change allows things like featurep(rat(n),integer) --> true when n has
;; been declared an integer.

(defmfun $featurep (e ind)
  (setq e (subst-aliases ($ratdisrep e)))
  (when (and (atom e) (not (eq ind '$alphabetic)))
    ;; Match the behavior of declare: If declare("operatorname", ...) works,
    ;; then featurep("operatorname", ...) should work, too.
    (setq e (getopr e)))
  (cond ((not (symbolp ind))
         (merror 
           (intl:gettext "featurep: second argument must be a symbol; found ~M")
          ind))
        ;; Properties not related to the assume database.
        ((and (member ind opers) (safe-get e ind)))
        ((and (member ind '($evfun $evflag $bindtest $nonarray))
              (safe-get e (stripdollar ind))))
        ((and (eq ind '$noun)
              (safe-get e (stripdollar ind))
              t))
        ((and (member ind '($scalar $nonscalar $mainvar))
              (mget e ind)))
        ((and (eq ind '$feature)
              (member e $features)
              t))
        ((and (eq ind '$alphabetic) (stringp e))
         (dolist (l (coerce e 'list) t)
           (when (not (member l *alphabet*)) (return nil))))
        ;; Properties related to the assume database.
        ((eq ind '$integer) (maxima-integerp e))
        ((eq ind '$noninteger) (nonintegerp e))
        ((eq ind '$even) (mevenp e))
        ((eq ind '$odd) (moddp e))
        ((eq ind '$real)
         (if (atom e)
             (or (numberp e) (kindp e '$real) (numberp (numer e)))
             (zerop1 ($imagpart e))))
        ((eq ind '$complex)
         ;; "complex" in the sense of "has an imaginary part that's not
         ;; literally 0", not in the strict mathematical sense where every real
         ;; number is also a complex number - that would not be very useful.
         (if (symbolp e)
           (kindp e '$complex)
           (not (zerop1 ($imagpart e)))))
        ((eq ind '$imaginary)
         ;; "imaginary" in the sense of "real part literally 0 and imaginary
         ;; part not literally 0", so zero itself is not considered imaginary.
         (if (symbolp e)
           (kindp e '$imaginary)
           (destructuring-let (((re . im) (trisplit e)))
             (and (zerop1 re) (not (zerop1 im))))))
        ((symbolp e) (kindp e ind))))

;; Give a function the maps-integers-to-integers property when it is integer
;; valued on the integers; give it the integer-valued property when its
;; range is a subset of the integers. What have I missed?

(setf (get 'mplus 'maps-integers-to-integers) t)
(setf (get 'mtimes 'maps-integers-to-integers) t)
(setf (get 'mabs 'maps-integers-to-integers) t)
(setf (get '$max 'maps-integers-to-integers) t)
(setf (get '$min 'maps-integers-to-integers) t)
(setf (get '%signum 'maps-integers-to-integers) t)

(setf (get '$floor 'integer-valued) t)
(setf (get '%floor 'integer-valued) t)
(setf (get '$ceiling 'integer-valued) t)
(setf (get '%ceiling 'integer-valued) t)
(setf (get '$charfun 'integer-valued) t)
(setf (get '%unit_step 'integer-valued) t)
(setf (get '$unit_step 'integer-valued) t)

(defun maxima-integerp (x)
  (cond ((integerp x))
	((mnump x) nil)
        ((and (symbolp x)
              (or (kindp x '$integer)
                  (check-integer-facts x))))
	(t (let ((x-op (and (consp x) (consp (car x)) (caar x))) ($prederror nil))
	     (cond ((null x-op) nil)
		   ((not (symbolp x-op)) nil) ; fix for mqapply at some point?
		   ((eq x-op 'mrat) (and (integerp (cadr x)) (equal (cddr x) 1)))
		   ;; mtimes and mplus are generally handled by this clause
		   ((and (get x-op 'maps-integers-to-integers) (every #'maxima-integerp (margs x))))
		   ;; Special case for 1/2*...*even
		   ((eq x-op 'mtimes)
		    (and (mnump (cadr x))
			 (integerp (mul 2 (cadr x)))
			 (every 'maxima-integerp (cddr x))
			 (some #'(lambda (s) ($featurep s '$even)) (rest (margs x)))))
		   ((eq x-op 'mexpt)
		    (and (every #'maxima-integerp (margs x))
			 (or (eql (cadr x) -1)
                 (null (mevalp (mlsp (caddr x) 0))))))
		   ;; ! in Maxima allows real arguments
		   ((eq x-op 'mfactorial)
		    (and (maxima-integerp (cadr x))
			 (not (mevalp (mlsp (cadr x) 0)))))
		   ((eq x-op '%gamma)
		    (and (maxima-integerp (cadr x))
			 (not (mevalp (mlsp (cadr x) 1)))))
		   ;; other x-ops
		   ((or ($featurep ($verbify x-op) '$integervalued)
			(get x-op 'integer-valued))))))))

(defun check-integer-facts (x &optional (mode 'integer))
  "Checks the facts database for EQUAL(X, E) or EQUAL(E, X) facts, where E is
  known to be integer/noninteger/even/odd. The return value depends on MODE:
  * 'INTEGER: T iff we can prove equality of X to an integer.
  * 'NONINTEGER: T iff we can prove equality of X to a noninteger.
  * 'EVOD: '$EVEN/'$ODD iff we can prove equality of X to an even/odd integer.
  When negative facts are encountered, e.g. equal(x, some_noninteger) in 'INTEGER
  or 'EVOD mode, returns NIL."
  ;; A gensym from MAKE-NEW-VAR equals its ALIAS-EXPRESSION.
  (dolist (fact (append (and (alias-of x) `((($equal) ,x ,(alias-of x))))
                        (cdr (facts1 x))))
    (when (and (not (atom fact)) (eq (caar fact) '$equal))
      (let ((e (cond ((eq (cadr fact)  x) (caddr fact))   ; equal(x, e)
                     ((eq (caddr fact) x) (cadr fact))))) ; equal(e, x) -> normalize
        (when e
          (cond
            ((member mode '(integer noninteger))
             ;; "Is X an integer?" ('INTEGER) / "a noninteger?" ('NONINTEGER).
             ;; Same detection for both. A decisive fact of EITHER kind ends the scan,
             ;; so the opposite kind forces NIL. $INTEGER subsumes $EVEN/$ODD.
             (let ((c (if (symbolp e)
                        (kind-any-of e '($integer $noninteger))
                        (cond
                          ((maxima-integerp e) '$integer)
                          ((nonintegerp e)     '$noninteger)))))
               (when c
                 (return (eq c (if (eq mode 'integer) '$integer '$noninteger))))))
            ((eq mode 'evod)
             ;; Parity of X. A noninteger E is decisive (X then has no parity).
             ;; $INTEGER is omitted so it can't shadow $EVEN/$ODD.
             (let ((c (if (symbolp e)
                        (kind-any-of e '($even $odd $noninteger))
                        (or (evod e) (if (nonintegerp e) '$noninteger)))))
               (cond
                 ((member c '($even $odd)) (return c))
                 ((eq c '$noninteger)      (return nil)))))
            (t
             (merror "check-integer-facts: unknown mode: ~M" mode))))))))

(defun nonintegerp (e)
  (cond ((and (symbolp e) (or (kindp e '$noninteger) (check-noninteger-facts e)))) ;declared noninteger
    ((mnump e)
     (if (integerp e) nil t)) ;all floats are noninteger and integers are not nonintegers
    (($ratp e)
     (nonintegerp ($ratdisrep e)))
    (t (eq t (mgrp e (take '($floor) e))))))


;; Look into the database for symbols which are declared to be equal 
;; to a noninteger or an expression which is a noninteger.
(defun check-noninteger-facts (x)
  (check-integer-facts x 'noninteger))

(defun intp (l)
  (every #'maxima-integerp (cdr l)))

(defun mevenp (e)
  (cond ((integerp e) (not (oddp e)))
	((mnump e) nil)
	(t (eq '$even (evod e)))))

(defun moddp (e)
  (cond ((integerp e) (oddp e))
	((mnump e) nil)
	(t (eq '$odd (evod e)))))

;; An extended evod that recognizes that abs(even) is even and
;; abs(odd) is odd.

(defun evod (e)
  (cond ((integerp e) (if (oddp e) '$odd '$even))
	((mnump e) nil)
    ((symbolp e)
      (or (kind-any-of e '($even $odd))
	      ;; Check the database for facts.
	      (check-integer-facts e 'evod)))
	((eq 'mtimes (caar e)) (evod-mtimes e))
	((eq 'mplus (caar e)) (evod-mplus e))
	((eq 'mabs (caar e)) (evod (cadr e))) ;; extra code
	((eq 'mexpt (caar e)) (evod-mexpt e))))

(defun evod-mtimes (x)
  (do ((l (cdr x) (cdr l)) (flag '$odd))
      ((null l) flag)
    (setq x (evod (car l)))
    (cond ((eq '$odd x))
	  ((eq '$even x) (setq flag '$even))
	  ((maxima-integerp (car l)) (cond ((eq '$odd flag) (setq flag nil))))
	  (t (return nil)))))

(defun evod-mplus (x)
  (do ((l (cdr x) (cdr l)) (flag))
      ((null l) (cond (flag '$odd) (t '$even)))
    (setq x (evod (car l)))
    (cond ((eq '$odd x) (setq flag (not flag)))
	  ((eq '$even x))
	  (t (return nil)))))

(defun evod-mexpt (x)
  (when (and (integerp (caddr x)) (not (minusp (caddr x))))
    (evod (cadr x))))

(declare-top (special mgqp mlqp))

(defmode cl ()
  (atom (selector +labs) (selector -labs) (selector data)))

(defmacro c-dobj (&rest x)
  `(list ,@x))

;;; DCOMPARE is the database's answer to "How do X and Y compare?". It leaves
;;; the verdict in SIGN, the sign of X - Y, as one of '$POS, '$NEG, '$ZERO,
;;; '$PZ, '$NZ, '$PN and '$PNZ, and the difference itself in ODDS, where the
;;; callers in the sign machinery pick both up.
;;;
;;; The infinities are settled here rather than in DCOMP: They are symbols, so
;;; the search would treat them as ordinary nodes, and their comparisons are
;;; definite without consulting any fact.

(defun dcompare (x y)
  (setq odds (list (sub x y)) evens nil minus nil
	sign (cond ((eq x y) '$zero)
		   ((or (eq '$inf x) (eq '$minf y)) '$pos)
		   ((or (eq '$minf x) (eq '$inf y)) '$neg)
		   (t (dcomp x y)))))

;;; The order search.
;;;
;;; DCOMP (X Y) answers "What is the sign of X - Y?" with a depth-first walk
;;; over the fact graph. The two operands play different roles:
;;;
;;; X is the source. The walk starts there and leaves through the facts on
;;;   the node's DATA property, so the source must be a node that carries
;;;   facts - there is nothing to walk out of otherwise.
;;; Y is the target. The answer accumulates on it as a label, which DCOMP
;;;   reads back at the end. The target is only ever written to, so it needs
;;;   to be a cell, not necessarily a registered node.
;;;
;;; Symbols are their own nodes, while numbers and compound expressions are
;;; one-element cells whose CDR serves as a property list. Only the ASSUME path
;;; registers nodes - DINTERN and DINTNUM - so nothing here adds to DOBJECTS,
;;; *NOBJECTS* or any DATA list.
;;;
;;; DEQ, DGR, DLS, DGQ, DLQ and DNQ are the six states of the walk. Reaching a
;;; node N in state DGR means "X > N is established"; DEQ means "X = N",
;;; DLS "X < N", DGQ "X >= N", DLQ "X <= N", DNQ "X # N". Each records its state
;;; on N with DMARK, so the label on any node is the sign of X - N, and then
;;; follows N's facts, composing its relation with each fact to choose the state
;;; to enter at the far end. That composition is what the DEQF/DGRF/DLSF/DGQF/
;;; DLQF/DNQF helpers encode. A branch ends when DMARK finds its label already
;;; present, and succeeds on reaching the target.
;;;
;;; MGQP and MLQP record that the target was reached along a ">=" path and along
;;; a "<=" path. Together those make an equality, which is why DGQ and DLQ
;;; return NIL on arrival: A weak answer is no reason to stop looking for a
;;; stronger one. Conversely, DGR gives up its branch once MLQP is set, and DLS
;;; once MGQP is set - with the target already reached from the other side, a
;;; strict inequality in the opposite direction has nothing left to contribute.

(defun dcomp (x y)
  (let (mgqp mlqp)
    (flet ((resolve-object (z)
             ;; The node for a symbol or a compound expression, provided it
             ;; carries facts. A node with no DATA can neither start a path nor
             ;; be arrived at, since every fact naming a node is pushed onto
             ;; that node's own DATA, so "no node" and "empty node" are the same
             ;; answer, '$PNZ.
             (let ((nd (dinternp z)))
               (and nd (sel nd data) nd))))
      (cond
        ((mnump x)
         ;; Two numbers are pure arithmetic: RGRP computes what the chain of
         ;; MGRP edges among the number nodes encodes, and nothing else in the
         ;; database can refine it.
         (when (mnump y)
           (return-from dcomp (rgrp x y)))
         ;; A number on the left is the source, and is resolved below, where
         ;; the walk starts. Settle the other side first: A miss makes the
         ;; answer '$PNZ and saves that work entirely.
         (setq y (resolve-object y)))
        ((mnump y)
         (when (setq x (resolve-object x))
           ;; The target only has to carry the answer. Its own node if the
           ;; database has one, so that the facts attached to it take part in
           ;; the walk; otherwise a bare cell - never registered in *NOBJECTS*,
           ;; never linked to anything. The walk still recognises it, because
           ;; arrival at a number is decided by comparing values rather than by
           ;; identity.
           (setq y (or (dinternp y) (dbnode y)))))
        (t
         (when (setq x (resolve-object x))
           (setq y (resolve-object y)))))
      (cond
        ((or (null x) (null y)) '$pnz)
        (t
         (clear)
         (if (mnump x)
           ;; The source must have edges to leave by, so a bare cell will not
           ;; do here. Use the number's own node when the database has one;
           ;; otherwise, enter the graph at the two chain nodes it belongs
           ;; between, with the relation each one licenses. DINTNUM emits the
           ;; upper edge first and ADDF pushes, so the lower neighbor is the
           ;; one that a walk out of an interned node would reach first.
           (let ((nd (dinternp x)))
             (if nd
               (deq nd y)
               (multiple-value-bind (same above below) (dnum-neighbors x)
                 (cond (same (deq same y))
                       (t (or (and below (dgr below y))
                              (and above (dls above y))))))))
           (deq x y))
         ;; Whatever the walk established about the target, if anything.
         (or (sel y +labs) '$pnz))))))

(defun deq (x y)
  (cond
    ((dmark x '$zero) nil)
    ((eq x y))
    (t
     (or
      ;; X = (car x), so X against (car y) is exactly the numeric
      ;; comparison - always conclusive, in one of the three directions.
      (and (dnump x) (dnump y)
           (let ((r (rgrp (car x) (car y))))
             (cond ((eq r '$zero) (deq y y))
                   ((eq r '$pos) (dgr y y))
                   (t (dls y y)))))
      (do ((l (sel x data) (cdr l))) ((null l))
        (if (and (visiblep (car l)) (deqf x y (car l)))
          (return t)))))))

(defun deqf (x y f)
  (cond ((eq 'meqp (caar f))
	 (if (eq x (cadar f)) (deq (caddar f) y) (deq (cadar f) y)))
	((eq 'mgrp (caar f))
	 (if (eq x (cadar f)) (dgr (caddar f) y) (dls (cadar f) y)))
	((eq 'mgqp (caar f))
	 (if (eq x (cadar f)) (dgq (caddar f) y) (dlq (cadar f) y)))
	((eq 'mnqp (caar f))
	 (if (eq x (cadar f)) (dnq (caddar f) y) (dnq (cadar f) y)))))

(defun dgr (x y)
  (cond
    ((dmark x '$pos) nil)
    ((eq x y))
    ;; The target has already been reached along a "<=" path, so in a
    ;; consistent database, no ">" path can reach it too: This branch is
    ;; fruitless. Give it up - NIL - so the caller goes on with its
    ;; remaining facts. Returning T here, as the loop below formerly did
    ;; on every iteration once MLQP was set, declared the whole search
    ;; finished and froze whatever weak label the target had accumulated.
    ;; Since the latch may be set before or after the strong fact gets its
    ;; turn, that made the answer's strength depend on the order of the
    ;; DATA lists. The check sits at the entry rather than in the loop
    ;; because DGRF re-enters nothing but DGR, so MLQP cannot change
    ;; below this frame.
    (mlqp nil)
    (t
     (or
      ;; X > (car x), so (car x) >= (car y) gives X > (car y).
      ;; A smaller (car x) says nothing.
      (and (dnump x) (dnump y)
           (member (rgrp (car x) (car y)) '($pos $zero))
           (dgr y y))
      (do ((l (sel x data) (cdr l)))
          ((null l))
        (if (and (visiblep (car l)) (dgrf x y (car l)))
          (return t)))))))

(defun dgrf (x y f)
  (cond ((eq 'mgrp (caar f)) (if (eq x (cadar f)) (dgr (caddar f) y)))
	((eq 'mgqp (caar f)) (if (eq x (cadar f)) (dgr (caddar f) y)))
	((eq 'meqp (caar f))
	 (if (eq x (cadar f))
	     (dgr (caddar f) y)
	     (dgr (cadar f) y)))))

(defun dls (x y)
  (cond
    ((dmark x '$neg) nil)
    ((eq x y))
    ;; Mirror of the MLQP clause in DGR: The target is reachable along a
    ;; ">=" path, so a "<" path never arrives. Abandon the branch, not
    ;; the search.
    (mgqp nil)
    (t
     (or
      ;; X < (car x), so (car x) <= (car y) gives X < (car y).
      (and (dnump x) (dnump y)
           (member (rgrp (car x) (car y)) '($neg $zero))
           (dls y y))
      (do ((l (sel x data) (cdr l)))
          ((null l))
        (if (and (visiblep (car l)) (dlsf x y (car l)))
          (return t)))))))

(defun dlsf (x y f)
  (cond ((eq 'mgrp (caar f)) (if (eq x (caddar f)) (dls (cadar f) y)))
	((eq 'mgqp (caar f)) (if (eq x (caddar f)) (dls (cadar f) y)))
	((eq 'meqp (caar f))
	 (if (eq x (cadar f)) (dls (caddar f) y) (dls (cadar f) y)))))

(defun dgq (x y)
  (let ((sgn (sel x +labs)))
    ;; A label already on X combines with "X >= this node": $NZ makes it an
    ;; equality, $PN a strict inequality, and $POS or $ZERO is already at least
    ;; this strong.
    (cond
      ((member sgn '($pos $zero)) nil)
      ((eq '$nz sgn) (deq x y))
      ((eq '$pn sgn) (dgr x y))
      ((dmark x '$pz) nil)
      ((eq x y) (setq mgqp t) nil)
      (t
       (or
        ;; X >= (car x). A larger (car x) gives X > (car y); an equal one
        ;; reaches the target with the same >= relation this state carries,
        ;; which is what DGQ on (Y Y) records. A smaller one concludes nothing,
        ;; and the inner COND yields NIL.
        (and (dnump x) (dnump y)
             (let ((r (rgrp (car x) (car y))))
               (cond ((eq r '$pos) (dgr y y))
                     ((eq r '$zero) (dgq y y)))))
        (do ((l (sel x data) (cdr l))) ((null l))
          (if (and (visiblep (car l)) (dgqf x y (car l)))
            (return t))))))))

(defun dgqf (x y f)
  (cond ((eq 'mgrp (caar f)) (if (eq x (cadar f)) (dgr (caddar f) y)))
	((eq 'mgqp (caar f)) (if (eq x (cadar f)) (dgq (caddar f) y)))
	((eq 'meqp (caar f))
	 (if (eq x (cadar f)) (dgq (caddar f) y) (dgq (cadar f) y)))))

(defun dlq (x y)
  (let ((sgn (sel x +labs)))
    (cond
      ((member sgn '($neg $zero)) nil)
      ((eq '$pz sgn) (deq x y))
      ((eq '$pn sgn) (dls x y))
      ((dmark x '$nz) nil)
      ((eq x y) (setq mlqp t) nil)
      (t
       (or
        ;; X <= (car x); mirrors DGQ.
        (and (dnump x) (dnump y)
             (let ((r (rgrp (car x) (car y))))
               (cond ((eq r '$neg) (dls y y))
                     ((eq r '$zero) (dlq y y)))))
        (do ((l (sel x data) (cdr l))) ((null l))
          (if (and (visiblep (car l)) (dlqf x y (car l)))
            (return t))))))))

(defun dlqf (x y f)
  (cond ((eq 'mgrp (caar f)) (if (eq x (caddar f)) (dls (cadar f) y)))
	((eq 'mgqp (caar f)) (if (eq x (caddar f)) (dlq (cadar f) y)))
	((eq 'meqp (caar f))
	 (if (eq x (cadar f)) (dlq (caddar f) y) (dlq (cadar f) y)))))

(defun dnq (x y)
  (let ((sgn (sel x +labs)))
    (cond
      ((member sgn '($pos $neg)) nil)
      ((eq '$pz sgn) (dgr x y))
      ((eq '$nz sgn) (dls x y))
      ((dmark x '$pn) nil)
      ((eq x y) nil)
      (t
       (or
        ;; X # (car x) constrains (car y) only where the two numbers are
        ;; equal. DNQF likewise follows nothing but MEQP.
        (and (dnump x) (dnump y)
             (eq '$zero (rgrp (car x) (car y)))
             (dnq y y))
        (do ((l (sel x data) (cdr l))) ((null l))
          (if (and (visiblep (car l)) (dnqf x y (car l)))
            (return t))))))))

(defun dnqf (x y f)
  (cond ((eq 'meqp (caar f))
	 (if (eq x (cadar f)) (dnq (caddar f) y) (dnq (cadar f) y)))))

;; The six sign labels stand for sets of possible signs of X - node:
;; $POS={+}, $ZERO={0}, $NEG={-}, $PZ={0,+}, $NZ={-,0}, $PN={-,+}
;; and their conjunction is set intersection.

(declaim (inline sign-label-bits))
(defun sign-label-bits (s)
  (case s ($pos 1) ($zero 2) ($pz 3) ($neg 4) ($pn 5) ($nz 6) (t 7)))

(declaim (inline sign-label-meet))
(defun sign-label-meet (a b)
  "The conjunction of two sign labels, or NIL when they contradict."
  (svref #(nil $pos $zero $pz $neg $pn $nz $pnz)
    (logand (sign-label-bits a) (sign-label-bits b))))

;; Mark the sign of X, relative to the current comparison point for DCOMP,
;; to be M. The label already on X and M are both established relations, so what
;; X ends up carrying is their conjunction.
;; Returns T if that leaves nothing new (including the contradictory empty meet,
;; which only an inconsistent fact base can produce - the old label is
;; is kept), so the caller closes its branch; NIL when the label tightened, so
;; the caller explores. Because a label can only ever shrink, a node is explored
;; at most twice per search, which bounds the search even on inconsistent fact
;; bases, where the overwriting DMARK that this replaces could oscillate and
;; never return.

(defun dmark (x m)
  (let ((old (sel x +labs)))
    ;; A label left by the BEG/QUEUE+P engine is a bit cell, not a sign
    ;; symbol: treat it as no label. CLEAR normally prevents this, but a
    ;; stale label must not poison the walk.
    (unless (symbolp old) (setq old nil))
    (cond
      ((eq m old))
      (t
       (let ((meet (if old (sign-label-meet old m) m)))
     (cond
       ((null meet))   ; Contradiction: Keep OLD, close the branch.
       ((eq meet old)) ; Nothing new: Close the branch.
       (t
        (when dbtrace
          (mtell (intl:gettext "DMARK: marking ~M ~M") (if (atom x) x (car x)) meet))
        ;; Push on EVERY store, not only the first: If the label was
        ;; stale (the node no longer on +LABS), this relists it so the
        ;; next CLEAR sweeps it (the pre-meet DMARK did the same).
        (push x +labs)
        (push+sto (sel x +labs) meet)
        nil)))))))

;; Call FORMS with LHS and RHS bound to the splitting of X by SPLIT, as
;; WITH-COMPSPLT does. The facts that FORMS learn are approximate if the split
;; is (NUMERICAL-SPLIT-P).
(defmacro with-fact-split ((lhs rhs x &optional (split 'compsplt)) &body forms)
  (let ((v (gensym)))
    `(let ((,v ,x))
       (multiple-value-bind (,lhs ,rhs) (,split ,v)
         (let ((*approximate-fact*
                (or *approximate-fact*
                    (numerical-split-p #',split ,v ,lhs ,rhs))))
           ,@forms)))))

;; Whether SPLIT split X into LHS and RHS by a sign that only a numerical value
;; decides, as SPLITPROD does when it cancels a constant factor: whether the
;; split differs where the signs of constants are exact.
(defun numerical-split-p (split x lhs rhs)
  (and (not *exact-signs*)
       (multiple-value-bind (l r)
           (let ((*exact-signs* t))
             (funcall split x))
         (not (and (alike1 l lhs) (alike1 r rhs))))))

(defun daddgr (flag x)
  (with-fact-split (lhs rhs x)
    (mdata flag 'mgrp lhs rhs)
    (if (or (mnump lhs) (constant lhs))
        (list '(mlessp) rhs lhs)
        (list '(mgreaterp) lhs rhs))))

(defun daddgq (flag x)
  (with-fact-split (lhs rhs x)
    (mdata flag 'mgqp lhs rhs)
    (if (or (mnump lhs) (constant lhs))
        (list '(mleqp) rhs lhs)
        (list '(mgeqp) lhs rhs))))

(defun daddeq (flag x)
  (with-fact-split (lhs rhs x compsplt-eq)
    (mdata flag 'meqp lhs rhs)
    (list '($equal) lhs rhs)))

(defun daddnq (flag x)
  (with-fact-split (lhs rhs x compsplt-eq)
    (cond ((and (mtimesp lhs) (equal rhs 0))
           ;; A product is non-zero iff all factors are non-zero, so learn that
           ;; all factors are non-zero. Always learn, but unlearn only if ALL
           ;; factors are known to be non-zero.
           (when (or flag
                     (every #'(lambda (term) (eq t (mnqp term 0))) (cdr lhs)))
             (dolist (term (cdr lhs)) (daddnq flag term))))
          ((and (mexptp lhs) (mexptp rhs)
                (integerp (caddr lhs)) (integerp (caddr rhs))
                (equal (caddr lhs) (caddr rhs)))
           ;; File the relation itself, and the facts that follow from it:
           ;; x^n # y^n implies x # y, and x # -y as well when n is even. The
           ;; relation is filed too because the database cannot get back to it
           ;; from those: MEQP takes the sign of the difference, and only for
           ;; n = 2 does that factor into exactly the derived facts. The
           ;; derived facts go as differences, which is what DADDNQ takes, and
           ;; through DADDNQ rather than MDATA, as the product branch above
           ;; does, so that COMPSPLT-EQ files them the way it files an assumed
           ;; one: otherwise x # -y is stored where assume(notequal(x, -y))
           ;; stores x + y # 0, and is() and forget() do not see the two as
           ;; one fact. Always learn, but unlearn only if the relation is
           ;; itself known, as in LEARN-ABS.
           (when (or flag (eq t (mnqp lhs rhs)))
             (mdata flag 'mnqp lhs rhs)
             (dolist (d (if (oddp (caddr lhs))
                            (list (sub (cadr lhs) (cadr rhs)))
                            (list (sub (cadr lhs) (cadr rhs))
                                  (add (cadr lhs) (cadr rhs)))))
               (daddnq flag d))))
          (t (mdata flag 'mnqp lhs rhs)))
    (list '(mnot) (list '($equal) lhs rhs))))

;; The following functions are used by asksign to write answers into the 
;; database. We make sure that these answers are written into the global 
;; context '$initial and not in a local context which might be generated during
;; the evaluation phase and which will be destroyed before the evaluation has 
;; finshed.
;; The additional facts are removed from the global context '$initial after 
;; finishing the evaluation phase of meval with a call to clearsign.

(defun tdpos (x)
  (let ((context '$initial))
    (daddgr t x)
    (push (cons x '$pos) *local-signs*)))

(defun tdneg (x)
  (let ((context '$initial))
    (daddgr t (neg x))
    (push (cons x '$neg) *local-signs*)))

(defun tdzero (x)
  (let ((context '$initial))
    (daddeq t x)
    (push (cons x '$zero) *local-signs*)))

(defun tdpn (x)
  (let ((context '$initial))
    (daddnq t x)
    (push (cons x '$pn) *local-signs*)))

(defun tdpz (x)
  (let ((context '$initial))
    (daddgq t x)
    (push (cons x '$pz) *local-signs*)))

(defun compsplt-eq (x)
  (with-compsplt (lhs rhs x)
    (when (equal lhs 0)
      (setq lhs rhs rhs 0))
    (if (and (equal rhs 0)
             (or (mexptp lhs)
                 (and (not (atom lhs))
                      (kind-all-of-p (caar lhs) '($oddfun $increasing)))))
        (compsplt-eq (cadr lhs))
        (values lhs rhs))))

(defun mdata (flag r x y)
  (if flag
      (mfact r (dintern x) (dintern y))
      (let ((x (dinternp x)) (y (dinternp y)))
        (when (and x y) (mkill r x y)))))

(defun mfact (r x y)
  (let ((f (datum (list r x y))))
    (cntxt f context)
    (when *derived-fact* (putprop f t 'derived))
    (when *approximate-fact* (putprop f t 'approximate))
    (addf f x)
    (addf f y)))

(defun mkill (r x y)
  (kill-datum r x y))

(defun mkind (x y)
  (kind (dintern x) (dintern y)))

;; To guess from the previous incarnation of this code,
;; each argument is assumed to be a float, bigfloat, integer, or Maxima rational.
;; Convert Maxima rationals to Lisp rationals to make them comparable to others.

(defun rgrp (x y)
  (when (or ($bfloatp x) ($bfloatp y))
    (setq
          x (let (($float2bf t))
              (declare (special $float2bf))
              (cadr ($bfloat (sub x y))))
          y 0))
  (if (not (numberp x))
    (setq x (/ (cadr x) (caddr x))))
  (if (not (numberp y))
    (setq y (/ (cadr y) (caddr y))))
  (cond
    ((> x y) '$pos)
    ((> y x) '$neg)
    (t '$zero)))

(defun mcons (x l)
  (cons (car l) (cons x (cdr l))))

(defun flip (s)
  (cond ((eq '$pos s) '$neg)
	((eq '$neg s) '$pos)
	((eq '$pz s) '$nz)
	((eq '$nz s) '$pz)
	(t s)))

(defun strongp (x y)
  (cond ((eq '$pnz y))
	((eq '$pnz x) nil)
	((member y '($pz $nz $pn) :test #'eq))))

(defun weak-sign-meet (x y)
  "The sign that X and Y both allow, if they are two different ones of the
  weak signs $PZ, $NZ and $PN, as $ZERO for $PZ and $NZ. Otherwise NIL."
  (and (member x '($pz $nz $pn))
       (member y '($pz $nz $pn))
       (not (eq x y))
       (sign-label-meet x y)))

(defun munformat (form)
  (if (atom form)
      form
      (cons (caar form) (mapcar #'munformat (cdr form)))))

(defun declaration-inconsistent-p (var prop)
  (let ((prop2 (assoc prop *inconsistent-declarations* :test #'eq)))
    (or (falsep (list 'kind var prop))
        (and prop2 (truep (list 'kind var (cdr prop2)))))))

(defun declarekind (var prop)	; This function is for $DECLARE to use.
  (cond
    ((truep (list 'kind var prop))
     t)
    ((declaration-inconsistent-p var prop)
     (merror (intl:gettext "declare: inconsistent declaration ~:M")
                           `(($declare) ,var ,prop)))
    (t
     (mkind var prop)
     t)))

;;;  These functions reformat expressions to be stored in the data base.

;; Return a list of all the atoms in X that aren't either numbers or constants
;; whose numerical value we know.
(defun unknown-atoms (x)
  (let (($listconstvars t))
    (remove-if (lambda (sym) (mget sym '$numer))
               (cdr ($listofvars x)))))

;; Rewrite X = a^b to a simpler expression that has the same sign:
;; If b is odd, or b = n/d with n and d odd, remove the exponent, e.g. x^3 and
;; x^(3/d) become x. Don't replace b by n for an even n: a^(2/d) has the sign
;; of a^2, but %i^2 is -1, so leave that to SIGN-MEXPT.
;; The n/d case does not hold in complex mode with domain : complex, where an
;; odd root is the principal branch and does not have the sign of its argument.
;; (-8)^(1/3) is 1+sqrt(3)*%i, not -2. Only sign queries are excused: COMPSPLT
;; also canonicalizes facts for ASSUME and FORGET, which run in real mode, and
;; those two must agree on the form they store and look up even if $DOMAIN
;; changes in between.
;; If b has a negative sign, return a^-b, e.g. 1/x^a becomes x^a.
;; Otherwise, do nothing (return X unmodified).
(defun rewrite-mexpt-retaining-sign (x)
  (if (mexptp x)
    (let ((base (cadr x)) (exponent (caddr x)))
      (cond 
        ((or (eq (evod exponent) '$odd)
             (and (not (and *compsplt-for-sign* (eq $domain '$complex)))
                  ;; A denominator of 1 means b is not a quotient, so don't
                  ;; bother EVOD with it.
                  (multiple-value-bind (num denom) (with-default-quotient-dispflags
                                                     (num-denom-split exponent))
                    (and (not (eql denom 1))
                         (eq (evod denom) '$odd)
                         (eq (evod num) '$odd)))))
         base)
        ((negp exponent) (inv x))
        (t x)))
    x))

;; COMPSPLT
;;
;; Split X into (values LHS RHS) so that X>0 <=> LHS > RHS. This is supposed to
;; be a canonical form for X that can be stored in the database and then looked
;; up in future.
;;
;; This uses two worker routines: COMPSPLT-SINGLE and COMPSPLT-GENERAL. The
;; former assumes that X only contains one symbol whose value is not known (eg not %e,
;; %pi etc.). The latter tries to deal with arbitrary collections of variables.
(defun compsplt (x)
  (multiple-value-bind (lhs rhs) 
    (cond
      ((or (atom x) (atom (car x))) (values x 0))
      ((null (cdr (unknown-atoms x))) (compsplt-single x))
      (t (compsplt-general x)))
	(let ((swapped nil))
	  ;; If lhs is zero, swap lhs and rhs to make the following code simpler.
	  ;; Remember that they were swapped to swap them back afterwards.
      (when (equal lhs 0)
        (setq lhs rhs rhs 0 swapped t))
      ;; If LHS is a lone power that REWRITE-MEXPT-RETAINING-SIGN changes,
      ;; split the result from scratch, so that (x+1)^3>0 becomes x>-1, as
      ;; x+1>0 does, and 0>(x+1)^3 becomes -1>x, as 0>x+1 does.
      (when (and (equal rhs 0) (mexptp lhs))
        (let ((new (rewrite-mexpt-retaining-sign lhs)))
          (unless (eq new lhs)
            (return-from compsplt (compsplt (if swapped (neg new) new))))))
      (when (equal rhs 0)
	    ;; Rewrite mexpts in factors so that e.g. x^3/y>0 becomes x*y>0. */
	    (setq lhs
		  (if (mtimesp lhs)
		    (cons (car lhs) (mapcar #'rewrite-mexpt-retaining-sign (cdr lhs)))
			(rewrite-mexpt-retaining-sign lhs))))
	  ;; Undo swapping lhs and rhs.
	  (if swapped
	    (values rhs lhs)
        (values lhs rhs)))))

(defun compsplt-single (x)
  (do ((exp (list x 0)) (success nil))
      ((or success (symbols (cadr exp))) (values (car exp) (cadr exp)))
    (cond ((atom (car exp)) (setq success t))
	  ((eq (caaar exp) 'mplus)  (setq exp (splitsum exp)))
	  ((eq (caaar exp) 'mtimes) (setq exp (splitprod exp)))
	  (t (setq success t)))))

(defun compsplt-general (x)
  ;; Let compsplt-single work on it first to treat constant factors/terms.
  (multiple-value-bind (lhs rhs) (compsplt-single x) (setq x (sub lhs rhs)))
  (cond
    ;; If x is an atom or a single level list then we won't change it any.
    ((or (atom x) (atom (car x)))
     (values x 0))
    ;; If x is a negative expression but not a sum, then get rid of the
    ;; negative sign.
    ((negp x) (values 0 (neg x)))
    ;; If x is not a sum, or is a sum with more than 2 terms, or has some
    ;; symbols common to both summands, then do nothing.
    ((or (cdddr x)
         (not (eq (caar x) 'mplus))
         (intersect* (symbols (cadr x)) (symbols (caddr x))))
     (values x 0))
    ;; -x + y gives (y, x)
    ((and (or (negp (cadr x)) (mnump (cadr x)))
          (not (negp (caddr x))))
     (values (caddr x) (neg (cadr x))))
    ;; x - y gives (x, y)
    ((and (not (negp (cadr x)))
          (or (negp (caddr x)) (mnump (caddr x))))
     (values (cadr x) (neg (caddr x))))
    ;; - x - y gives (0, x+y)
    ((and (negp (cadr x)) (negp (caddr x)))
     (values 0 (neg x)))
    ;; Give up! (x, 0)
    (t
     (values x 0))))

(defun negp (x)
  (and (mtimesp x) (mnegp (cadr x))))

(defun splitsum (exp)
  (do ((llist (cdar exp) (cdr llist))
       (lhs1 (car exp))
       (rhs1 (cadr exp)))
      ((null llist)
       (if (mplusp lhs1) (setq success t))
       (list lhs1 rhs1))
    (cond ((member '$inf llist :test #'eq)
	   (setq rhs1 (add2 '$inf (sub* rhs1 (addn llist t)))
		 lhs1 (add2 '$inf (sub* lhs1 (addn llist t)))
		 llist nil))
	  ((member '$minf llist :test #'eq)
	   (setq rhs1 (add2 '$minf (sub* rhs1 (addn llist t)))
		 lhs1 (add2 '$minf (sub* lhs1 (addn llist t)))
		 llist nil))
	  ((null (symbols (car llist)))
	   (setq lhs1 (sub lhs1 (car llist))
		 rhs1 (sub rhs1 (car llist)))))))

(defun splitprod (exp)
  (do ((flipsign)
       (lhs1 (car exp))
       (rhs1 (cadr exp))
       (llist (cdar exp) (cdr llist))
       (sign)
       (minus)
       (evens)
       (odds))
      ((null llist)
       (if (mtimesp lhs1) (setq success t))
       (cond (flipsign
              (setq success t)
              (list rhs1 lhs1))
	     (t (list lhs1 rhs1))))
    (when (null (symbols (car llist)))
      (sign (car llist))
      (if (eq sign '$neg) (setq flipsign (not flipsign)))
      (if (member sign '($pos $neg) :test #'eq)
	  (setq lhs1 (div lhs1 (car llist)) 
	        rhs1 (div rhs1 (car llist)))))))

(defun symbols (x)
  (let (($listconstvars %initiallearnflag))
    (cdr ($listofvars x))))

;; %initiallearnflag is only necessary so that %PI, %E, etc. can be LEARNed.

(defun initialize-numeric-constant (c)
  (let ((context '$global) (%initiallearnflag t))
    ;; C equals its numerical value only approximately, and signs ignore that
    ;; fact while *EXACT-SIGNS* is true. Every constant in
    ;; *BUILTIN-NUMERIC-CONSTANTS* is positive.
    (let ((*approximate-fact* t))
      (learn `((mequal) ,c ,(mget c '$numer)) t))
    (learn `((mgreaterp) ,c 0) t)))

(defun initialize-zeroab (c)
  "Adds database assumptions for $zeroa and $zerob to the global context"
  (let ((context '$global) (%initiallearnflag t))
    (cond
      ((eq c '$zeroa)
        (learn `((mgreaterp) $zeroa 0) t)
        ;; The following line is still commented out, because it causes a
        ;; stack overflow in this test from rtestint.mac:
        ;; assume(l > 0, x > 0)$
        ;; integrate(integrate((acos(x/l)+acos(y/l)-%pi/2)/(2*%pi),y,0,sqrt(l^2-x^2)),x,0,l);
        ;(learn `((mlessp) $zeroa ,+least-positive-flonum+) t)
        )
      ((eq c '$zerob)
        (learn `((mlessp) $zerob 0) t)
        ;; See above.
        ;(learn `((mgreaterp) $zerob ,+least-negative-flonum+) t)
        ))))

(eval-when (:load-toplevel :execute)
 (let ((context '$global))
  (mapc #'true*
	'(;; Even and odd numbers partition the integers.
	  (par ($even $odd) $integer)

      ;; Integers are rationals.
	  (kind $integer $rational)
      
      ;; Irrationals are nonintegers.
      (kind $irrational $noninteger)
      
      ;; Rationals and irrationals partition the reals.
	  (par ($rational $irrational) $real)
	  
	  ;; Imaginary numbers are complex and nonintegers
      ;; (Maxima doesn't seem to think of zero as an imaginary number).
	  (kind $imaginary $complex)
      (kind $imaginary $noninteger)
      
      ;; Declarations for constants
      (kind $%i       $imaginary)
      (kind $%e       $irrational)
      (kind $%pi      $irrational)
      (kind $%gamma   $noninteger) ; when proven irrational,
      (kind $%gamma   $real)       ; replace with a single $irrational
      (kind $%phi     $irrational)
      (kind $%catalan $noninteger) ; when proven irrational,
      (kind $%catalan $real)       ; replace with a single $irrational
	  
      ;; Declarations for functions
	  (kind %log $increasing)
      (kind mabs $evenfun)
      (kind %signum $oddfun)
      (kind %sin $oddfun)
      (kind %cos $evenfun)
      (kind %tan $oddfun)
      (kind %csc $oddfun)
      (kind %sec $evenfun)
      (kind %cot $oddfun)
	  (kind %asin $increasing) (kind %asin $oddfun)
	  (kind %atan $increasing) (kind %atan $oddfun)
	  (kind $delta $evenfun)
	  (kind %sinh $increasing) (kind %sinh $oddfun)
	  (kind %cosh $posfun)     (kind %cosh $evenfun)
	  (kind %tanh $increasing) (kind %tanh $oddfun)
	  (kind %coth $oddfun)
	  (kind %csch $oddfun)
	  (kind %sech $evenfun) (kind %sech $posfun)
      (kind %erfc $posfun)
	  (kind %asinh $increasing) (kind %asinh $oddfun)
	  ;; It would be nice to say %acosh is $posfun, but then
	  ;; assume(xn<0); abs(acosh(xn)) -> acosh(xn), which is wrong
	  ;; since acosh(xn) is complex.
	  (kind %acosh $increasing) (kind %acosh $complex)
	  (kind %atanh $increasing) (kind %atanh $oddfun)
	  (kind $li $complex)
	  (kind %lambert_w $complex)
	  (kind %generalized_lambert_w $complex)
	  (kind %hankel_1 $complex)
	  (kind %hankel_2 $complex)
	  (kind %inverse_jacobi_sn $complex) (kind %inverse_jacobi_cn $complex)
	  (kind %inverse_jacobi_dn $complex) (kind %inverse_jacobi_ns $complex)
	  (kind %inverse_jacobi_nc $complex) (kind %inverse_jacobi_nd $complex)
	  (kind %inverse_jacobi_sc $complex) (kind %inverse_jacobi_sd $complex)
	  (kind %inverse_jacobi_cs $complex) (kind %inverse_jacobi_ds $complex)
	  (kind %inverse_jacobi_cd $complex) (kind %inverse_jacobi_dc $complex)
	  (kind %cabs $real)
	  (kind %cabs $evenfun))))

  ;; Create an initial context for the user which is a subcontext of $global.
  ($newcontext '$initial))
