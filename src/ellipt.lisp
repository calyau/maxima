;;; -*-  Mode: Lisp; Package: Maxima; Syntax: Common-Lisp; Base: 10-*- ;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;     The data in this file contains enhancements.                   ;;;;;
;;;                                                                    ;;;;;
;;;  Copyright (c) 1984,1987 by William Schelter,University of Texas   ;;;;;
;;;     All rights reserved                                            ;;;;;
;;;                                                                    ;;;;;
;;;  Copyright (c) 2001 by Raymond Toy.  Replaced everything and added ;;;;;
;;;     support for symbolic manipulation of all 12 Jacobian elliptic  ;;;;;
;;;     functions and the complete and incomplete elliptic integral    ;;;;;
;;;     of the first, second and third kinds.                          ;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(in-package :maxima)
;;(macsyma-module ellipt)

;;;
;;; Jacobian elliptic functions and elliptic integrals.
;;;
;;; References:
;;;
;;; [1] Abramowitz and Stegun
;;; [2] Lawden, Elliptic Functions and Applications, Springer-Verlag, 1989
;;; [3] Whittaker & Watson, A Course of Modern Analysis
;;;
;;; We use the definitions from Abramowitz and Stegun where our
;;; sn(u,m) is sn(u|m).  That is, the second arg is the parameter,
;;; instead of the modulus k or modular angle alpha.
;;;
;;; Note that m = k^2 and k = sin(alpha).
;;;

;;;
;;; Routines for computing the basic elliptic functions sn, cn, and dn.
;;;
;;;
;;; A&S gives several methods for computing elliptic functions
;;; including the AGM method (16.4) and ascending and descending Landen
;;; transformations (16.12 and 16.14).  The latter are actually quite
;;; fast, only requiring simple arithmetic and square roots for the
;;; transformation until the last step.  The AGM requires evaluation of
;;; several trigonometric functions at each stage.
;;;
;;; However, the Landen transformations appear to have some round-off
;;; issues.  For example, using the ascending transform to compute cn,
;;; cn(100,.7) > 1e10.  This is clearly not right since |cn| <= 1.
;;;

;;; All the routines in the BIGFLOAT package are collected here.
;;; These functions compute numerical results for the elliptic
;;; functions and integrals.
(in-package #:bigfloat)

(declaim (inline descending-transform))

;; Landen descending transform (Gauss' transform).
(defun descending-transform (u m root-m1)
  ;; A&S 16.12.1 (https://dlmf.nist.gov/22.7.E1).  ROOT-M1 is
  ;; sqrt(1-m).  Return v = u/(1+sqrt(mu)), mu, sqrt(mu), and
  ;; sqrt(1-mu).
  ;;
  ;; Don't calculate mu first, as given in 16.12.1.  We should
  ;; calculate sqrt(mu) = (1-sqrt(m1))/(1+sqrt(m1)), and then compute
  ;; mu = sqrt(mu)^2.  If we calculate mu first, sqrt(mu) loses
  ;; information when m or m1 is complex.
  ;;
  ;; When |sqrt(m1)| > 1/2, sqrt(mu) is computed as m/(1+sqrt(m1))^2
  ;; instead, which avoids the cancellation in 1-sqrt(m1) for small m.
  ;; Otherwise m is near 1 and has an absolute error that is large
  ;; relative to m1, so sqrt(mu) is computed from ROOT-M1 alone.
  ;; sqrt(1-mu) is computed as 2*sqrt(sqrt(m1))/(1+sqrt(m1)), without
  ;; the cancellation in 1-mu when m is near 1.
  (let* ((den (+ 1 root-m1))
	 (root-mu (if (<= (* 2 (abs root-m1)) 1)
		      (/ (- 1 root-m1) den)
		      (/ m (* den den))))
	 (mu (* root-mu root-mu))
	 (v (/ u (1+ root-mu))))
    (values v mu root-mu (/ (* 2 (sqrt root-m1)) den))))


(defun descending-base-p (u m)
  ;; True if m is small enough to stop the descending transformation.
  ;; By A&S 16.13.1 (https://dlmf.nist.gov/22.10.E4), 16.13.2
  ;; (https://dlmf.nist.gov/22.10.E5), and 16.13.3
  ;; (https://dlmf.nist.gov/22.10.E6):
  ;;
  ;;   sn(u|m) = sin(u) - m/4*(u-sin(u)*cos(u))*cos(u) + O(m^2)
  ;;   cn(u|m) = cos(u) + m/4*(u-sin(u)*cos(u))*sin(u) + O(m^2)
  ;;   dn(u|m) = 1 - 1/2*m*sin^2(u) + O(m^2)
  ;;
  ;; Relative to sin(u) and cos(u), the terms with sin(u)*cos(u) are
  ;; m/4*cos(u)^2 and m/4*sin(u)^2, which grow like
  ;; exp(2*abs(imagpart(u))) relative to sin(u) or cos(u).  The terms
  ;; with u shift the phase by about m*u/4, less than the rounding
  ;; error in u when abs(m) < eps.  For dn, the error is m/2*sin(u)^2,
  ;; which grows like m*exp(2*|y|)/8, which is still covered by the
  ;; test.
  (and (< (abs m) (epsilon u))
       (or (realp u)
	   (zerop m)
	   (< (abs m)
              (* (epsilon u)
                 (exp (* -2 (abs (imagpart u)))))))))

(defun jacobi-arg-halvings (u m)
  ;; Return the number of times, n, that u is halved before using the
  ;; descending Landen transformation; sn, cn, and dn at u are then
  ;; obtained by doubling the argument n times.
  ;;
  ;; The descending Landen transformation ends with sin(v) and cos(v),
  ;; where v = u/prod(1+sqrt(mu)) = pi*u/(2*K(m)), since K(m) =
  ;; pi/2*prod(1+sqrt(mu)).  The next step squares sin(v), which is
  ;; about exp(abs(imagpart(v)))/2, so with doubles it overflows when
  ;; abs(imagpart(v)) exceeds about log(most-positive-double-float)/2.
  ;; Until then the transformation is accurate, so u is halved only
  ;; when abs(imagpart(v)) exceeds half of that, and then just enough
  ;; times to bring it below.  For real u and real m, v is real, so we
  ;; don't need to do halvings either.
  ;;
  ;; Bigfloats have no exponent limit, so sin(v) cannot overflow and u is
  ;; never halved.
  ;;
  ;; K(m) is expensive for complex m, so first use a cheap upper bound
  ;; for abs(imagpart(v)).  K(m) = pi/(2*agm(1, sqrt(1-m))), and each
  ;; step of the AGM is no larger in modulus than the larger of its
  ;; arguments, so abs(agm(1, sqrt(1-m))) <= max(1, sqrt(abs(1-m))).
  ;; Then
  ;;
  ;;   abs(imagpart(v)) <= abs(u)*max(1, sqrt(abs(1-m))).
  ;;
  ;; K(m) is computed only when this bound exceeds the limit.
  (let ((limit (/ (cl:log most-positive-double-float) 4)))
    (if (or (and (realp u) (realp m))
	    (not (and (cl:numberp u) (cl:numberp m)))
	    (<= (* (abs u) (max 1 (sqrt (abs (- 1 m))))) limit))
	0
	(let ((y (* (float pi 1d0)
		    (abs (imagpart (/ u (* 2 (bf-elliptic-k m))))))))
	  (if (<= y limit)
	      0
	      (values (ceiling (cl:log (/ y limit) 2))))))))

;; sn(u|m) for m /= 1.  ROOT-M1 is sqrt(1-m).
(defun descending-landen-sn (u m root-m1)
  (cond
    ((descending-base-p u m)
     ;; A&S 16.13.1 (https://dlmf.nist.gov/22.10.E4)
     (sin u))
    (t
     ;; A&S 16.12.2 (https://dlmf.nist.gov/22.7.E2):
     ;;
     ;;   sn(u|m) = (1+sqrt(mu))*sn(v|mu)/(1+sqrt(mu)*sn^2(v|mu)).
     (multiple-value-bind (v mu root-mu root-mu1)
	 (descending-transform u m root-m1)
       (let ((s (descending-landen-sn v mu root-mu1)))
	 (/ (* (1+ root-mu) s)
	    (1+ (* root-mu s s))))))))

;; sn(u|m), cn(u|m), and dn(u|m) for m /= 1.  ROOT-M1 is sqrt(1-m).
(defun descending-landen-sn-cn-dn (u m root-m1)
  (cond
    ((descending-base-p u m)
     ;; A&S 16.13.1 (https://dlmf.nist.gov/22.10.E4) to 16.13.3
     ;; (https://dlmf.nist.gov/22.10.E6), dropping the linear (and
     ;; higher) terms in m.
     (values (sin u) (cos u) 1))
    (t
     ;; A&S 16.12.2 (https://dlmf.nist.gov/22.7.E2):
     ;;
     ;;   sn(u|m) = (1+sqrt(mu))*sn(v|mu)/(1+sqrt(mu)*sn^2(v|mu)).
     ;;
     ;; A&S 16.12.3 (https://dlmf.nist.gov/22.7.E3) for cn:
     ;;
     ;;   cn(u|m) = cn(v|mu)*dn(v|mu)/(1+sqrt(mu)*sn^2(v|mu))
     ;;
     ;; A&S 16.12.4 (https://dlmf.nist.gov/22.7.E4) for dn:
     ;;
     ;;   dn(u|m) = (dn^2(v|mu) - (1-sqrt(mu)))/((1+sqrt(mu))-dn^2(v|mu))
     ;;
     ;; Using dn^2(v|mu) = 1-mu*sn^2(v|mu), we get
     ;;
     ;;   dn(u|m) = (1-p)/(1+p)
     ;;
     ;; where p = sqrt(mu)*sn^2(v|mu).
     (multiple-value-bind (v mu root-mu root-mu1)
	  (descending-transform u m root-m1)
	(multiple-value-bind (s c d)
	    (descending-landen-sn-cn-dn v mu root-mu1)
	  ;; A&S 16.12.2 to 16.12.4
	  (let* ((p (* root-mu s s))
		 (den (1+ p)))
	    (values (/ (* (1+ root-mu) s) den)
		    (/ (* c d) den)
		    ;; 1-p cancels when p is near 1, which happens
		    ;; when m is near 1 and u is near an odd multiple
		    ;; of K(m), where sn(v|mu) is near 1.  Then use
		    ;; 1-p = 1-sqrt(mu)*sn^2 = 1-sqrt(mu)*(1-cn^2) =
		    ;; (1-sqrt(mu)) + sqrt(mu)*cn^2, where 1-sqrt(mu)
		    ;; = 2*sqrt(m1)/(1+sqrt(m1)).
		    (/ (if (< (* 2 (abs p)) 1)
			   (- 1 p)
			   (+ (/ (* 2 root-m1) (+ 1 root-m1))
			      (* root-mu c c)))
		       den))))))))

;; sn(u|m), cn(u|m), and dn(u|m) for m /= 1, computed at u/2^n and
;; doubled n times.  ROOT-M1 is sqrt(1-m).
(defun descending-landen-duplication (u m root-m1 n)
  ;; DLMF 22.8.1 to 22.8.3 with v = u:
  ;;
  ;;   sn(2*u|m) = 2*s*c*d/(1-m*s^4)
  ;;   cn(2*u|m) = (c^2-s^2*d^2)/(1-m*s^4)
  ;;   dn(2*u|m) = (d^2-m*s^2*c^2)/(1-m*s^4)
  ;;
  ;; where s = sn(u|m), c = cn(u|m), and d = dn(u|m).
  ;;
  ;; Rounding errors that move s, c, and d off the curves s^2+c^2 = 1
  ;; and m*s^2+d^2 = 1 are multiplied by about 1/abs(1-m*s^4) at each
  ;; step.  For m near 1, s is near 1 or -1 for most of a period, so
  ;; this can be 100 or more per step instead of 2.  After each step,
  ;; s and c are therefore divided by sqrt(s^2+c^2), and d is corrected
  ;; by one Newton step for m*s^2+d^2 = 1.
  ;;
  ;; This is done only when abs(s) <= 2.  Near a pole s and c are large,
  ;; s^2+c^2 = 1 cancels, and the correction would destroy an accurate
  ;; result.  There 1-m*s^4 is large and no correction is needed.
  ;; Likewise d is corrected only when abs(d) >= 1/1000: near a zero of
  ;; dn, m*s^2+d^2-1 cancels and dividing by d would magnify the
  ;; rounding error.
  ;;
  ;; Use scale-float on the real and imaginary parts of u to compute
  ;; u/2^n accurately, taking care not to convert real numbers to
  ;; complex numbers.
  (let ((scaled-u
          (if (complexp u)
              (complex (scale-float (realpart u) (- n))
                       (scale-float (imagpart u) (- n)))
              (scale-float u (- n)))))
    (multiple-value-bind (s c d)
        (descending-landen-sn-cn-dn scaled-u
                                    m root-m1)
      (dotimes (k n)
        (let* ((s2 (* s s))
	       (c2 (* c c))
	       (d2 (* d d))
	       (den (- 1 (* m s2 s2))))
	  (psetf s (/ (* 2 s c d) den)
	         c (/ (- c2 (* s2 d2)) den)
	         d (/ (- d2 (* m s2 c2)) den))
	  (when (<= (abs s) 2)
	    (let ((r (sqrt (+ (* s s) (* c c)))))
	      (setf s (/ s r)
		    c (/ c r))
	      (when (>= (abs d) 1/1000)
		(setf d (- d (/ (+ (* m s s) (* d d) -1) (* 2 d)))))))))
      (values s c d))))

;; sn(u|m) for m /= 1.  ROOT-M1 is sqrt(1-m).  When u is large, u is
;; halved first and the result doubled.
(defun elliptic-sn-descending (u m root-m1)
  (if (zerop (jacobi-arg-halvings u m))
      (descending-landen-sn u m root-m1)
      (values (elliptic-sn-cn-dn-descending u m root-m1))))

;; sn(u|m), cn(u|m), and dn(u|m) for m /= 1.  ROOT-M1 is sqrt(1-m).
;; When u is large, u is halved first and the results doubled.
(defun elliptic-sn-cn-dn-descending (u m root-m1)
  (let ((n (jacobi-arg-halvings u m)))
    (if (and (plusp n) (> (realpart m) 1/2))
	;; The doubling is unstable for m near 1, roughly when 3/4 <=
	;; realpart(m) <= 9/4 and abs(imagpart(m)) <= 1, and correcting s,
	;; c, and d after each step is not enough when m is very close to
	;; 1.  So use Jacobi's imaginary transformation (A&S 16.20.1 to
	;; 16.20.3, https://dlmf.nist.gov/22.6.T1):
	;;
	;;   sn(u|m) = -i*sc(i*u|1-m)
	;;   cn(u|m) = nc(i*u|1-m)
	;;   dn(u|m) = dc(i*u|1-m)
	;;
	;; realpart(1-m) < 1/2, where the doubling is stable.
	(let ((iu (* #c(0 1) u))
	      (m1 (- 1 m)))
	  (multiple-value-bind (s c d)
	      (descending-landen-duplication iu m1 (sqrt m)
					     (jacobi-arg-halvings iu m1))
	    (values (* #c(0 -1) (/ s c))
		    (/ c)
		    (/ d c))))
	(descending-landen-duplication u m root-m1 n))))

(defun sn (u m)
  (cond ((zerop m)
	 ;; jacobi_sn(u,0) = sin(u).  Should we use A&S 16.13.1 if m
	 ;; is small enough?
	 ;;
	 ;; sn(u,m) = sin(u) - 1/4*m(u-sin(u)*cos(u))*cos(u)
	 (sin u))
	((= m 1)
	 ;; jacobi_sn(u,1) = tanh(u).  Should we use A&S 16.15.1 if m
	 ;; is close enough to 1?
	 ;;
	 ;; sn(u,m) = tanh(u) + 1/4*(1-m)*(sinh(u)*cosh(u)-u)*sech(u)^2
	 (tanh u))
	((and (realp m) (> m 1))
	 ;; A&S 16.11.1: sn(u|m) = sn(sqrt(m)*u|1/m)/sqrt(m)
	 (let ((root-m (sqrt m)))
	   (/ (elliptic-sn-descending (* root-m u) (/ m) (sqrt (/ (- m 1) m)))
	      root-m)))
	((and (realp m) (minusp m))
	 ;; A&S 16.10.2 (https://dlmf.nist.gov/22.17.E6):
         ;;
         ;;   sn(u|m) = sn(v|mu)/(sqrt(1-m)*dn(v|mu)),
         ;;
         ;; where v = sqrt(1-m)*u and mu = -m/(1-m).  sqrt(1-mu) =
         ;; 1/sqrt(1-m).
	 (let ((root (sqrt (- 1 m))))
	   (multiple-value-bind (s c d)
	       (elliptic-sn-cn-dn-descending (* root u) (/ (- m) (- 1 m)) (/ root))
	     (declare (ignore c))
	     (/ s (* root d)))))
	(t
	 (elliptic-sn-descending u m (sqrt (- 1 m))))))

(defun dn (u m)
  (cond ((zerop m)
	 ;; jacobi_dn(u,0) = 1.  Should we use A&S 16.13.3
	 ;; (https://dlmf.nist.gov/22.10.E6) for small m?
	 ;;
	 ;;   dn(u,m) = 1 - 1/2*m*sin(u)^2
	 1)
	((= m 1)
	 ;; jacobi_dn(u,1) = sech(u).  Should we use A&S 16.15.3
	 ;; (https://dlmf.nist.gov/22.10.E9) if m is close enough to
	 ;; 1?
	 ;;
	 ;;   dn(u,m) = sech(u) + 1/4*(1-m)*(sinh(u)*cosh(u)+u)*tanh(u)*sech(u)
	 (/ (cosh u)))
	((and (realp m) (> m 1))
	 ;; A&S 16.11.4 (https://dlmf.nist.gov/22.17.E4):
         ;;
         ;;   dn(u|m) = cn(sqrt(m)*u|1/m)
         (multiple-value-bind (s c d)
             (elliptic-sn-cn-dn-descending (* (sqrt m) u)
                                           (/ m)
					   (sqrt (/ (- m 1) m)))
           (declare (ignore s d))
           c))
	((and (realp m) (minusp m))
	 ;; A&S 16.10.4 (https://dlmf.nist.gov/22.17.E8):
         ;;
         ;;   dn(u|m) = 1/dn(v|mu),
         ;;
         ;; where v = sqrt(1-m)*u and mu = -m/(1-m).  sqrt(1-mu) =
         ;; 1/sqrt(1-m).
	 (let ((root (sqrt (- 1 m))))
	   (/ (nth-value 2 (elliptic-sn-cn-dn-descending (* root u)
							 (/ (- m) (- 1 m))
							 (/ root))))))
	((not (and (realp u) (realp m) (< m 8/9)))
	 ;; dn is computed from one step of the descending transformation,
	 ;; A&S 16.12.4 (https://dlmf.nist.gov/22.7.E4),
	 ;;
	 ;;   dn(u|m) = (1-p)/(1+p),  p = sqrt(mu)*sn(v|mu)^2,
	 ;;
	 ;; with v = u/(1+sqrt(mu)) and sqrt(mu) =
	 ;; (1-sqrt(1-m))/(1+sqrt(1-m)).  For real u and 0 <= m < 8/9,
	 ;; sqrt(mu) < 1/2, so 0 <= p < 1/2 and 1-p cannot cancel; the
	 ;; branch below then needs only sn.  Otherwise 1-p can cancel,
	 ;; for example when m is near 1 and u is near an odd multiple of
	 ;; K(m).
         (multiple-value-bind (s c d)
	     (elliptic-sn-cn-dn-descending u m (sqrt (- 1 m)))
           (declare (ignore s c))
           d))
	(t
	 ;; A&S 16.12.4 (https://dlmf.nist.gov/22.7.E4), as above.
	 ;; This is also the Gauss transformation of
	 ;; http://functions.wolfram.com/09.29.16.0013.01.
	 (multiple-value-bind (v mu root-mu root-mu1)
	     (descending-transform u m (sqrt (- 1 m)))
	   (let* ((s (elliptic-sn-descending v mu root-mu1))
		  (p (* root-mu s s)))
	     (/ (- 1 p)
		(+ 1 p)))))))

(defun cn (u m)
  (cond ((zerop m)
	 ;; jacobi_cn(u,0) = cos(u).  Should we use A&S 16.13.2
	 ;; (https://dlmf.nist.gov/22.10.E5) for small m?
	 ;;
	 ;; cn(u,m) = cos(u) + 1/4*m*(u-sin(u)*cos(u))*sin(u)
	 (cos u))
	((= m 1)
	 ;; jacobi_cn(u,1) = sech(u).  Should we use A&S 16.15.2
	 ;; (https://dlmf.nist.gov/22.10.E8) if m is close enough to
	 ;; 1?
	 ;;
	 ;; cn(u,m) = sech(u) - 1/4*(1-m)*(sinh(u)*cosh(u)-u)*tanh(u)*sech(u)
	 (/ (cosh u)))
	((and (realp m) (> m 1))
	 ;; A&S 16.11.3 (https://dlmf.nist.gov/22.17.E3):
         ;;
         ;;   cn(u|m) = dn(sqrt(m)*u|1/m)
         (multiple-value-bind (s c d)
             (elliptic-sn-cn-dn-descending (* (sqrt m) u)
                                           (/ m)
					   (sqrt (/ (- m 1) m)))
           (declare (ignore s c))
           d))
	((and (realp m) (minusp m))
	 ;; A&S 16.10.3 (https://dlmf.nist.gov/22.17.E7):
         ;;
         ;;   cn(u|m) = cn(v|mu)/dn(v|mu),
         ;;
         ;; where v = sqrt(1-m)*u and mu = -m/(1-m).  sqrt(1-mu) =
         ;; 1/sqrt(1-m).
	 (let ((root (sqrt (- 1 m))))
	   (multiple-value-bind (s c d)
	       (elliptic-sn-cn-dn-descending (* root u) (/ (- m) (- 1 m)) (/ root))
	     (declare (ignore s))
	     (/ c d))))
	(t
         (multiple-value-bind (s c d)
             (elliptic-sn-cn-dn-descending u m (sqrt (- 1 m)))
           (declare (ignore s d))
           c))))


;; Arithmetic-Geometric Mean algorithm for real or complex numbers.
;; See https://dlmf.nist.gov/22.20.ii.
;;
;; Do not use this for computing jacobi sn.  It loses some 7 digits of
;; accuracy for sn(1+%i,0.7).
(let ((an (make-array 100 :fill-pointer 0))
      (bn (make-array 100 :fill-pointer 0))
      (cn (make-array 100 :fill-pointer 0)))
  ;; Instead of allocating these array anew each time, we'll reuse
  ;; them and allow them to grow as needed.
  (defun agm (a0 b0 c0 tol)
    "Arithmetic-Geometric Mean algorithm for real or complex a0, b0, c0.
    Algorithm continues until |c[n]| <= tol."

    ;; DLMF (https://dlmf.nist.gov/22.20.ii) says for any real or
    ;; complex a0 and b0, b0/a0 must not be real and negative.  Let's
    ;; check that.
    (let ((q (/ b0 a0)))
      (when (and (= (imagpart q) 0)
                 (minusp (realpart q)))
        (error "Invalid arguments for AGM:  ~A ~A~%" a0 b0)))
    (let ((nd (max (* 2 (ceiling (log (- (log tol 2))))) 8)))
      ;; DLMF (https://dlmf.nist.gov/22.20.ii) says that |c[n]| <=
      ;; C*2^(-2^n), for some constant C.  Solve C*2^(-2^n) = tol to
      ;; get n = log(log(C/tol)/log(2))/log(2).  Arbitrarily assume C
      ;; is one to get n = log(-(log(tol)/log(2)))/log(2).  Thus, the
      ;; approximate number of term needed is n =
      ;; 1.44*log(-(1.44*log(tol))).  Round to 2*log(-log2(tol)).
      (setf (fill-pointer an) 0
            (fill-pointer bn) 0
            (fill-pointer cn) 0)
      (vector-push-extend a0 an)
      (vector-push-extend b0 bn)
      (vector-push-extend c0 cn)

      (do ((k 0 (1+ k)))
          ((or (<= (abs (aref cn k)) tol)
               (>= k nd))
           (if (>= k nd)
               (error "Failed to converge")
               (values k an bn cn)))
        (vector-push-extend (/ (+ (aref an k) (aref bn k)) 2) an)
        ;; DLMF (https://dlmf.nist.gov/22.20.ii) has conditions on how
        ;; to choose the square root depending on the phase of a[n-1]
        ;; and b[n-1].  We don't check for that here.
        (vector-push-extend (sqrt (* (aref an k) (aref bn k))) bn)
        (vector-push-extend (/ (- (aref an k) (aref bn k)) 2) cn)))))


;; Compute Jacobi am for real or complex values of U and M.  The args
;; must be floats or bigfloat::bigfloats.  TOL is the tolerance used
;; by the AGM algorithm.  It is ignored if the AGM algorithm is not
;; used.
;;
;; Reference:  https://kensala.com/publications/Sala_TransformationsOfTheJacobianAmplitudeFunctionAndItsCalculationViaTheArithmeticGeometricMean_SiamJMathsAnalysis_20_1989.pdf
;;
;; See also doc/info/impl-notes/jacobi-am.texi.m4 for a more detailed
;; description of the algorithms used here.
;;
;; The main equation is 2.10:
;;
;;   am(z,m) = gd(%pi*z/(2*K')) +
;;     sum(gd(%pi*K/K'*(n + z/(2*K))) - gd(%pi*K/K'*(n - z/(2*K))), n, 1, inf)
;;
;; where gd(z) is the Gudermannian function.  This sum converges
;; throughout the complex plane except at the logarithmic branch
;; points z = 2*s*K + (2*t+1)*%i*K' where s and t are arbitrary
;; integers.
;;
;; The Gudermannian function is
;;
;;   gd(z) = a + %i*b
;;
;; where (2.11)
;;
;;   a = gd(x) + atan(csch(x)) - atan(cos(y)*csch(x))
;;   b = atanh(sin(y)*sech(x))
;;
;; and
;;
;;   gd(x) = 2*atan(tanh(x/2))
;;
;;
;; Note that this definition isn't defined for x = 0 (because of
;; csch(0)).  In this implementation, we use a different formulation.
;;
;; First 2*atan(tanh(x/2)) is identical to atan(sinh(x)).  This is
;; true because the derivative of both are equal and they have the same
;; value for x = 0.  Thus we have gd(x) + atan(csch(x)) =
;; atan(sinh(x)) + atan(csch(x)) = atan(sinh(x) + atan(1/sinh(x)) =
;; sign(sinh(x))*%pi/2 = sign(x)*%pi/2.
;;
;; Hence a = sign(x)*%pi/2 - atan(cos(y)*csch(x))
;;
;; But this is the same as atan2(sinh(x), cos(y)).
;;
;; This also makes the computation of a for small x more accurate.
;;
;; In Sala's formulation, we compute gd(A+w) - gd(A-w).  This loses
;; precision when A is large and w is small.  To fix this, we use
;;
;;   D = gd(A+w) - gd(A-w) = 2*atan(sinh(w) / cosh(A))
;;
;; Note that tan(gd(u)/2) = tanh(u/2).  Let a = (A + w)/2, b = (A -
;; w)/2, so that a - b = w and a + b = A.
;;
;; Let alpha = gd(A+w)/2 and beta = gd(A-w)/2.  Then
;;
;;   tan(alpha) = tanh(a), tan(beta) = tanh(b), D/2 = alpha-beta
;;
;; Then using the tan of differences formula:
;;
;;   tan(D/2) = (tanh(a) - tanh(b)) / (1 + tanh(a) * tanh(b)).
;;
;; Multiply top and bottom by cosh(a)*cosh(b):
;;
;;   tan(D/2) = (sinh(a)*cosh(b)-sinh(b)*cosh(a))/(sinh(a)*sinh(b)+cosh(a)*cosh(b))
;;            = sinh(a-b)/cosh(a+b)
;;            = sinh(w)/cosh(A)
;;
;; Thus D = 2*atan(sinh(w)/cosh(A)) for sinh(abs(w)) < cosh(abs(A)).
;; This is the condition used below to choose this formula or the full
;; difference formula.
;;
;; However, this proof is only for real m (real A).
(defun bf-jacobi-am (z m tol)
  "Compute Jacobi am(z,m) for real or complex values of Z and M.  TOL is
  the relative tolerance for convergence of the series.  It should be
  about (bigfloat:epsilon z) or so."
  (labels
      ((gd (z)
         ;; Eqn 2.11, with the real part written as atan2(sinh x, cos y)
         ;;
         ;; gd(z) = gd(x) + atan(csch(x)) - atan(cos(y)*csch(y))
         ;;          %i*(atanh(sin(y)*sech(y))
         ;;
         ;; See the derivation above for how the real part can be
         ;; rewritten as atan2(sinh(x), cos(y)).
         (let ((x (realpart z))
               (y (imagpart z)))
           (complex (atan (sinh x) (cos y))
                    (atanh (/ (sin y) (cosh x))))))
       (nome-series (tt q)
         ;; Fourier series in the nome q with tt = %pi*z/K.  Stop on
         ;; the bound 2*rho^n/n, since sin(n*tt) can be zero for some
         ;; n when later terms are not.  rho =
         ;; |q|*exp(abs(imagpart(tt))).  (See the derivation below for
         ;; the general case where we choose between the nome or Sala
         ;; series.)
         ;;
         ;; This should only be used for small m so q is small.
         ;;
         ;; See https://dlmf.nist.gov/22.16.E9:
         ;;
         ;;   am(x,k) = %pi/(2*K)*x + 2*sum(q^n*sin(2*n*zeta)/n/(1+q^(2*n)), n, 1, inf)
         ;;
         ;; where q = exp(-%pi*K'(m)/K(m)) and zeta = %pi*x/(2*K)
         ;;
         (if (zerop tt)
             tt
             (let ((rho (* (abs q) (exp (abs (imagpart tt))))))
               (do ((n 1 (1+ n))
                    (qn q (* qn q))
                    (bound rho (* bound rho))
                    (sum (/ tt 2)))
                   ((<= (* 2 bound) (* n tol (abs sum)))
                    sum)
                 (incf sum (/ (* 2 qn (sin (* n tt)))
                              (* n (+ 1 (* qn qn)))))))))
       (sala-series (w c)
         ;; Sala's series with w = c*z/(2*K), c = %pi*m*(K/K')
         (let ((sinh-w (sinh w))
               (abs-w (abs w)))
           (flet ((gd-diff (n)
                    (let ((a (* n c)))
                      (if (< abs-w (realpart a))
                          (* 2 (atan (/ sinh-w (cosh a))))
                          (- (gd (+ a w))
                             (gd (- a w)))))))
             (do* ((sum (gd w))
                   (n 1 (1+ n))
                   (term (gd-diff n) (gd-diff n)))
                  ((<= (abs term) (* (abs sum) tol))
                   sum)
               (incf sum term))))))
    (cond
      ((= m 1)
       ;; am(z,1) = gd(z).  See https://dlmf.nist.gov/22.16.E5.
       (gd z))
      ((= (- 1 m) 1)
       ;; If m is so close to 0 that 1-m = 1 due to round-off, we
       ;; can't use Sala's method because K' = K(1-m) = K(1) is
       ;; undefined.  Instead, use the nome series.
       ;;
       ;; From A&S 17.3.21:
       ;;
       ;;   q = exp(-%pi*K/K') = m/16 + 8*(m/16)^2 + 84*(m/16)^3 + 992*(m/16)^4 + ...
       ;;
       ;; Since m is very small, we ignore the high-order terms of the
       ;; series so q = m/16.
       (let* ((K (bf-elliptic-k m))
              (r (truncate (realpart (/ z (* 2 K))))))
         (+ (* r (%pi m))
            (nome-series (* 2 (%pi m) (- (/ z (* 2 K)) r))
                         (/ m 16)))))
      (t
       (let* ((K (bf-elliptic-k m))
              (K-prime (bf-elliptic-k (- 1 m)))
              (pi-K-ratio (* (%pi m) (/ K K-prime)))
              (z/2K (/ z (* 2 K)))
              (r (truncate (realpart (* pi-K-ratio z/2K))
                           (realpart pi-K-ratio)))
              (u (- z/2K r)))
         (+ (* r (%pi m))
            ;; For m small enough, use the nome series since it
            ;; converges faster than the Sala series.  The condition
            ;; here compares the asymptotic rate of convergence of the
            ;; nome series and the Sala series.  Use the nome series
            ;; if it converges faster.
            ;;
            ;; The nome series term is
            ;;
            ;;   2*q^n/n/(1+q^(2*n))*sin(n*t), t = %pi*z/K.
            ;;
            ;; Since |sin(n*t)| <= cosh(n*Im(t)) <= exp(n*Im(t)), the
            ;; terms are bounded roughly by
            ;;
            ;;   2*rho^n/n
            ;;
            ;; with rho = |q|*exp(abs(imagpart(t)))
            ;;
            ;; For the Sala series, the term is
            ;;
            ;;   2*atan(sinh(w)/cosh(c*n))
            ;;
            ;; where w = c*z/(2*K), c = %pi*m*(K/K').
            ;;
            ;; Thus, the term is bounded by 4*|sinh w|* e^{-n* Re(c)}.
            ;;
            ;; Comparing these bounds by taking the log and simplifying, we have
            ;;
            ;;   abs(Im(z/K)) + Re(K/K') < Re(K'/K)
            ;;
            ;; If this is true, use the nome series.  Otherwise use
            ;; the Sala series.
            (if (< (+ (* 2 (abs (imagpart u)))
                      (realpart (/ K K-prime)))
                   (realpart (/ K-prime K)))
                (nome-series (* 2 (%pi m) u)
                             (exp (- (/ (* (%pi m) K-prime) K))))
                (sala-series (* pi-K-ratio u) pi-K-ratio))))))))


;; Translation of Jim FitzSimons' bigfloat implementation of elliptic
;; integrals from http://www.getnet.com/~cherry/elliptbf3.mac.
;;
;; The algorithms are based on B.C. Carlson's "Numerical Computation
;; of Real or Complex Elliptic Integrals".  These are updated to the
;; algorithms in Journal of Computational and Applied Mathematics 118
;; (2000) 71-85 "Reduction Theorems for Elliptic Integrands with the
;; Square Root of two quadritic factors"
;;

;; NOTE: Despite the names indicating these are for bigfloat numbers,
;; the algorithms and routines are generic and will work with floats
;; and bigfloats.

(defun bferrtol (&rest args)
  ;; Compute error tolerance as sqrt(2^(-fpprec)).  Not sure this is
  ;; quite right, but it makes the routines more accurate as fpprec
  ;; increases.
  (sqrt (reduce #'min (mapcar #'(lambda (x)
				  (if (rationalp (realpart x))
				      maxima::+flonum-epsilon+
				      (epsilon x)))
			      args))))

;; rc(x,y) = integrate(1/2*(t+x)^(-1/2)/(t+y), t, 0, inf)
;;
;; log(x)  = (x-1)*rc(((1+x)/2)^2, x), x > 0
;; asin(x) = x * rc(1-x^2, 1), |x|<= 1
;; acos(x) = sqrt(1-x^2)*rc(x^2,1), 0 <= x <=1
;; atan(x) = x * rc(1,1+x^2)
;; asinh(x) = x * rc(1+x^2,1)
;; acosh(x) = sqrt(x^2-1) * rc(x^2,1), x >= 1
;; atanh(x) = x * rc(1,1-x^2), |x|<=1

(defun bf-rc (x y)
  (let ((yn y)
	xn z w a an pwr4 n epslon lambda sn s)
    (cond ((and (zerop (imagpart yn))
		(minusp (realpart yn)))
	   (setf xn (- x y))
	   (setf yn (- yn))
	   (setf z yn)
	   (setf w (sqrt (/ x xn))))
	  (t
	   (setf xn x)
	   (setf z yn)
	   (setf w 1)))
    (setf a (/ (+ xn yn yn) 3))
    (setf epslon (/ (abs (- a xn)) (bferrtol x y)))
    (setf an a)
    (setf pwr4 1)
    (setf n 0)
    (loop while (> (* epslon pwr4) (abs an))
       do
	 (setf pwr4 (/ pwr4 4))
	 (setf lambda (+ (* 2 (sqrt xn) (sqrt yn)) yn))
	 (setf an (/ (+ an lambda) 4))
	 (setf xn (/ (+ xn lambda) 4))
	 (setf yn (/ (+ yn lambda) 4))
	 (incf n))
    ;; c2=3/10,c3=1/7,c4=3/8,c5=9/22,c6=159/208,c7=9/8
    (setf sn (/ (* pwr4 (- z a)) an))
    (setf s (* sn sn (+ 3/10
			(* sn (+ 1/7
				 (* sn (+ 3/8
					  (* sn (+ 9/22
						   (* sn (+ 159/208
							    (* sn 9/8))))))))))))
    (/ (* w (+ 1 s))
       (sqrt an))))



;; See https://dlmf.nist.gov/19.16.E5:
;; 
;; rd(x,y,z) = integrate(3/2/sqrt(t+x)/sqrt(t+y)/sqrt(t+z)/(t+z), t, 0, inf)
;;
;; rd(1,1,1) = 1
;; E(K) = rf(0, 1-K^2, 1) - (K^2/3)*rd(0,1-K^2,1)
;;
;; B = integrate(s^2/sqrt(1-s^4), s, 0 ,1)
;;   = beta(3/4,1/2)/4
;;   = sqrt(%pi)*gamma(3/4)/gamma(1/4)
;;   = 1/3*rd(0,2,1)

(defun bf-rd (x y z)
  (let* ((xn x)
	 (yn y)
	 (zn z)
	 (a (/ (+ xn yn (* 3 zn)) 5))
	 (epslon (/ (max (abs (- a xn))
			 (abs (- a yn))
			 (abs (- a zn)))
		    (bferrtol x y z)))
	 (an a)
	 (sigma 0)
	 (power4 1)
	 (n 0)
	 xnroot ynroot znroot lam)
    (loop while (> (* power4 epslon) (abs an))
       do
	 (setf xnroot (sqrt xn))
	 (setf ynroot (sqrt yn))
	 (setf znroot (sqrt zn))
	 (setf lam (+ (* xnroot ynroot)
		      (* xnroot znroot)
		      (* ynroot znroot)))
	 (setf sigma (+ sigma (/ power4
				 (* znroot (+ zn lam)))))
	 (setf power4 (* power4 1/4))
	 (setf xn (* (+ xn lam) 1/4))
	 (setf yn (* (+ yn lam) 1/4))
	 (setf zn (* (+ zn lam) 1/4))
	 (setf an (* (+ an lam) 1/4))
	 (incf n))
    ;; c1=-3/14,c2=1/6,c3=9/88,c4=9/22,c5=-3/22,c6=-9/52,c7=3/26
    (let* ((xndev (/ (* (- a x) power4) an))
	   (yndev (/ (* (- a y) power4) an))
	   (zndev (- (* (+ xndev yndev) 1/3)))
	   (ee2 (- (* xndev yndev) (* 6 zndev zndev)))
	   (ee3 (* (- (* 3 xndev yndev)
		      (* 8 zndev zndev))
		   zndev))
	   (ee4 (* 3 (- (* xndev yndev) (* zndev zndev)) zndev zndev))
	   (ee5 (* xndev yndev zndev zndev zndev))
	   (s (+ 1
		 (* -3/14 ee2)
		 (* 1/6 ee3)
		 (* 9/88 ee2 ee2)
		 (* -3/22 ee4)
		 (* -9/52 ee2 ee3)
		 (* 3/26 ee5)
		 (* -1/16 ee2 ee2 ee2)
		 (* 3/10 ee3 ee3)
		 (* 3/20 ee2 ee4)
		 (* 45/272 ee2 ee2 ee3)
		 (* -9/68 (+ (* ee2 ee5) (* ee3 ee4))))))
    (+ (* 3 sigma)
       (/ (* power4 s)
	  (expt an 3/2))))))

;; See https://dlmf.nist.gov/19.16.E1
;;
;; rf(x,y,z) = 1/2*integrate(1/(sqrt(t+x)*sqrt(t+y)*sqrt(t+z)), t, 0, inf);
;;
;; rf(1,1,1) = 1
(defun bf-rf (x y z)
  (let* ((xn x)
	 (yn y)
	 (zn z)
	 (a (/ (+ xn yn zn) 3))
	 (epslon (/ (max (abs (- a xn))
			 (abs (- a yn))
			 (abs (- a zn)))
		    (bferrtol x y z)))
	 (an a)
	 (power4 1)
	 (n 0)
	 xnroot ynroot znroot lam)
    (loop while (> (* power4 epslon) (abs an))
       do
       (setf xnroot (sqrt xn))
       (setf ynroot (sqrt yn))
       (setf znroot (sqrt zn))
       (setf lam (+ (* xnroot ynroot)
		    (* xnroot znroot)
		    (* ynroot znroot)))
       (setf power4 (* power4 1/4))
       (setf xn (* (+ xn lam) 1/4))
       (setf yn (* (+ yn lam) 1/4))
       (setf zn (* (+ zn lam) 1/4))
       (setf an (* (+ an lam) 1/4))
       (incf n))
    ;; c1=-3/14,c2=1/6,c3=9/88,c4=9/22,c5=-3/22,c6=-9/52,c7=3/26
    (let* ((xndev (/ (* (- a x) power4) an))
	   (yndev (/ (* (- a y) power4) an))
	   (zndev (- (+ xndev yndev)))
	   (ee2 (- (* xndev yndev) (* 6 zndev zndev)))
	   (ee3 (* xndev yndev zndev))
	   (s (+ 1
		 (* -1/10 ee2)
		 (* 1/14 ee3)
		 (* 1/24 ee2 ee2)
		 (* -3/44 ee2 ee3))))
      (/ s (sqrt an)))))
  
;; Carefully compute 1 + en/dn^2, the second argument of rc in the
;; duplication step of rj, where
;;
;;   en = (p-x)*(p-y)*(p-z)
;;   dn = (sqrt(p)+sqrt(x))*(sqrt(p)+sqrt(y))*(sqrt(p)+sqrt(z))
;;
;; Since p-x = (sqrt(p)-sqrt(x))*(sqrt(p)+sqrt(x)),
;;
;;   en/dn^2 = tx*ty*tz,  tx = (sqrt(p)-sqrt(x))/(sqrt(p)+sqrt(x))
;;
;; and likewise for ty and tz.  When the product is near -1, the sum
;; cancels.
;;
;; For real square roots, |tx| = 1 - wx, where wx is 2*sqrt(x) or
;; 2*sqrt(p), whichever is smaller, divided by sqrt(p)+sqrt(x), and
;; 0 <= wx <= 1.  If an even number of tx, ty and tz are negative,
;; the result is 1 + |tx|*|ty|*|tz|.  Otherwise it is
;;
;;   1 - (1-wx)*(1-wy)*(1-wz) = wx + |tx|*(wy + |ty|*wz)
;;
;; In both cases all the terms are nonnegative.
;;
;; For complex square roots, with ax = 2*sqrt(p)/(sqrt(p)+sqrt(x)),
;; and likewise for ay and az,
;;
;;   1 + en/dn^2 = ax+ay+az - (ax*ay+ax*az+ay*az) + ax*ay*az
;;
;; which does not cancel when ax, ay and az are small.
(defun bf-rj-rc-arg (en dn pnroot xnroot ynroot znroot)
  (cond ((and (realp pnroot)
              (realp xnroot)
              (realp ynroot)
              (realp znroot))
         (let ((negative 0)
	       (prod 1)
	       (sum 0))
	   (dolist (root (list znroot ynroot xnroot))
	     (let* ((d (- pnroot root))
		    (s (+ pnroot root))
		    (tn (/ (abs d) s)))
	       (when (minusp d)
	         (incf negative))
	       (setf sum (+ (/ (* 2 (if (minusp d) pnroot root)) s)
			    (* tn sum)))
	       (setf prod (* prod tn))))
	   (if (oddp negative)
	       sum
	       (+ 1 prod))))
        (t
         (let ((r (+ 1 (/ en (* dn dn)))))
	   (if (< (abs r) 1/2)
	       (let ((ax (/ (* 2 pnroot) (+ pnroot xnroot)))
		     (ay (/ (* 2 pnroot) (+ pnroot ynroot)))
		     (az (/ (* 2 pnroot) (+ pnroot znroot))))
	         (+ (- (+ ax ay az)
		       (+ (* ax ay) (* ax az) (* ay az)))
		    (* ax ay az)))
	       r)))))

(defun bf-rj1 (x y z p)
  (let* ((xn x)
	 (yn y)
	 (zn z)
	 (pn p)
	 (en (* (- pn xn)
		(- pn yn)
		(- pn zn)))
	 (sigma 0)
	 (power4 1)
	 (k 0)
	 (a (/ (+ xn yn zn pn pn) 5))
	 (epslon (/ (max (abs (- a xn))
			 (abs (- a yn))
			 (abs (- a zn))
			 (abs (- a pn)))
		    (bferrtol x y z p)))
	 (an a)
	 xnroot ynroot znroot pnroot lam dn)
    (loop while (> (* power4 epslon) (abs an))
       do
       (setf xnroot (sqrt xn))
       (setf ynroot (sqrt yn))
       (setf znroot (sqrt zn))
       (setf pnroot (sqrt pn))
       (setf lam (+ (* xnroot ynroot)
		    (* xnroot znroot)
		    (* ynroot znroot)))
       (setf dn (* (+ pnroot xnroot)
		   (+ pnroot ynroot)
		   (+ pnroot znroot)))
       (setf sigma (+ sigma
		      (/ (* power4
			    (bf-rc 1 (bf-rj-rc-arg en dn pnroot xnroot ynroot znroot)))
			 dn)))
       (setf power4 (* power4 1/4))
       (setf en (/ en 64))
       (setf xn (* (+ xn lam) 1/4))
       (setf yn (* (+ yn lam) 1/4))
       (setf zn (* (+ zn lam) 1/4))
       (setf pn (* (+ pn lam) 1/4))
       (setf an (* (+ an lam) 1/4))
       (incf k))
    (let* ((xndev (/ (* (- a x) power4) an))
	   (yndev (/ (* (- a y) power4) an))
	   (zndev (/ (* (- a z) power4) an))
	   (pndev (* -0.5 (+ xndev yndev zndev)))
	   (ee2 (+ (* xndev yndev)
		   (* xndev zndev)
		   (* yndev zndev)
		   (* -3 pndev pndev)))
	   (ee3 (+ (* xndev yndev zndev)
		   (* 2 ee2 pndev)
		   (* 4 pndev pndev pndev)))
	   (ee4 (* (+ (* 2 xndev yndev zndev)
		      (* ee2 pndev)
		      (* 3 pndev pndev pndev))
		   pndev))
	   (ee5 (* xndev yndev zndev pndev pndev))
	   (s (+ 1
		 (* -3/14 ee2)
		 (* 1/6 ee3)
		 (* 9/88 ee2 ee2)
		 (* -3/22 ee4)
		 (* -9/52 ee2 ee3)
		 (* 3/26 ee5)
		 (* -1/16 ee2 ee2 ee2)
		 (* 3/10 ee3 ee3)
		 (* 3/20 ee2 ee4)
		 (* 45/272 ee2 ee2 ee3)
		 (* -9/68 (+ (* ee2 ee5) (* ee3 ee4))))))
      (+ (* 6 sigma)
	 (/ (* power4 s)
            (* an (sqrt an)))))))

;; The duplication algorithm in BF-RJ1 is not valid for all complex
;; arguments.  For some of them it converges to a value that differs
;; from Rj by a multiple of 6*%pi*%i/sqrt((x-p)*(y-p)*(z-p)).
;;
;; Return true if BF-RJ1 can be used.  That is the case when all four
;; arguments are real, or when they satisfy one of the conditions under
;; which Carlson proves that the algorithm is valid (B. C. Carlson,
;; "Numerical computation of real or complex elliptic integrals",
;; Numerical Algorithms 10 (1995), section 2):
;;
;;  1. x, y, and z have nonnegative real parts and Re(p) > 0.
;;
;;  2. p is not on the negative real axis and either
;;     a. x, y, and z are real and nonnegative, or
;;     b. one of x, y, z is real and nonnegative and the other two
;;        are complex conjugates.
;;
;; In addition, if p is equal to one of x, y, z, then Rj is Rd, and
;; the fourth variable is carried along with that one and causes no
;; problem.
;;
;; These conditions are sufficient but not necessary.  The algorithm
;; is correct for most other arguments too, but there is no simple
;; test that says which.  mpmath's elliprj uses the same conditions,
;; except for 2a.
;;
;; Real arguments with x, y or z negative satisfy none of the
;; conditions.  There a branch point is on the path of the integral, so
;; Rj is defined only as a limit.  BF-RJ1 is still used for them, as it
;; always has been.  It returns the limit with all the arguments
;; approached from above, which is also what BF-RJ-INTEGRATE returns,
;; since its path passes above such a point.  That BF-RJ1 does so was
;; checked numerically, not proved.  elliptic_pi reaches this case only
;; for real n = m > 1 past the branch point.
(defun bf-rj-duplication-valid-p (x y z p)
  (labels ((real-nonneg-p (v)
	     (and (zerop (imagpart v))
		  (>= (realpart v) 0)))
           (conjugate-pair-p (r u v)
	     (and (real-nonneg-p r)
		  (zerop (- (conjugate u) v)))))
    (or (every #'(lambda (v)
		   (zerop (imagpart v)))
	       (list x y z p))
	(and (>= (realpart x) 0)
	     (>= (realpart y) 0)
	     (>= (realpart z) 0)
	     (> (realpart p) 0))
	(zerop (- x p))
	(zerop (- y p))
	(zerop (- z p))
	(and (or (not (zerop (imagpart p)))
		 (>= (realpart p) 0))
	     (or (every #'real-nonneg-p (list x y z))
		 (conjugate-pair-p x y z)
		 (conjugate-pair-p y x z)
		 (conjugate-pair-p z x y))))))

;; Integral of F from A to B along the straight line between them, by
;; tanh-sinh (double exponential) quadrature (H. Takahasi and M. Mori,
;; "Double exponential formulas for numerical integration", Publ. RIMS
;; 9 (1974), 721-741, https://doi.org/10.2977/prims/1195192451).  F is
;; a function of one complex variable, and ONE is 1 as a float of the
;; precision wanted.
;;
;; With c = (b-a)/2, the substitution
;;
;;   t = (a+b)/2 + c*tanh(%pi/2*sinh(u))
;;
;; maps -inf < u < inf to the line, and
;;
;;   integrate(f(t), t, a, b)
;;     = c*integrate(f(t(u))*w(u), u, -inf, inf),
;;
;;   w(u) = %pi/2*cosh(u)/cosh(%pi/2*sinh(u))^2.
;;
;; The new integrand decays doubly exponentially as |u| increases, so
;; the trapezoidal rule with step h converges very fast for an
;; analytic f: the number of correct digits roughly doubles each time
;; h is halved.  That also holds when f has an integrable singularity
;; at a or b, such as 1/sqrt(t-a), because the endpoints are never
;; used and the weights vanish there.
;;
;; The points are t = a + c*delta and t = b - c*delta, where
;;
;;   delta = 1 - tanh(v) = 2/(exp(2*v) + 1), v = %pi/2*sinh(u), u > 0.
;;
;; Computing them from delta, not from tanh(v), keeps the distance
;; from the endpoint accurate, which matters when f is singular
;; there.  In terms of delta, w(u) = %pi/2*cosh(u)*exp(2*v)*delta^2.
;;
;; The sum starts with step 1 and halves the step up to 13 times.
;; Halving the step reuses all the previous points, so each level adds
;; only the points u = j*h for odd j.
;;
;; On each level the sum over j runs outward from u = 0 and stops once
;; the remaining terms cannot matter.  SMALL counts the consecutive
;; terms that are below eps times the sum so far.  The weights decrease
;; doubly exponentially in u, so after such terms the rest are smaller
;; still.  One small term is not enough, since a term can be small by
;; accident: f can be near a zero there, or f(a+c*delta) and
;; f(b-c*delta) can nearly cancel.  So the sum stops after three
;; consecutive small terms.  The number three is a safety margin, not
;; derived.
;;
;; The sum also stops when delta is below eps^3.  That ends the loop
;; even if the terms never become small relative to the sum.  For f
;; growing like 1/sqrt(t-a) at an end, the terms there are then of
;; order eps^(3/2).
;;
;; The result is accepted when two successive levels agree to a
;; relative tolerance of 64*eps.  If that never happens, the last level
;; is returned.
(defun bf-tanh-sinh (f a b one)
  (let* ((eps (epsilon one))
	 (tol (* 64 eps))
	 (pi/2 (/ (%pi one) 2))
	 (c (/ (- b a) 2))
	 (sum (* pi/2 (funcall f (/ (+ a b) 2))))
	 (h one)
	 (prev nil)
	 (result nil))
    (dotimes (level 14 result)
      (let ((small 0))
	(loop for j from 1 by (if (zerop level) 1 2)
	      do (let* ((u (* j h))
			(e2v (exp (* 2 pi/2 (sinh u))))
			(delta (/ 2 (+ e2v 1)))
			(wt (* pi/2 (cosh u) e2v delta delta))
			(term (* wt (+ (funcall f (+ a (* c delta)))
				       (funcall f (- b (* c delta)))))))
		   (setf sum (+ sum term))
		   (if (<= (abs term) (* eps (abs sum)))
		       (incf small)
		       (setf small 0))
		   (when (or (>= small 3)
			     (< delta (* eps eps eps)))
		     (return)))))
      (setf result (* c h sum))
      (when (and prev
		 (<= (abs (- result prev)) (* tol (abs result))))
	(return result))
      (setf prev result)
      (setf h (/ h 2)))))

;; Rj for arguments where the duplication algorithm is not known to be
;; valid.  For a complex N,
;;
;;   Rj(x,y,z,p) = 3/2*integrate(1/((t+p)*sqrt((t+x)*(t+y)*(t+z))), t, 0, N)
;;                  + Rj(x+N, y+N, z+N, p+N)
;;
;; with principal square roots of t+x, t+y and t+z.  This holds, by
;; Cauchy's theorem, when the region between the positive real axis
;; and the path from 0 to N and then horizontally to infinity contains
;; neither the pole -p nor one of the branch points -x, -y, -z.  (The
;; cuts run to the left from the branch points, so they do not enter
;; the region if the branch points are outside it.)  mpmath's elliprj
;; uses the same identity.
;;
;; Re(N) is chosen so that the shifted arguments all have a real part
;; of at least 1, where the duplication algorithm is valid.  The
;; direction of N is in the middle of the gap, around the positive
;; real axis, between the directions of those of -x, -y, -z, -p that
;; are in the right half-plane, and within 45 degrees of the axis.
;; UP and DOWN below are the slopes at the edges of that gap.  A point
;; on the positive real axis, which is on the path of the integral
;; that defines Rj, is passed above.
(defun bf-rj-integrate (x y z p)
  (let* ((args (list x y z p))
	 (r (reduce #'+ (mapcar #'realpart args)))
	 (one (+ 1 (- r r)))
	 (re-n (+ 1 (ceiling (- (reduce #'min (mapcar #'realpart args))))))
	 (up 1)
	 (down -1))
    ;; The singular points of the integrand are -x, -y, -z and -p.  The
    ;; identity needs the region between the positive real axis, the
    ;; segment from 0 to N and the horizontal line from N to contain
    ;; none of them.  Every point s of that region has Re(s) > 0 and a
    ;; slope Im(s)/Re(s) between 0 and the slope of N.  So it is enough
    ;; that no singular point with Re(s) > 0 has a slope in that range,
    ;; and points with Re(s) <= 0 are skipped.
    ;;
    ;; So look for the gap in slopes around 0 that contains no singular
    ;; point.  UP is the smallest slope of the points above the real
    ;; axis, and DOWN the largest slope of those on or below it, both
    ;; limited to 45 degrees.  N gets the slope (UP+DOWN)/2, in the
    ;; middle of the gap, which keeps the path as far from the singular
    ;; points as the gap allows.  A point on the positive real axis has
    ;; slope 0, so DOWN is 0 and the path passes above it.
    (dolist (v args)
      (let ((re (- (realpart v)))
	    (im (- (imagpart v))))
	(when (plusp re)
	  (if (plusp im)
	      (setf up (min up (/ im re)))
	      (setf down (max down (/ im re)))))))
    ;; A singular point can still lie close to the path, for example
    ;; when x is tiny and -x is just above it.  Tanh-sinh handles a
    ;; singularity at or near an end of the interval well, but one near
    ;; the middle needs many halvings of the step, and the 13 allowed
    ;; may not be enough.  So split the path at the point nearest to
    ;; each singular point s, which is N*tau with tau = Re(s/N), when
    ;; 0 < tau < 1.  Every singular point near the path is then near an
    ;; end of a piece.  The pieces make up the same path, so the value
    ;; is unchanged.
    (let* ((n (* one (complex re-n (* re-n (/ (+ up down) 2)))))
	   (cuts (sort (loop for v in args
			     for tau = (realpart (/ (- v) n))
			     when (< 0 tau 1)
			       collect tau)
		       #'<))
	   (integrand #'(lambda (v)
			  (/ (* (sqrt (+ v x)) (sqrt (+ v y)) (sqrt (+ v z))
				(+ v p)))))
	   (sum 0)
	   (lo 0))
      (dolist (tau (append cuts (list 1)))
	(incf sum (bf-tanh-sinh integrand (* lo n) (* tau n) one))
	(setf lo tau))
      (+ (* 3/2 sum)
	 (bf-rj1 (+ x n) (+ y n) (+ z n) (+ p n))))))

(defun bf-rj (x y z p)
  (let* ((xn x)
	 (yn y)
	 (zn z)
	 (qn (- p)))
    (cond ((and (and (zerop (imagpart xn)) (>= (realpart xn) 0))
		(and (zerop (imagpart yn)) (>= (realpart yn) 0))
		(and (zerop (imagpart zn)) (>= (realpart zn) 0))
		(and (zerop (imagpart qn)) (> (realpart qn) 0)))
           ;; Gcl Version_2_7_2pre15 has a buggy sort function that
           ;; doesn't actually sort the args here.  But 2.6.14 works.
           ;; Use stable-sort which works fine everywhere.
	   (destructuring-bind (xn yn zn)
	       (stable-sort (list xn yn zn) #'<)
	     (let* ((pn (+ yn (* (- zn yn) (/ (- yn xn) (+ yn qn)))))
		    (s (- (* (- pn yn) (bf-rj1 xn yn zn pn))
			  (* 3 (bf-rf xn yn zn)))))
	       (setf s (+ s (* 3 (sqrt (/ (* xn yn zn)
					  (+ (* xn zn) (* pn qn))))
			       (bf-rc (+ (* xn zn) (* pn qn)) (* pn qn)))))
	       (/ s (+ yn qn)))))
	  ((bf-rj-duplication-valid-p x y z p)
           ;; For these args, we can use Carlson's Rj duplication
           ;; algorithm.
	   (bf-rj1 x y z p))
	  (t
           ;; Otherwise, we need to use quadrature and shifted
           ;; parameters for Rj.
	   (bf-rj-integrate x y z p)))))

(defun bf-rg (x y z)
  (* 0.5
     (+ (* z (bf-rf x y z))
	(* (- z x)
	   (- y z)
	   (bf-rd x y z)
	   1/3)
	(sqrt (/ (* x y) z)))))

;; Compute 1 - m*sin(phi)^2.  This cancels near its zeros, where
;; F(phi|m) has a square-root branch point, so an absolute error e
;; here gives an error of about sqrt(e) in F.  In this case, recompute
;; it with more precision until it has full relative accuracy.
;;
;; The result is recomputed when its absolute value is at most LIMIT.
;; The default value of 1/16 is for elliptic-f and was determined by
;; Claude as a tradeoff between speed and accuracy.  1/4 also works
;; fine for elliptic-f but the slow path happens more often.
(defun bf-1-m*sin^2 (phi m &optional (limit 1/16))
  (cond
    ((and (realp phi) (<= (realpart m) 1))
     ;; PHI is real and Re(M) <= 1, so the real part is a sum of
     ;; nonnegative terms and the imaginary part is -Im(M)*sin(phi)^2,
     ;; and there is no cancellation.
     (+ (expt (cos phi) 2)
	(* (- 1 m)
	   (expt (sin phi) 2))))
    (t
     (let ((y (- 1 (* m
		      (expt (sin phi) 2)))))
       (cond
	 ((> (abs y) limit)
	  ;; For |y| > LIMIT, we don't need to do extra precision.
	  y)
	 (t
	  ;; WITH-EXTRA-PRECISION would round Y to FPPREC, not to the
	  ;; precision of a double-float PHI, so bind the precision
	  ;; here.  BIND-FPPREC takes decimal digits.  As 30103/100000 >
	  ;; log10(2), these give at least BITS bits.
	  (flet ((y-with-bits (bits)
		   (maxima::bind-fpprec (ceiling (* bits 30103) 100000)
		     (- 1 (* (bigfloat m)
			     (expt (sin (bigfloat phi))
				   2))))))
	    (loop with x = (realpart phi)
		  with p = (float-digits x)
		  for extra = p then (* 2 extra)
		  for y2 = (y-with-bits (+ p extra 8))
		  when (or (>= (abs y2)
			       (expt 2 (- extra)))
			   (> extra (* 8 p)))
		    return (cond ((not (typep x 'cl:float))
				  ;; Round to the working precision
				  (bigfloat y2))
				 ((complexp y2)
				  (complex (float (realpart y2) x)
					   (float (imagpart y2) x)))
				 (t
				  (float y2 x)))))))))))

;; Return k = round(phi/%pi) for real phi, such that |phi - k*%pi| <=
;; %pi/2.  When phi is next to an odd multiple of %pi/2, the rounded
;; quotient can be a half-integer, and ROUND is then off by one.  The
;; reduced angle must have a nonnegative cosine, and cos(phi - k*%pi) =
;; (-1)^k*cos(phi), so correct k from the signs of cos(phi) and
;; sin(phi).  This is needed only when the remainder is near %pi/2.
(defun bf-elliptic-period (phi)
  (multiple-value-bind (k r)
      (round phi (%pi phi))
    (let ((sign (if (evenp k) 1 -1)))
      (cond ((or (< (abs r) 3/2)
		 (>= (* sign (cos phi)) 0))
	     k)
	    ((plusp (* sign (sin phi)))
	     (1+ k))
	    (t
	     (1- k))))))

;; elliptic_f(phi,m) = sin(phi)*rf(cos(phi)^2, 1-m*sin(phi)^2,1)
;;
;; This holds for |Re(phi)| <= %pi/2.  Elsewhere, use the
;; quasi-periodicity
;;
;; F(z|m) = F(z - k*%pi|m) + 2*k*K(m), k = round(Re(z)/%pi).
;;
;; Since sin(z - k*%pi) = (-1)^k*sin(z) and cos(z - k*%pi)^2 =
;; cos(z)^2, F(z - k*%pi|m) is computed from sin(z) and cos(z), so the
;; reduced angle, which has the rounding error of k*%pi, is not needed.
(defun bf-elliptic-f (phi m)
  (cond ((zerop m)
	 ;; F(z|0) = z
	 phi)
	(t
	 ;; This also covers m = 1, where it is sin(z)*rf(cos(z)^2,
	 ;; cos(z)^2, 1) = asinh(tan(z)) for |Re(z)| < %pi/2.  This
	 ;; form isn't any more accurate than Carlson's Rf so just use
	 ;; Rf.	 log(tan(z/2+%pi/4)) loses accuracy for small z and
	 ;; near %pi/2.	 For |Re(z)| > %pi/2, K(1) is undefined.
	 (let* ((period (bf-elliptic-period (realpart phi)))
		(s (if (evenp period)
		       (sin phi)
		       (- (sin phi))))
		(c (cos phi))
		(base (* s (bf-rf (* c c)
				  (bf-1-m*sin^2 phi m)
				  1))))
	   (if (zerop period)
	       base
	       (+ base (* 2 period
			  (bf-elliptic-k m))))))))

;; elliptic_kc(k) = rf(0, 1-k^2,1)
;;
;; or
;; elliptic_kc(m) = rf(0, 1-m,1)

(defun bf-elliptic-k (m)
  (cond ((= m 0)
	 (if (maxima::$bfloatp m)
	     (maxima::$bfloat (maxima::div 'maxima::$%pi 2))
	     (float (/ pi 2) 1e0)))
	((= m 1)
	 (maxima::merror
	  (intl:gettext "elliptic_kc: elliptic_kc(1) is undefined.")))
	(t
	 (bf-rf 0 (- 1 m) 1))))

;;; Numerical evaluation of elliptic_e and elliptic_ec for real and
;;; complex values.
;;;
;;; The algorithms are somewhat complex.  See the documentation in
;;; doc/info/impl-notes/elliptic-e-accuracy.texi.m4.

;; BF-ELLIPTIC-E-0<M<1 computes elliptic_e(phi, m) for real m with
;; 0 < m < 1 and real phi reduced to about [-pi/2, pi/2].  Its
;; arguments are s = sin(phi), c = cos(phi) and m.  DLMF 19.25.10,
;; whose c is csc(phi)^2, scaled by s^2, gives
;;
;; elliptic_e(phi, m) = (1-m)*s*rf(c^2, y, 1)
;;    + (m*(1-m)/3)*s^3*rd(c^2, 1, y)
;;    + m*s*c/sqrt(y)
;;
;; where y = c^2 + (1-m)*s^2.  For c >= 0, all terms have the sign of
;; phi, so there is no cancellation, unlike in the usual formula
;; s*rf(c^2, 1-m*s^2, 1) - (m/3)*s^3*rd(c^2, 1-m*s^2, 1) when m is
;; near 1 and phi is near pi/2.
;;
;; A reduced phi can be just past +/- pi/2, so for c < 0 use
;;
;; elliptic_e(phi, m) = 2*sgn(phi)*elliptic_ec(m)
;;    - elliptic_e(sgn(phi)*%pi - phi, m)
(defun bf-elliptic-e-0<m<1 (s c m)
  (flet ((base (s c)
	   (let* ((m1 (- 1 m))
		  (c2 (* c c))
		  (y (+ c2 (* m1 s s))))
	     ;; y = c^2+(1-m)*s^2 instead of 1-m*s^2.
	     ;; 
	     ;; (1-m)*s*rf(c^2, y, 1) + m*(1-m)/3*s^3*rd(c^2, 1, y)
	     ;;   + m*s*c/sqrt(y)
	     (+ (* m1 s
		   (bf-rf c2 y 1))
		(* m m1 1/3 s s s
		   (bf-rd c2 1 y))
		(/ (* m s c)
		   (sqrt y))))))
    ;; In case phi is outside of [-%pi/2,%pi/2], use
    ;;
    ;;   E(phi|m) = 2*sgn(phi)*E(m) - E(sgn(phi)*%pi-phi|m)
    ;;
    ;; This can happen when phi is numerically reduced to that range
    ;; by subtracting multiples of %pi.
    (if (minusp c)
	(- (* (if (minusp s) -2 2)
	      (bf-elliptic-ec m))
	   (base s (- c)))
	(base s c))))

;; For real phi and real m > 1, with s = sin(phi), c = cos(phi) and y
;; = 1 - m*sin(phi)^2, the integrand sqrt(1 - m*sin(theta)^2) of
;; elliptic_e(phi, m) is real for 0 <= theta <= phi0, where phi0 =
;; asin(1/sqrt(m)) is the turning point, at which y = 0, and is
;; %i*sqrt(m*sin(theta)^2 - 1) for phi0 < theta <= %pi/2.  So for 0 <=
;; phi <= %pi/2, the integral from 0 to min(phi, phi0) is the real
;; part, and the integral from phi0 to phi, if phi > phi0, is the
;; imaginary part.
;;
;; Up to the turning point, DLMF 19.25.11 scaled by sin(phi)^2 gives
;;
;;   elliptic_e(phi, m) = ((m-1)/3)*s^3*rd(y, 1, c^2) + s*sqrt(y)/c
;;
;; Past it, the real part stays at its value at the turning point,
;; which is realpart(elliptic_ec(m)), and with s1^2 = -y/(m-1),
;;
;; imagpart(elliptic_e(phi, m)) = ((m-1)/3)*s1^3*rd(m*c^2/(m-1), m*s^2, 1)
;;
;; All terms are positive, so there is no cancellation.  The rd above
;; is computed as m^(-3/2)*rd(c^2/(m-1), s^2, 1/m), so that its
;; arguments do not overflow for large m.
;;
;; For other phi, use E(phi|m) = E(phi - k*%pi|m) + 2*k*E(m).  The real
;; part grows by only about %pi/(2*sqrt(m)) per period, so the
;; rounding error of phi - k*%pi would be amplified.  Instead, take s
;; and c from the unreduced phi, since sin(phi - k*%pi) =
;; (-1)^k*sin(phi).
(defun bf-elliptic-e-m>1 (phi m)
  (let* ((k (bf-elliptic-period phi))
	 (s (if (evenp k)
		(sin phi)
		(- (sin phi))))
	 (a (abs s))
	 (c (abs (cos phi)))
	 ;; The imaginary part is proportional to |y|^(3/2), so y is
	 ;; needed to full relative accuracy.  Past the turning point,
	 ;; m*sin(phi)^2 = 1 + |y|, so computing 1 - m*sin(phi)^2
	 ;; directly gives y a relative error of about (1 + 1/|y|)
	 ;; rounding units, which is more than 2 for |y| < 1.  So use
	 ;; extra precision for |y| <= 1.  This includes all y before
	 ;; the turning point, where 0 < y <= 1.  Before the turning
	 ;; point, s*sqrt(y)/c is nearly all of the value when m is
	 ;; near 1, so y is needed accurately there too.
	 (y (bf-1-m*sin^2 phi m 1))
	 (e (if (>= y 0)
		(+ (* (- m 1) 1/3 a a a
		      (bf-rd y 1 (* c c)))
		   (/ (* a (sqrt y))
		      c))
		(let ((s1 (sqrt (/ (- y)
				   (- m 1)))))
		  (complex (realpart (bf-elliptic-ec m))
			   (* (/ (/ (- m 1)
				    m)
				 (* 3 (sqrt m)))
			      s1 s1 s1
			      (bf-rd (/ (* c c)
					(- m 1))
				     (* a a)
				     (/ m))))))))
    (+ (if (minusp s) (- e) e)
       (if (zerop k)
	   0
	   (* 2 k
	      (bf-elliptic-ec m))))))

;; For complex arguments, the real and imaginary parts of elliptic_e
;; and elliptic_ec can be much smaller than the addends of the
;; formulas for elliptic_e and elliptic_ec which then cancel, producing
;; round-off.
;;
;; BF-ELLIPTIC-EC-TERMS and BF-ELLIPTIC-E-TERMS return the value from
;; the formulas and B, the sum of the magnitudes of the terms.  Each
;; part of the value then has an absolute error of about B times the
;; working precision.

;; elliptic_ec(m) = t1 - t2, where
;;
;;   t1 = rf(0, 1-m, 1)
;;   t2 = (m/3)*rd(0, 1-m, 1)
;;
;; and B = |t1| + |t2|.
(defun bf-elliptic-ec-terms (m)
  (let* ((m1 (- 1 m))
	 (rf (bf-rf 0 m1 1))
	 (rd (* m 1/3 (bf-rd 0 m1 1))))
    (values (- rf rd)
	    (+ (abs rf) (abs rd)))))

;; elliptic_e(phi, m) = t1 - t2 + 2*k*elliptic_ec(m), where
;;
;;   k = round(Re(phi)/%pi)
;;   s = sin(phi - k*%pi), c = cos(phi - k*%pi), y = 1 - m*s^2
;;   t1 = s*rf(c^2, y, 1)
;;   t2 = (m/3)*s^3*rd(c^2, y, 1)
;;
;; and B = |t1| + |t2| + 2*|k|*B(elliptic_ec(m)), with B(elliptic_ec(m))
;; from BF-ELLIPTIC-EC-TERMS.
(defun bf-elliptic-e-terms (phi m)
  (let* ((bfpi (%pi phi))
	 (k (bf-elliptic-period (realpart phi)))
	 (s (sin (- phi (* bfpi k))))
	 (c (cos (- phi (* bfpi k))))
	 (c2 (* c c))
	 (y (- 1 (* m s s)))
	 (t1 (* s (bf-rf c2 y 1)))
	 (t2 (* (/ m 3) s s s (bf-rd c2 y 1))))
    (if (zerop k)
	(values (- t1 t2)
		(+ (abs t1) (abs t2)))
	(multiple-value-bind (ec b)
	    (bf-elliptic-ec-terms m)
	  (values (+ (- t1 t2) (* 2 k ec))
		  (+ (abs t1) (abs t2) (* 2 (abs k) b)))))))

;; Call FN, which returns a value and the B described above.  If a
;; part of the value is not exactly zero and its estimated error is
;; too large (see *ACCURATE-PARTS-THRESHOLD*), recompute with enough
;; extra precision that its estimated error, about B times the
;; working precision, is at most half a unit in its last place,
;; doubling the extra precision until it is.  As in BF-1-M*SIN^2,
;; BIND-FPPREC takes decimal digits, and 30103/100000 > log10(2).

;; The value from FN is used when, for each part that is not exactly
;; zero, B <= 2^*ACCURATE-PARTS-THRESHOLD* * |part|.  The error of
;; such a part is then estimated at no more than about
;; 2^*ACCURATE-PARTS-THRESHOLD* units in its last place.
;;
;; The value of 2 was determined experimentally.  It trades off
;; computation time vs accuracy.  For larger values, we use extra
;; precision less often, but the accuracy is reduced.  A value between
;; 2 and 3 is probably best.
(defparameter *accurate-parts-threshold* 2)

(defun bf-with-accurate-parts (fn &rest args)
  ;; True if, for each part of V that is not exactly zero,
  ;; B <= 2^BITS * |part|.
  (flet ((accurate-p (v b bits)
	   (flet ((ok (part)
		    (or (zerop part)
			(<= b (* (abs part) (expt 2 bits))))))
	     (and (ok (realpart v))
		  (ok (imagpart v))))))
    (multiple-value-bind (v b)
	(apply fn args)
      (if (accurate-p v b *accurate-parts-threshold*)
	  v
	  (let* ((x (realpart (first args)))
		 (p (float-digits x))
		 (small (min (abs (realpart v)) (abs (imagpart v)))))
	    (loop for extra = (+ 8 (if (zerop small)
				       p
				       (max 0 (ceiling (log (/ b small) 2)))))
		    then (* 2 extra)
		  do (multiple-value-bind (v2 b2)
			 (maxima::bind-fpprec (ceiling (* (+ p extra 8) 30103)
						       100000)
			   (apply fn (mapcar #'bigfloat args)))
		       ;; With P + EXTRA + 8 bits, the error of a part is
		       ;; about B2*2^-(P+EXTRA+8).  Half a unit in the last
		       ;; place of a P-bit part is at least
		       ;; |part|*2^-(P+1), so require
		       ;; B2 <= 2^(EXTRA+7) * |part|.
		       (when (or (accurate-p v2 b2 (+ extra 7))
				 (> extra (* 16 p)))
			 (return
			   (if (typep x 'cl:float)
			       (complex (float (realpart v2) x)
					(float (imagpart v2) x))
			       (bigfloat v2)))))))))))

;; Main entry for computing E(phi|m) for real or complex values of phi
;; and m.  Different algorithms are used depending on whether phi and
;; m are real.
;;
;;   elliptic_e(phi, k) = sin(phi)*rf(cos(phi)^2,1-k^2*sin(phi)^2,1)
;;      - (k^2/3)*sin(phi)^3*rd(cos(phi)^2, 1-k^2*sin(phi)^2,1)
;;
;; or
;;   elliptic_e(phi, m) = sin(phi)*rf(cos(phi)^2,1-m*sin(phi)^2,1)
;;      - (m/3)*sin(phi)^3*rd(cos(phi)^2, 1-m*sin(phi)^2,1)
;;
(defun bf-elliptic-e (phi m)
  ;; Handle case for real phi and real m, m > 1
  (when (and (realp phi) (realp m) (> m 1))
    (return-from bf-elliptic-e
      (bf-elliptic-e-m>1 phi m)))
  ;; Handle the general case where phi or m is complex, but m is not 1.
  (when (and (or (complexp phi) (complexp m))
	     (/= m 1))
    (return-from bf-elliptic-e
      (bf-with-accurate-parts #'bf-elliptic-e-terms phi m)))
  ;; Handle all other cases
  (flet ((base (phi m)
	   ;; The base case where phi is (approximately) in the
	   ;; interval [-%pi/2, %pi/2].  Round-off may make phi
	   ;; slightly outside the interval.
	   (let* ((s (sin phi))
		  (c (cos phi)))
	     (cond ((and (realp phi)
			 (realp m) (< 0 m 1))
		    ;; Special routine for real phi and m with 0 < m < 1.
		    (bf-elliptic-e-0<m<1 s c m))
		   ((= m 1)
		    ;; A&S 17.4.25
		    s)
		   (t
		    ;; E(phi|m) = s*rf(c^2, 1-m*s^2,1) - m/3*s^3*rd(c^2,1-m*s^2, 1)
		    (let ((c2 (* c c))
			  (s2 (- 1 (* m s s))))
		      (- (* s (bf-rf c2 s2 1))
			 (* (/ m 3)
			    (* s s s)
			    (bf-rd c2 s2 1)))))))))
    ;; Elliptic E is quasi-periodic in phi:
    ;;
    ;;   E(z|m) = E(z - %pi*round(Re(z)/%pi)|m) + 2*round(Re(z)/%pi)*E(m)
    (let* ((bfpi (%pi phi))
	   (period (bf-elliptic-period (realpart phi))))
      (+ (base (- phi (* bfpi period))
	       m)
	 (* 2 period (bf-elliptic-ec m))))))

;; elliptic_ec(k) = rf(0,1-k^2,1) - (k^2/3)*rd(0,1-k^2,1);
;;
;; or
;; elliptic_ec(m) = rf(0,1-m,1) - (m/3)*rd(0,1-m,1);
;;
;; For 0 < m < 1, use the limit phi = pi/2 of BF-ELLIPTIC-E-0<M<1
;; instead, which has no cancellation when m is near 1:
;;
;; elliptic_ec(m) = (1-m)*rf(0,1-m,1) + (m*(1-m)/3)*rd(0,1,1-m)
;;
;; For real m > 1, use the limit phi = pi/2 of BF-ELLIPTIC-E-M>1:
;;
;; elliptic_ec(m) = ((m-1)/m)/(3*sqrt(m))*rd(0,1,(m-1)/m)
;;    + %i*((m-1)/m)/(3*sqrt(m))*rd(0,1,1/m)
;;
;; where the imaginary part is ((m-1)/3)*rd(0,m,1), scaled to avoid
;; overflow.

(defun bf-elliptic-ec (m)
  (cond ((= m 0)
	 (/ (%pi m) 2))
	((= m 1)
	 (float 1 (realpart m)))
	((and (realp m) (< 0 m 1))
	 ;; DLMF 19.25.1:
	 ;;
	 ;;  E(m) = (1 - m)*Rf(0, 1 - m, 1) + m*(1 - m)/3*Rd(0, 1, 1 - m)
	 (let ((m1 (- 1 m)))
	   (+ (* m1 (bf-rf 0 m1 1))
	      (* m m1 1/3
		 (bf-rd 0 1 m1)))))
	((and (realp m) (> m 1))
	 ;; Based on the formula for E(phi|m) in bf-elliptic-e-m>1
	 ;; with phi=pi/2 and m > 1.
	 ;;
	 ;; This reduces to
	 ;;
	 ;;   E(m) = f*Rd(0, 1, (m - 1)/m) + %i*f*Rd(0, 1, 1/m)
	 ;;
	 ;; where
	 ;;
	 ;;   f = ((m-1)/m)/(3*sqrt(m))
	 ;;
	 ;; Note that we want (m - 1)/m instead of (1 - 1/m) because
	 ;; the latter cancels for m near 1, but m - 1 is exact for m
	 ;; near 1.
	 (let* ((m1/m (/ (- m 1)
			 m))
		(f (/ m1/m
		      (* 3 (sqrt m)))))
	   (complex (* f (bf-rd 0 1 m1/m))
		    (* f (bf-rd 0 1 (/ m))))))
	((complexp m)
	 ;; For complex m, we need extra care to compute E(m)
	 ;; accurately.
	 (bf-with-accurate-parts #'bf-elliptic-ec-terms m))
	(t
	 ;; Handle real m < 0
	 (values (bf-elliptic-ec-terms m)))))

;;; Elliptic PI
;;;
;;; Further details of the algorithms used here can be found in
;;; doc/info/impl-notes/elliptic-pi-accuracy.texi.m4
;;;

;; Complete elliptic-pi.  That is phi = %pi/2.  Then
;; elliptic_pi(n,m)
;;   = Rf(0, 1-m,1) + Rj(0,1-m,1-n)*n/3;
;;
;; For real n > 1 and for real n < -1 the two terms cancel.  There,
;; use a change of parameter instead.  For n > 1, with w = m/n (DLMF
;; 19.7.8, where the Rc term is a Cauchy principal value, which is 0):
;;
;; elliptic_pi(n,m)
;;   = -Rj(0,1-m,1,1-w)*w/3
;;
;; For n < -1, with v = (1-m)/(1-n) (DLMF 19.7.9):
;;
;; elliptic_pi(n,m)
;;   = (Rf(0,1-m,1) - Rj(0,1-m,1,v)*n*v/3)/(1-n)
;;
;; For real m > 1 the real and imaginary parts are from
;; bf-elliptic-pi-realpart-m>1 and bf-elliptic-pi-imagpart-m>1.
(defun bf-elliptic-pi-complete (n m)
  (cond ((and (realp n)
              (realp m)
              (> m 1)
              (/= n m))
         ;; m > 1, n /= m
	 (complex (bf-elliptic-pi-realpart-m>1 n m (> n 1))
		  (bf-elliptic-pi-imagpart-m>1 n m 1 0 (- 1 m))))
	((and (realp n)
              (realp m)
              (< m 1)
              (> n 1))
         ;; m < 1, n > 1
         ;;
         ;;   elliptic_pi(n,m) = -w/3*Rj(0,1-m,1,1-w)
         ;;
         ;; where w = m/n
	 (let ((w (/ m n)))
	   (* -1/3 w (bf-rj 0 (- 1 m) 1 (- 1 w)))))
	((and (realp n)
              (realp m)
              (< m 1)
              (< n -1))
         ;; m < 1, n < -1
         ;;
         ;;   elliptic_pi(n,m)
         ;;     = (Rf(0,1-m,1) - n*v/3*Rj(0,1-m,1,v))/(1-n)
         ;;
         ;; where v = (1-m)/(1-n)
	 (let ((v (/ (- 1 m) (- 1 n))))
	   (/ (- (bf-rf 0 (- 1 m) 1)
		 (* 1/3 n v (bf-rj 0 (- 1 m) 1 v)))
	      (- 1 n))))
	(t
         ;; Everything else:
         ;;
         ;;   elliptic_pi(n,m) = Rf(0, 1-m,1) + n/3*Rj(0,1-m,1-n)
	 (+ (bf-rf 0 (- 1 m) 1)
	    (* 1/3 n (bf-rj 0 (- 1 m) 1 (- 1 n)))))))

;; The real part of elliptic_pi(n,phi,m) for real n, phi and m > 1
;; when the reduced angle r = phi - k*%pi is positive and past the
;; branch point, m*sin(r)^2 > 1.  There the integrand is purely
;; imaginary, so the real part is constant between the singularities.
;; By the reciprocal-modulus transformation (DLMF 19.7.4), up to the
;; pole, if there is one past the branch point, it is the complete
;; integral
;;
;;   elliptic_pi(n/m, 1/m)/sqrt(m)
;;
;; PAST-POLE is true if r is past the pole, n*sin(r)^2 > 1.  Then
;; the real part is, with DLMF 19.7.8 for the complete integral,
;;
;;   -Rj(0, 1-1/m, 1, 1-1/n)/(3*n*sqrt(m))
;;
;; whether the pole is before or past the branch point.
(defun bf-elliptic-pi-realpart-m>1 (n m past-pole)
  (if past-pole
      (/ (bf-rj 0 (- 1 (/ m)) 1 (- 1 (/ n)))
	 (* -3 n (sqrt m)))
      (/ (bf-elliptic-pi-complete (/ n m) (/ m))
	 (sqrt m))))

;; The imaginary part of elliptic_pi(n,phi,m) in the same case.  S
;; and C are the sine and cosine of r and Y is 1-m*sin(r)^2 < 0.
;;
;; Past the branch point b, where m*sin(b)^2 = 1, the integrand is
;; -%i times a real function, so the imaginary part is -J, where J
;; is the integral from b to r of
;;
;;   1/((1-n*sin(x)^2)*sqrt(m*sin(x)^2-1))
;;
;; and, for n > m, minus the residue term
;;
;;   sigma = %pi/2*sqrt(n/((n-1)*(n-m)))
;;
;; from the pole, which is then before the branch point.
;;
;; The substitution m*sin(x)^2 - 1 = (m-1)*sin(u)^2 maps x = b to
;; u = 0 and x = r to u = chi, where
;;
;;   sin(chi)^2 = -Y/(m-1),  cos(chi)^2 = m*C^2/(m-1)
;;
;; Then, with nn = n*(m-1)/(m-n),
;;
;;   dx/sqrt(m*sin(x)^2-1) = du/sqrt(1-(1-m)*sin(u)^2)
;;   1-n*sin(x)^2 = (m-n)/m*(1-nn*sin(u)^2)
;;
;; so that
;;
;;   J = m/(m-n)*elliptic_pi(nn, chi, 1-m)
;;
;; This is used for n < m.  For 1 < n < m, nn > 1 and the integral
;; is a principal value.
;;
;; For n > m, J and sigma are both large when n is near m, and
;; -J - sigma cancels.  Apply the change of parameter (DLMF 19.7.8)
;; to elliptic_pi(nn, chi, 1-m).  The new parameter is
;; w = (1-m)/nn = 1-m/n, and
;;
;;   elliptic_pi(nn, chi, 1-m) =
;;     sin(chi)*Rc(cos(chi)^2*m*S^2, (1-nn*sin(chi)^2)*q)
;;     - (w/3)*sin(chi)^3*Rj(cos(chi)^2, m*S^2, 1, q)
;;
;; where q = 1-w*sin(chi)^2 = cos(chi)^2 + m/n*sin(chi)^2.  The
;; arguments of Rc differ by sin(chi)^2*m^2*(n-1)/(n*(n-m)), so
;; with Rc(x,z) = (%pi/2 - atan(sqrt(x/(z-x))))/sqrt(z-x),
;;
;;   m/(m-n)*sin(chi)*Rc = -sigma + 2*sigma/%pi*atan(t)
;;   t = S*C*sqrt(n*(n-m)/((n-1)*(-Y)))
;;
;; The term -sigma cancels the residue term exactly, and the
;; imaginary part is
;;
;;   -m/(3*n)*sin(chi)^3*Rj(cos(chi)^2, m*S^2, 1, q)
;;    - sqrt(n/((n-1)*(n-m)))*atan(t)
;;
;; where both terms have the same sign.
(defun bf-elliptic-pi-imagpart-m>1 (n m s c y)
  (cond ((> n m)
         (let ((s2 (/ (- y)
                      (- m 1)))
	       (c2 (/ (* m c c)
                      (- m 1))))
	   (- (+ (* (/ m (* 3 n))
                    (expt (sqrt s2) 3)
		    (bf-rj c2
                           (* m s s)
                           1
                           (+ c2 (* (/ m n)
                                    s2))))
	         (* (sqrt (/ n (* (- n 1)
                                  (- n m))))
		    (atan (* s c (sqrt (/ (* n (- n m))
				          (* (- n 1)
                                             (- y)))))))))))
         (t
          (let ((nn (/ (* n (- m 1))
                       (- m n))))
	    (* (/ m (- n m))
	       (if (zerop c)
	           (bf-elliptic-pi-complete nn (- 1 m))
	           (bf-elliptic-pi nn
			           (atan (sqrt (- y))
                                         (* (sqrt m) c))
			           (- 1 m))))))))

;; To compute elliptic_pi for all z, we use the property
;; (http://functions.wolfram.com/08.06.16.0002.01)
;;
;; elliptic_pi(n, z + %pi*k, m)
;;   = 2*k*elliptic_pi(n, %pi/2, m) + elliptic_pi(n, z, m)
;;
;; So we are left with computing the integral for 0 <= z < %pi.  Using
;; Carlson's formulation produces the wrong values for %pi/2 < z <
;; %pi.  How to do that?
;;
;; Let
;;
;;   I(a,b) = integrate(1/(1-n*sin(x)^2)/sqrt(1 - m*sin(x)^2), x, a, b)
;;
;; That is, I(a,b) is the integral for the elliptic_pi function but
;; with a lower limit of a and an upper limit of b.
;;
;; Then, we want to compute I(0, z), with %pi <= z < %pi.  Let w = z +
;; %pi/2, 0 <= w < %pi/2.  Then
;;
;;   I(0, w+%pi/2) = I(0, %pi/2) + I(%pi/2, w+%pi/2)
;;
;; To evaluate I(%pi/2, w+%pi/2), use a change of variables:
;;
;;   changevar('integrate(1/(1-n*sin(x)^2)/sqrt(1 - m*sin(x)^2), x, %pi/2, w + %pi/2),
;;      x-%pi+u,u,x)
;;
;;     = integrate(-1/(sqrt(1-m*sin(u)^2)*(1-n*sin(u)^2)),u,%pi/2-w,%pi/2)
;;     = I(%pi/2-w,%pi/2)
;;     = I(0,%pi/2) - I(0,%pi/2-w)
;;
;; Thus,
;;
;;   I(0,%pi/2+w) = 2*I(0,%pi/2) - I(0,%pi/2-w)
;;
;; This allows us to compute the general result with 0 <= z < %pi
;;
;;   I(0, k*%pi + z) = 2*k*I(0,%pi/2) + I(0,z);
;;
;; If 0 <= z < %pi/2, then the we are done.  If %pi/2 <= z < %pi, let
;; z = w+%pi/2. Then
;;
;;   I(0,z) = 2*I(0,%pi/2) - I(0,%pi/2-w)
;;
;; Or, since w = z-%pi/2:
;;
;;   I(0,z) = 2*I(0,%pi/2) - I(0,%pi-z)
(defun bf-elliptic-pi (n phi m)
  ;; Note: Carlson's DRJ has n defined as the negative of the n given
  ;; in A&S.
  (flet ((base (n phi m sign)
	   ;; elliptic_pi(n,phi,m) =
	   ;;   sin(phi)*Rf(cos(phi)^2, 1-m*sin(phi)^2, 1)
	   ;;   - (-n / 3) * sin(phi)^3
	   ;;     * Rj(cos(phi)^2, 1-m*sin(phi)^2, 1, 1-n*sin(phi)^2)
	   ;;
	   ;; PHI is the unreduced angle and SIGN is (-1)^k, where
	   ;; phi - k*%pi is the reduced angle.  The sine of the
	   ;; reduced angle is SIGN*sin(phi) and the squares of its
	   ;; sine and cosine are those of PHI, so the reduced angle,
	   ;; which has round-off, is not needed.
	   ;;
	   ;; Past the pole for real n > 1, and for real n < -1, the
	   ;; terms above cancel.  There, use a change of parameter
	   ;; instead.  Past the pole, with w = m/n (DLMF 19.7.8):
	   ;;
	   ;; elliptic_pi(n,phi,m) =
	   ;;   sin(phi)*Rc(cos(phi)^2*(1-m*sin(phi)^2),
	   ;;               (1-n*sin(phi)^2)*(1-w*sin(phi)^2))
	   ;;   - (w / 3) * sin(phi)^3
	   ;;     * Rj(cos(phi)^2, 1-m*sin(phi)^2, 1, 1-w*sin(phi)^2)
	   ;;
	   ;; For n < -1, with v = (1-m)/(1-n) and
	   ;; r = cos(phi)^2 + v*sin(phi)^2 (DLMF 19.7.9):
	   ;;
	   ;; elliptic_pi(n,phi,m) =
	   ;;   (sin(phi)*Rf(cos(phi)^2, 1-m*sin(phi)^2, 1)
	   ;;    - (n*v / 3) * sin(phi)^3
	   ;;      * Rj(cos(phi)^2, 1-m*sin(phi)^2, 1, r)
	   ;;    - n*sin(phi)*abs(cos(phi))
	   ;;      * Rc(1-m*sin(phi)^2, (1-n*sin(phi)^2)*r))
	   ;;   / (1-n)
	   ;;
	   ;; For real arguments with 1-m*sin(phi)^2 < 0, the real and
	   ;; imaginary parts are from bf-elliptic-pi-realpart-m>1 and
	   ;; bf-elliptic-pi-imagpart-m>1.
	   (let* ((nn (- n))
		  (sin-phi (* sign (sin phi)))
		  (cos-phi (cos phi))
		  (k2sin (bf-1-m*sin^2 phi m))
		  (p (bf-1-m*sin^2 phi n))
		  (real (and (realp n)
                             (realp phi)
                             (realp m))))
	     (cond ((and real
                         (minusp k2sin)
                         (/= n m))
		    (* (signum sin-phi)
		       (complex (bf-elliptic-pi-realpart-m>1 n m (minusp p))
				(bf-elliptic-pi-imagpart-m>1
				 n
                                 m
                                 (abs sin-phi)
                                 (abs cos-phi)
                                 k2sin))))
		   ((not (and real
                              (>= k2sin 0)
			      (or (minusp p)
                                  (< n -1))))
		    (- (* sin-phi
                          (bf-rf (expt cos-phi 2)
                                 k2sin
                                 1.0))
		       (* (/ nn 3)
                          (expt sin-phi 3)
			  (bf-rj (expt cos-phi 2)
                                 k2sin
                                 1.0
                                 p))))
		   ((minusp p)
		    ;; This formula is more sensitive to errors in p
		    ;; and, for m > 1, in 1-m*sin(phi)^2, so compute
		    ;; them with extra precision up to 1/4.
		    (let* ((p (if (< 1/16 (abs p) 1/4)
				  (bf-1-m*sin^2 phi n 1/4)
				  p))
			   (k2sin (if (and (> m 1)
                                           (< 1/16 k2sin 1/4))
				      (bf-1-m*sin^2 phi m 1/4)
				      k2sin))
			   (w (/ m n))
			   (q (bf-1-m*sin^2 phi w)))
		      (- (* sin-phi
			    (bf-rc (* (expt cos-phi 2)
                                      k2sin)
                                   (* p q)))
			 (* (/ w 3)
                            (expt sin-phi 3)
			    (bf-rj (expt cos-phi 2)
                                   k2sin 1.0 q)))))
		   (t
		    (let* ((v (/ (- 1 m)
                                 (- 1 n)))
			   (r (+ (expt cos-phi 2)
                                 (* v (expt sin-phi 2)))))
		      (/ (- (* sin-phi
                               (bf-rf (expt cos-phi 2) k2sin 1.0))
			    (* (/ (* n v) 3)
                               (expt sin-phi 3)
			       (bf-rj (expt cos-phi 2) k2sin 1.0 r))
			    (* n sin-phi (abs cos-phi)
			       (bf-rc k2sin (* p r))))
			 (- 1 n))))))))
    (let* ((cycles (bf-elliptic-period (realpart phi)))
	   (sign (if (evenp cycles) 1 -1)))
      (cond ((zerop cycles)
	     (base n phi m sign))
	    ((or (= m 1) (= n 1))
	     ;; The complete integral is infinite for m = 1 or n = 1.
	     (maxima::elliptic-pi-undefined (maxima::to n)
					    (maxima::to phi)
					    (maxima::to m)))
	    (t
	     (+ (* 2 cycles
                   (bf-elliptic-pi-complete n m))
		(base n phi m sign)))))))

;; For real n > 1, the integrand of elliptic_pi has simple poles at
;; theta = +/- asin(1/sqrt(n)) + k*%pi.  When bf-rj is called with
;; p < 0 and x, y, z >= 0 it returns the Cauchy principal value, so
;; bf-elliptic-pi does too.
;;
;; Write the integral as h/g where
;;
;;   h(theta) = 1/sqrt(1-m*sin(theta)^2)
;;   g(theta) = 1-n*sin(theta)^2
;;
;; For n > 1, g has simple zeroes at theta*, %pi-theta* and multiples
;; of k*%pi.  For m < n, h is smooth near each of them.
;;
;; Replacing n by n - %i*eps,
;;
;;   1-(n-%i*eps)*sin(theta)^2 = g(theta) + %i*eps*sin(theta)^2
;;
;; Near the pole, 1-n*sin(theta)^2 ~= 0 so sin(theta)^2 ~= 1/n, n > 0.
;;
;; When we do this the pole moves to
;;
;;   theta = theta* + %i*eps*sin(theta*)^2/|g'(theta*)|
;;
;; which is just above the real axis.  Thus the integration path is
;; just below the pole.  This is equivalent to indenting the path with
;; a semicircle below the pole.  The path goes counter-clockwise so it
;; contributes +%i*%pi times the residue at the pole:
;;
;;   Res(h/g, theta*) = h(theta*)/g'(theta*)
;;
;; At theta*, sin(theta*) = 1/sqrt(n) and therefore cos(theta*) = sqrt((n-1)/n).
;;
;;   g'(theta*) = -2*n*sin(theta*)*cos(theta*) = -2*sqrt(n-1)
;;   h(theta*) = 1/sqrt(1-m/n) = sqrt(n/(n-m))
;;
;; Hence
;;
;;   Res(h/g, theta*) = -1/2*sqrt(n/(n-1)/(n-m))
;;
;; and the contribution is -%i*%pi*Res(h/g,theta*) for each pole.
;;
;; We need to count every pole between 0 and phi, accounting for the
;; the sign of phi.  With phi = c*%pi + r, |r| <= %pi/2, that is 2*c
;; poles plus sgn(r) if n*sin(r)^2 > 1.  For m > 1 the complete
;; integral, and r past the branch point m*sin(r)^2 = 1, go through
;; bf-rj1, which already includes the term.  The other cases go
;; through bf-rj1, which already gives the n - i0 value.  This matches
;; the branch used by Mathematica and mpmath.
(defun bf-elliptic-pi-residue (n phi m)
  (if (and (realp n) (realp phi) (realp m) (> n 1))
      (let* ((bf-pi (%pi phi))
	     (cycles (bf-elliptic-period phi))
	     (rem (- phi (* cycles bf-pi)))
	     (crossings (+ (if (<= m 1)
			       (* 2 cycles)
			       0)
			   ;; Use the same values of 1-n*sin(phi)^2 and
			   ;; 1-m*sin(phi)^2 as bf-elliptic-pi, so that
			   ;; this agrees with the branch taken by bf-rj
			   ;; when rem is next to the pole.
			   (if (and (minusp (bf-1-m*sin^2 phi n))
				    (>= (bf-1-m*sin^2 phi m) 0))
			       (signum rem)
			       0))))
	(if (zerop crossings)
	    0
	    (* (complex 0 -1)
               crossings
               (/ bf-pi 2)
	       (sqrt (/ n (* (- n 1) (- n m)))))))
      0))

;; inverse_jacobi_sn, inverse_jacobi_cn and inverse_jacobi_dn are
;; computed from F(phi|m) = sin(phi)*rf(cos(phi)^2, 1-m*sin(phi)^2, 1),
;; which follows from DLMF 19.25.5 and the homogeneity of rf.  With
;; phi = am(z|m), sin(phi) = sn(z), cos(phi) = cn(z) and
;; 1-m*sin(phi)^2 = dn(z)^2 (DLMF 22.16(i)), so
;;
;;   z = s*rf(c^2, d^2, 1)
;;
;; where s = sn(z), c^2 = cn(z)^2 and d^2 = dn(z)^2.  The arguments of
;; rf are computed directly from the argument u, in forms that avoid
;; cancellation.
;;
;; For double-float u, a large |u| or |m*u^2| would overflow.  Then u
;; is replaced by v = u*t and 1 by t^2 throughout, where t is a power
;; of 2.  Since t^2 is real and positive, rf(t^2*a, t^2*b, t^2*c) =
;; rf(a,b,c)/t and sqrt(t^2*a) = t*sqrt(a), so this changes only the
;; rounding.  Otherwise t = 1.  Return v and t.  When |u| is huge,
;; t = 2^(-e) underflows to 0 (Maxima does not trap underflow), which
;; is harmless because t is never a divisor, and v is computed by
;; scaling u directly.
;;
;; Scaling is not needed for bigfloats, so we always return u and 1.
(defun bf-inverse-jacobi-scale (u m)
  (let ((e (if (cl:numberp u)
	       (let ((au (cl:abs u))
		     (am (cl:abs m)))
		 (+ (if (zerop au)
                        0
                        (nth-value 1 (cl:decode-float au)))
		    (if (> am 1)
                        (ceiling (nth-value 1 (cl:decode-float am)) 2)
                        0)))
	       0)))
    ;; Scale only when it shrinks u (e > 0); for tiny u, t = 2^(-e)
    ;; would be large and t^2 would overflow.  Without scaling, the
    ;; arguments of rf are about 2^(2*e), and bf-rf overflows near
    ;; 2^997 (it divides by sqrt(epsilon)), so any threshold up to
    ;; about 490 would do.  64 leaves a wide margin and keeps ordinary
    ;; arguments on the unscaled path.
    ;;
    ;; With t = 2^(-s), the arguments of rf run from t^2 = 2^(-2*s) up
    ;; to about 2^(2*e-2*s).  s = ceiling(e/2) centers that range, so
    ;; the smallest argument does not underflow.  It can be the only
    ;; source of a tiny real or imaginary part of the result.  s is at
    ;; least e-480 so that the largest argument stays below 2^960.
    (if (> e 64)
	(let ((s (max (ceiling e 2) (- e 480))))
	  (values (if (cl:complexp u)
		      (cl:complex (cl:scale-float (cl:realpart u) (- s))
				  (cl:scale-float (cl:imagpart u) (- s)))
		      (cl:scale-float u (- s)))
		  (cl:scale-float 1d0 (- s))))
	(values u 1))))

;; Like bf-inverse-jacobi-scale, but for the argument 1/u, without
;; forming 1/u, which overflows for tiny u.  With |u| < 2^e_u,
;; |1/u| < 2^(2-e_u).  Returns v = t/u and t.
(defun bf-inverse-jacobi-scale-recip (u m)
  (let ((e (if (cl:numberp u)
	       (let ((au (cl:abs u))
		     (am (cl:abs m)))
		 (+ (if (zerop au)
                        0
                        (- 2 (nth-value 1 (cl:decode-float au))))
		    (if (> am 1)
                        (ceiling (nth-value 1 (cl:decode-float am)) 2)
                        0)))
	       0)))
    (if (> e 64)
	(let ((s (max (ceiling e 2) (- e 480))))
	  (values (/ (cl:scale-float 1d0 (- s))
                     u)
		  (cl:scale-float 1d0 (- s))))
	(values (/ u) 1))))

;; Compute carefully a^2 - b^2 where a is a real.
;;
;; For real b, a^2-b^2 is compjted as (a-b)*(a+b).
;;
;; For complex b = x+i*y, the real part is (a-x)*(a+x)+y^2 and the
;; imaginary part is -2*x*y.  (a-b)*(a+b) would lose the imaginary
;; part when |b| is tiny compared with a, since then the real parts of
;; a-b and a+b both round to a.  The sign of that imaginary part
;; decides the side of a branch cut of rf.
(defun bf-diff-of-squares (a b)
  (if (realp b)
      (* (- a b) (+ a b))
      (let ((x (realpart b))
	    (y (imagpart b)))
	(complex (+ (* (- a x) (+ a x)) (* y y))
		 (* -2 x y)))))

;; Compute a^2 - b^2, like bf-diff-of-squares, where b = a/u.  For
;; |u| < 2, this is -(1-u^2)*b^2, which is accurate near u = +/-1,
;; where a^2 - b^2 with b = a/u rounded would not be.
(defun bf-diff-of-recip-squares (a b u)
  (if (< (abs u) 2)
      (- (* (bf-diff-of-squares 1 u) (* b b)))
      (bf-diff-of-squares a b)))

;; Convert complex W to the equivalent real value if the imaginary part
;; is exactly 0.
(defun real-if-zero-imag (w)
  (if (and (not (realp w)) (zerop (imagpart w)))
      (realpart w)
      w))

;; Carlson's Rf, with any argument whose imaginary part is exactly
;; zero changed to a real value, so that it is taken on the upper side
;; of the branch cut of rf, as it is for bigfloats, which have no
;; signed zero.  In double float, the sign of a zero imaginary part
;; depends on how the value was computed, and two arguments that
;; should be on the same side of the cut can end up on opposite sides.
;; For inverse_jacobi_sc(-10.0*%i, 0.5), 1+u^2 is computed by
;; bf-diff-of-squares as #C(-99.0 -0.0), while 1+(1-m)*u^2 is
;; #C(-49.0 0.0).  Without the conversion the result is
;; 1.8541-3.5660*%i, which is an inverse of -10*%i but not the limit
;; from either side of the cut; with it, the result is
;; -1.8541-0.1421*%i, the limit from Re(u) < 0, as for bigfloats.
;;
;; The inverse functions call rf only through this function, so their
;; arguments need not be converted first.
(defun bf-inverse-jacobi-rf (x y z)
  (bf-rf (real-if-zero-imag x)
	 (real-if-zero-imag y)
	 (real-if-zero-imag z)))

;; Compute f*rf(x,y,z), where SZ is sqrt(z).
;;
;; After scaling (bf-inverse-jacobi-scale), z = t^2 can be negligible
;; next to x and y, and can even underflow.  It can still be the only
;; source of a tiny real or imaginary part of the result.  For
;; inverse_jacobi_sn(1e300, 0.5), x and y are negative reals and z is
;; the only source of the real part, 1.414e-300.  So when z is
;; negligible, use
;;
;;   rf(x,y,z) = rf(x,y,0) - sqrt(z)/(sqrt(x)*sqrt(y)) + O(z)
;;
;; which follows from d(rf)/dz = -1/(2*sqrt(x*y*z)) + O(1) as z -> 0.
;; With |z| < 2^-120*min(|x|,|y|), the O(z) term is far below the
;; rounding error.  The correction must be on the same branch as rf,
;; so its square roots must take X and Y on the same side of their
;; cut as bf-inverse-jacobi-rf does.  So X and Y are made real here
;; when their imaginary part is exactly zero, as bf-inverse-jacobi-rf
;; would make them.  Without that, inverse_jacobi_sc(-1e30*%i, 0.5),
;; which uses the expansion, would be -1.8541+1.414e-30*%i instead of
;; -1.8541-1.414e-30*%i.  F*sqrt(z) is formed before dividing, so the
;; correction does not underflow unless the result itself does.
;; Bigfloats do not underflow, so they always use rf directly.
(defun bf-inverse-jacobi-rf-small-z (f x y z sz)
  (let ((x (real-if-zero-imag x))
	(y (real-if-zero-imag y)))
    (if (and (cl:numberp x)
             (cl:numberp y)
	     (not (zerop x))
             (not (zerop y))
	     (< (abs z)
                (* (cl:scale-float 1d0 -120)
                   (min (abs x) (abs y)))))
	(- (* f (bf-inverse-jacobi-rf x y 0))
	   (/ (/ (* f sz)
                 (sqrt x))
              (sqrt y)))
	(* f
           (bf-inverse-jacobi-rf x y z)))))

;; Choose between two ways, A and B, of computing the same value.
;; SIZE-A and SIZE-B are the magnitudes of the terms in A and B that
;; can cancel.  The rounding error of a sum is proportional to the
;; magnitude of its terms, so the form with the smaller terms is the
;; more accurate one.
(defmacro bf-inverse-jacobi-choose (size-a a size-b b)
  `(if (< ,size-a ,size-b) ,a ,b))

;; v*rf(t^2-v^2, t^2-m*v^2, t^2), which is inverse_jacobi_sn(v/t,m).
;; V and TT are the scaled argument and the scale factor t, and S2 is
;; t^2-v^2.  M1 is 1-m, given separately so that callers that use
;; other forms of the arguments can pass an exact value (see
;; bf-inverse-jacobi-sc).
(defun bf-inverse-jacobi-sn-aux (v tt s2 m m1)
  (let* ((t2 (* tt tt))
	 (v2 (* v v))
	 (mv2 (* m v2))
	 (m1v2 (* m1 v2)))
    ;; d^2 = 1-m*u^2 (scaled: t^2-m*v^2), computed as either
    ;;
    ;;   A: 1-m*u^2
    ;;   B: (1-u^2)+(1-m)*u^2
    ;;
    ;; A cancels when m*u^2 is near 1, as when u and m are both near
    ;; 1.  Then the terms of B are both small: 1-u^2 is accurate
    ;; because it is computed as (1-u)*(1+u), and 1-m is exact.  B
    ;; cancels when u is large and m is not near 1, where A is fine.
    (bf-inverse-jacobi-rf-small-z
     v
     s2
     (bf-inverse-jacobi-choose (abs mv2)
                               (- t2 mv2)
			       (+ (abs s2) (abs m1v2))
                               (+ s2 m1v2))
     t2 tt)))

;; Signal an error for an argument U where the inverse Jacobi function
;; NAME with parameter M has a pole.
(defun bf-inverse-jacobi-pole (name u m)
  (maxima::merror (intl:gettext "~A: ~A(~:M, ~:M) is undefined.")
		  name name (maxima::to u) (maxima::to m)))

;; Compute inverse_jacobi_sn.  It is defined by the integral in DLMF
;; 22.15.12 (https://dlmf.nist.gov/22.15.E12), and is F(asin(u)|m)
;; (A&S 17.4.45, https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  With
;; sn = u, cn^2 = 1-u^2 and dn^2 = 1-m*u^2, DLMF 19.25.5
;; (https://dlmf.nist.gov/19.25.E5) and the homogeneity of rf (which
;; follows from its definition, DLMF 19.16.1,
;; https://dlmf.nist.gov/19.16.E1) give
;;
;;   inverse_jacobi_sn(u,m) = u*rf(1-u^2, 1-m*u^2, 1)
;;
;; This uses Carlson's Rf.  No reflection is needed
;; for Re(u) < 0, as it is for inverse_jacobi_cn and
;; inverse_jacobi_dn, because Re(asin(u)) is always in [-%pi/2,
;; %pi/2], where the form above holds.
(defun bf-inverse-jacobi-sn (u m)
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale u m)
    (let ((s2 (bf-diff-of-squares tt v)))
      ;; For m = 1, u = +/-1 is a pole, where rf(0, 0, 1) would not
      ;; converge.
      (when (and (= m 1) (zerop s2))
	(bf-inverse-jacobi-pole "inverse_jacobi_sn" u m))
      (bf-inverse-jacobi-sn-aux v tt s2 m (- 1 m)))))

;; jacobi_ns = 1/jacobi_sn (DLMF 22.2.4, https://dlmf.nist.gov/22.2.E4),
;; so inverse_jacobi_ns(u,m) = inverse_jacobi_sn(1/u,m) (DLMF 22.15.21,
;; https://dlmf.nist.gov/22.15.E21; A&S 17.4.48,
;; https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  This is computed without
;; forming 1/u.
(defun bf-inverse-jacobi-ns (u m)
  ;; u = 0 is on the branch cut, where the limits from either side
  ;; differ.
  (when (zerop u)
    (bf-inverse-jacobi-pole "inverse_jacobi_ns" u m))
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale-recip u m)
    (let ((s2 (bf-diff-of-recip-squares tt v u)))
      ;; For m = 1, u = +/-1 is a pole.
      (when (and (= m 1) (zerop s2))
	(bf-inverse-jacobi-pole "inverse_jacobi_ns" u m))
      (bf-inverse-jacobi-sn-aux v tt s2 m (- 1 m)))))

;; inverse_jacobi_sc(u,m) is defined by the integral in DLMF 22.15.20
;; (https://dlmf.nist.gov/22.15.E20), and is F(atan(u)|m) (A&S 17.4.41,
;; https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  With sn =
;; u/sqrt(1+u^2), cn^2 = 1/(1+u^2) and dn^2 = (1+(1-m)*u^2)/(1+u^2),
;; homogeneity gives
;;
;;   inverse_jacobi_sc(u,m) = u*rf(1+u^2, 1+(1-m)*u^2, 1)
;;
;; which is inverse_jacobi_sn's u*rf(1-u^2, 1-m*u^2, 1) with -u^2 for
;; u^2 in the first argument and m-1 for m in the second.  So this uses
;; bf-inverse-jacobi-sn-aux with s2 = t^2+v^2, m-1, and the exact
;; difference -m for 1-(m-1).  (Using inverse_jacobi_sc(u,m) =
;; -%i*inverse_jacobi_sn(%i*u,1-m) (A&S 16.20.1,
;; https://personal.math.ubc.ca/~cbm/aands/page_574.htm) instead
;; would round 1-m, losing
;; accuracy near the branch points u = +/- %i/sqrt(1-m) when m is
;; small.)  As for inverse_jacobi_sn, no reflection is needed, since
;; Re(atan(u)) is always in (-%pi/2, %pi/2).
(defun bf-inverse-jacobi-sc (u m)
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale u (- 1 m))
    ;; s2 = t^2+v^2 = t^2-(%i*v)^2.  bf-diff-of-squares keeps the
    ;; imaginary part when v is near +/- %i*t.
    (let ((s2 (bf-diff-of-squares tt (* #c(0 1)
                                        v))))
      ;; For m = 0, u = +/- %i is a pole, where rf(0, 0, 1) would not
      ;; converge.
      (when (and (zerop m) (zerop s2))
	(bf-inverse-jacobi-pole "inverse_jacobi_sc" u m))
      (bf-inverse-jacobi-sn-aux v tt s2 (- m 1) (- m)))))

;; inverse_jacobi_sd(u,m) is defined by the integral in DLMF 22.15.16
;; (https://dlmf.nist.gov/22.15.E16), and is F(asin(u/sqrt(1+m*u^2))|m)
;; (A&S 17.4.51, https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  With sn =
;; u/sqrt(1+m*u^2), cn^2 = (1-(1-m)*u^2)/(1+m*u^2) and dn^2 =
;; 1/(1+m*u^2), homogeneity gives
;;
;;   inverse_jacobi_sd(u,m) = u*rf(1-(1-m)*u^2, 1+m*u^2, 1)
;;
;; This is bf-inverse-jacobi-sn-aux with s2 = t^2-(1-m)*v^2, -m for m,
;; and the exact difference 1 between the coefficients of u^2 in the
;; second and first arguments.
(defun bf-inverse-jacobi-sd-aux (v tt w2 m)
  (let* ((v2 (* v v))
	 (m1v2 (* (- 1 m)
                  v2))
	 (mv2 (* m v2)))
    ;; s2 = 1-(1-m)*u^2 (scaled: t^2-(1-m)*v^2), computed as either
    ;;
    ;;   A: 1-(1-m)*u^2
    ;;   B: (1-u^2)+m*u^2
    ;;
    ;; where W2 is 1-u^2 (scaled: t^2-v^2).  A cancels near the branch
    ;; points u = +/- 1/sqrt(1-m), where the rounding of 1-m matters
    ;; when m is small.  B is accurate there, but cancels when u is
    ;; large and m is near 1, where A is fine.
    (bf-inverse-jacobi-sn-aux
     v tt
     (bf-inverse-jacobi-choose (abs m1v2)
                               (- (* tt tt)
                                  m1v2)
			       (+ (abs w2)
                                  (abs mv2))
                               (+ w2 mv2))
     (- m) 1)))

(defun bf-inverse-jacobi-sd (u m)
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale u (- 1 m))
    (bf-inverse-jacobi-sd-aux v
                              tt
                              (bf-diff-of-squares tt v)
                              m)))

;; jacobi_ds = 1/jacobi_sd (DLMF 22.2.7, https://dlmf.nist.gov/22.2.E7),
;; so inverse_jacobi_ds(u,m) = inverse_jacobi_sd(1/u,m) (DLMF 22.15.22,
;; https://dlmf.nist.gov/22.15.E22; A&S 17.4.50,
;; https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  This is computed without
;; forming 1/u.
(defun bf-inverse-jacobi-ds (u m)
  ;; u = 0 is on the branch cut, where the limits from either side
  ;; differ.
  (when (zerop u)
    (bf-inverse-jacobi-pole "inverse_jacobi_ds" u m))
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale-recip u (- 1 m))
    (bf-inverse-jacobi-sd-aux v
                              tt
                              (bf-diff-of-recip-squares tt v u)
                              m)))

;; jacobi_cs = 1/jacobi_sc (DLMF 22.2.9, https://dlmf.nist.gov/22.2.E9),
;; so inverse_jacobi_cs(u,m) = inverse_jacobi_sc(1/u,m) (DLMF 22.15.23,
;; https://dlmf.nist.gov/22.15.E23; A&S 17.4.42,
;; https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  This is computed without
;; forming 1/u.  With v = t/u, s2 = t^2+v^2 = t^2-(%i*v)^2, and %i*v =
;; t/(-%i*u), so bf-diff-of-recip-squares computes it accurately near
;; the poles u = +/- %i.
(defun bf-inverse-jacobi-cs (u m)
  ;; inverse_jacobi_cs(0,m) = K(m), as the simplifier gives for an
  ;; exact 0.
  (when (zerop u)
    (return-from bf-inverse-jacobi-cs
      (bf-elliptic-k m)))
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale-recip u (- 1 m))
    (let ((s2 (bf-diff-of-recip-squares tt (* #c(0 1) v) (* #c(0 -1) u))))
      ;; For m = 0, u = +/- %i is a pole.
      (when (and (zerop m) (zerop s2))
	(bf-inverse-jacobi-pole "inverse_jacobi_cs" u m))
      (bf-inverse-jacobi-sn-aux v tt s2 (- m 1) (- m)))))

;; True if U is on the negative imaginary axis.  -0d0 is not included.
;;
;; The formulas for inverse_jacobi_cn and inverse_jacobi_dn depend on
;; u only through u^2, and use the sign of Re(u) to choose between u
;; and -u.  When Re(u) = 0 that does not work, since u and -u have the
;; same u^2 and neither has Re(u) < 0.  The formulas are right for
;; Im(u) > 0, as the limit from Re(u) > 0, since then every argument
;; of rf with a zero imaginary part is taken on the upper side of the
;; branch cut (bf-inverse-jacobi-rf).  For Im(u) < 0, the callers
;; instead use the reflection f(u|m) =
;; conjugate(f(conjugate(u)|conjugate(m))), the Schwarz reflection
;; principle (DLMF 1.10.5, https://dlmf.nist.gov/1.10.E5).  It holds
;; because sqrt and rf commute with conjugation off their branch cuts;
;; for rf this follows from its definition (DLMF 19.16.1,
;; https://dlmf.nist.gov/19.16.E1).
(defun bf-negative-imaginary-axis-p (u)
  (and (not (realp u))
       (zerop (realpart u))
       (minusp (imagpart u))))

;; Compute asech(u).
(defun bf-inverse-jacobi-asech (u)
  (maxima::take '(maxima::%asech) (maxima::to u)))

;; Compute acosh(u).
(defun bf-inverse-jacobi-acosh (u)
  (maxima::take '(maxima::%acosh) (maxima::to u)))

;; The part of inverse_jacobi_cn after scaling, for the argument
;; v/t.  V and TT are the scaled argument and the scale factor t, S2 is
;; t^2-v^2, and REFLECT is true when the real part of the argument is
;; negative.
(defun bf-inverse-jacobi-cn-aux (v tt s2 m reflect)
  (let* ((t2 (* tt tt))
	 (v2 (* v v))
	 (ms2 (* m s2))
	 ;; d^2 = 1-m*(1-u^2) (scaled: t^2-m*(t^2-v^2)), computed as
	 ;; either
	 ;;
	 ;;   A: 1-m*(1-u^2)
	 ;;   B: (1-m)+m*u^2
	 ;;
	 ;; A cancels when m*(1-u^2) is near 1, as when u is small and
	 ;; m is near 1.  Then the terms of B are both small: 1-m is
	 ;; exact and m*u^2 is small.  B cancels when 1-m and m*u^2
	 ;; have opposite signs and similar size, as when m < 0 and u is
	 ;; near 1.  Then A is fine, since 1-u^2 is small.
	 (d2 (bf-inverse-jacobi-choose (abs ms2)
                                       (- t2 ms2)
				       (+ (abs (* (- 1 m)
                                                  t2))
                                          (abs (* m v2)))
				       (+ (* (- 1 m)
                                             t2)
                                          (* m v2))))
	 (z (bf-inverse-jacobi-rf-small-z (sqrt s2) v2 d2 t2 tt)))
    (if reflect
	(- (* 2 (bf-elliptic-k m)) z)
	z)))

;; inverse_jacobi_cn(u,m) is defined by the integral in DLMF 22.15.13
;; (https://dlmf.nist.gov/22.15.E13), and is F(acos(u)|m) (A&S 17.4.52,
;; https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  DLMF 19.25.5
;; (https://dlmf.nist.gov/19.25.E5) gives F(phi|m) in terms of rf only for 0 <= Re(phi) <= %pi/2, and,
;; since F is odd, for |Re(phi)| <= %pi/2.  Re(acos(u)) is in [0,%pi/2]
;; when Re(u) >= 0, so then
;;
;;   inverse_jacobi_cn(u,m) = sqrt(1-u^2)*rf(u^2, 1-m*(1-u^2), 1)
;;
;; When Re(u) < 0, Re(acos(u)) > %pi/2.  Then acos(u) = %pi-acos(-u),
;; and F(phi+%pi|m) = F(phi|m) + 2*K(m) (A&S 17.4.3,
;; https://personal.math.ubc.ca/~cbm/aands/page_592.htm), with F odd,
;; gives
;;
;;   inverse_jacobi_cn(u,m) = 2*K(m) - inverse_jacobi_cn(-u,m)
;;                          = 2*K(m) - sqrt(1-u^2)*rf(u^2, 1-m*(1-u^2), 1)
(defun bf-inverse-jacobi-cn (u m)
  ;; cn(z|1) = sech(z), A&S 16.6.2
  ;; (https://personal.math.ubc.ca/~cbm/aands/page_571.htm) and DLMF
  ;; Table 22.5.4 (https://dlmf.nist.gov/22.5.T4).
  (when (= m 1)
    (return-from bf-inverse-jacobi-cn
      (bf-inverse-jacobi-asech u)))
  (when (bf-negative-imaginary-axis-p u)
    (return-from bf-inverse-jacobi-cn
      (conjugate (bf-inverse-jacobi-cn (conjugate u)
                                       (conjugate m)))))
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale u m)
    (bf-inverse-jacobi-cn-aux v
                              tt
                              (bf-diff-of-squares tt v)
                              m
			      (minusp (realpart u)))))

;; jacobi_nc = 1/jacobi_cn (DLMF 22.2.5, https://dlmf.nist.gov/22.2.E5),
;; so inverse_jacobi_nc(u,m) = inverse_jacobi_cn(1/u,m) (DLMF 22.15.19,
;; https://dlmf.nist.gov/22.15.E19; A&S 17.4.49,
;; https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  This is computed without
;; forming 1/u.  1/u has the sign of the real part of u, and is on the
;; negative imaginary axis when u is on the positive one.
(defun bf-inverse-jacobi-nc (u m)
  ;; nc(z|1) = nd(z|1) = cosh(z), the reciprocal of sech(z) (DLMF Table
  ;; 22.5.4, https://dlmf.nist.gov/22.5.T4), so the inverse is acosh(u).
  (when (= m 1)
    (return-from bf-inverse-jacobi-nc
      (bf-inverse-jacobi-acosh u)))
  ;; For m /= 1, u = 0 is on the branch cut, where the limits from
  ;; either side differ.
  (when (zerop u)
    (bf-inverse-jacobi-pole "inverse_jacobi_nc" u m))
  (when (bf-negative-imaginary-axis-p (conjugate u))
    (return-from bf-inverse-jacobi-nc
      (conjugate (bf-inverse-jacobi-nc (conjugate u)
                                       (conjugate m)))))
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale-recip u m)
    (bf-inverse-jacobi-cn-aux v
                              tt
                              (bf-diff-of-recip-squares tt v u)
                              m
			      (minusp (realpart u)))))

;; inverse_jacobi_cd(u,m) is defined by the integral in DLMF 22.15.15
;; (https://dlmf.nist.gov/22.15.E15); see also A&S 17.4.46
;; (https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  The imaginary-modulus
;; transformation cn(z,i*k) = cd(z/k1',k1) (DLMF 22.17.7,
;; https://dlmf.nist.gov/22.17.E7), with k1^2 = m, gives
;; cd(z|m) = cn(sqrt(1-m)*z|m/(m-1)), so
;;
;;   inverse_jacobi_cd(u,m) = inverse_jacobi_cn(u,m/(m-1))/sqrt(1-m)
;;
;; With 1-m/(m-1)*(1-u^2) = (1-m*u^2)/(1-m), this is, for Re(u) >= 0,
;;
;;   sqrt(1-u^2)*rf(u^2, (1-m*u^2)/(1-m), 1)/sqrt(1-m)
;;
;; and the reflection for Re(u) < 0 uses 2*K(m/(m-1))/sqrt(1-m), with
;; K(m/(m-1)) = rf(0, 1/(1-m), 1) (DLMF 19.25.1,
;; https://dlmf.nist.gov/19.25.E1).  The reflection is the one for
;; inverse_jacobi_cn, since cd(z+2*K) = -cd(z) (DLMF Table 22.4.3,
;; https://dlmf.nist.gov/22.4.T3) and cd is even, so
;; cd(2*K-z) = -cd(z).  As for inverse_jacobi_dn, for tiny
;; |1-m| the arguments of rf are multiplied by 2^-600 so that the
;; divisions by 1-m do not overflow.  For real m < 1, multiplying the
;; arguments of rf by 1-m (homogeneity) gives a form with no division:
;;
;;   sqrt(1-u^2)*rf((1-m)*u^2, 1-m*u^2, 1-m)
;;
;; This is the part after scaling, for the argument v/t.  V and TT are
;; the scaled argument and the scale factor t, S2 is t^2-v^2, and
;; REFLECT is true when the real part of the argument is negative.  For
;; real m > 1 it computes the limit from Im(m) > 0 (see
;; bf-inverse-jacobi-cd).
(defun bf-inverse-jacobi-cd-aux (v tt s2 m reflect)
  (let* ((upper-p (and (realp m) (> m 1)))
         (t2 (* tt tt))
	 (v2 (* v v))
	 (m1 (- 1 m))
	 (mv2 (* m v2))
	 (m1v2 (* m1 v2))
	 ;; d^2 = 1-m*u^2 (scaled: t^2-m*v^2), chosen as in
	 ;; bf-inverse-jacobi-sn-aux.
	 (d2 (bf-inverse-jacobi-choose (abs mv2)
                                       (- t2 mv2)
				       (+ (abs s2)
                                          (abs m1v2))
                                       (+ s2 m1v2))))
    (if (and (realp m) (< m 1))
	(let ((z (bf-inverse-jacobi-rf-small-z (sqrt s2)
                                               m1v2
                                               d2
                                               (* m1 t2)
					       (* (sqrt m1)
                                                  tt))))
	  (if reflect
	      (- (* 2 (bf-elliptic-k m)) z)
	      z))
	(let* ((am (if (and
                        (cl:numberp m1)
                        (< (abs m1)
                           (expt 2d0 -500)))
		       (expt 2d0 -600)
		       1))
	       ;; For real m > 1, 1-m is on the cut of sqrt.  The
	       ;; arguments of rf that are negative reals are taken on
	       ;; the upper side of its cut, which is the limit from
	       ;; Im(m) > 0, so take sqrt(1-m) from that side too.
	       (ph (/ (sqrt am)
		      (if upper-p
			  (* #c(0 -1) (sqrt (- m1)))
			  (sqrt m1))))
	       ;; Likewise, when 1-u^2 is a negative real, take its sqrt
	       ;; from the side that becomes the usual one after the
	       ;; conjugation in bf-inverse-jacobi-cd or
	       ;; bf-inverse-jacobi-dc.
	       (s (if (and upper-p (realp s2) (minusp s2))
		      (* #c(0 -1) (sqrt (- s2)))
		      (sqrt s2)))
	       (z (bf-inverse-jacobi-rf-small-z (* s ph)
						(* am v2)
                                                (/ (* am d2)
                                                   m1)
                                                (* am t2)
						(* (sqrt am)
                                                   tt))))
	  (if reflect
	      (- (* 2 ph (bf-inverse-jacobi-rf 0
                                               (/ am m1)
                                               am))
		 z)
	      z)))))

;; inverse_jacobi_cd(u,m), except that for real m > 1 it is the limit
;; from Im(m) > 0, which is what bf-inverse-jacobi-cd-aux computes.
;; This is the part of bf-inverse-jacobi-cd that depends on u: the
;; reflection for the negative imaginary axis, the scaling, and
;; t^2-v^2.
(defun bf-inverse-jacobi-cd-from-above (u m)
  (when (bf-negative-imaginary-axis-p u)
    (return-from bf-inverse-jacobi-cd-from-above
      (conjugate (bf-inverse-jacobi-cd-from-above (conjugate u)
                                                  (conjugate m)))))
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale u m)
    (bf-inverse-jacobi-cd-aux v
                              tt
                              (bf-diff-of-squares tt v)
                              m
			      (minusp (realpart u)))))

;; Compute inverse_jacobi_cd(u,m).
;;
;; For real m > 1, m is on a branch cut, and the result is the limit
;; from Im(m) < 0, as for elliptic_kc and inverse_jacobi_cn.  The
;; general formula cannot compute that directly: rf takes the negative
;; reals 1/(1-m) and (1-m*u^2)/(1-m) on the upper side of its cut,
;; which is the limit from Im(m) > 0, while sqrt takes 1-m on the
;; upper side of its cut, which is the limit from Im(m) < 0.  So
;; bf-inverse-jacobi-cd-aux takes sqrt(1-m) from the side for
;; Im(m) > 0 too, which gives the limit from Im(m) > 0, and this
;; computes that at conjugate(u) and conjugates the result:
;;
;;   inverse_jacobi_cd(u,m-%i*0) = conjugate(inverse_jacobi_cd(conjugate(u),m+%i*0))
(defun bf-inverse-jacobi-cd (u m)
  ;; cd(z|1) = 1.
  (when (= m 1)
    (bf-inverse-jacobi-pole "inverse_jacobi_cd" u m))
  (if (and (realp m) (> m 1))
      (conjugate (bf-inverse-jacobi-cd-from-above (conjugate u) m))
      (bf-inverse-jacobi-cd-from-above u m)))

;; jacobi_dc = 1/jacobi_cd (DLMF 22.2.8, https://dlmf.nist.gov/22.2.E8),
;; so inverse_jacobi_dc(u,m) = inverse_jacobi_cd(1/u,m) (DLMF 22.15.18,
;; https://dlmf.nist.gov/22.15.E18; A&S 17.4.47,
;; https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  This is
;; computed as in bf-inverse-jacobi-cd, without forming 1/u.

;; bf-inverse-jacobi-cd-from-above for the argument 1/u.  1/u has the
;; sign of the real part of u, and is on the negative imaginary axis
;; when u is on the positive one.
(defun bf-inverse-jacobi-dc-from-above (u m)
  (when (bf-negative-imaginary-axis-p (conjugate u))
    (return-from bf-inverse-jacobi-dc-from-above
      (conjugate (bf-inverse-jacobi-dc-from-above (conjugate u)
                                                  (conjugate m)))))
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale-recip u m)
    (bf-inverse-jacobi-cd-aux v
                              tt
                              (bf-diff-of-recip-squares tt v u)
                              m
			      (minusp (realpart u)))))

(defun bf-inverse-jacobi-dc (u m)
  ;; dc(z|1) = 1.
  (when (= m 1)
    (bf-inverse-jacobi-pole "inverse_jacobi_dc" u m))
  ;; u = 0 is on the branch cut, where the limits from either side
  ;; differ.
  (when (zerop u)
    (bf-inverse-jacobi-pole "inverse_jacobi_dc" u m))
  ;; For real m > 1, use the limit from Im(m) < 0, as in
  ;; bf-inverse-jacobi-cd.
  (if (and (realp m) (> m 1))
      (conjugate (bf-inverse-jacobi-dc-from-above (conjugate u) m))
      (bf-inverse-jacobi-dc-from-above u m)))

;; The part of inverse_jacobi_dn after scaling, for the argument v/t.
;; V and TT are the scaled argument and the scale factor t, S2 is
;; t^2-v^2, REFLECT is true when the real part of the argument is
;; negative, and REAL-FORM-P is true when the argument is real and in
;; [0,1].
(defun bf-inverse-jacobi-dn-aux (v tt s2 m reflect real-form-p)
  (let* ((t2 (* tt tt))
	 (v2 (* v v))
	 ;; c2 = u^2-(1-m) = m*cn(z)^2 (scaled: v^2-(1-m)*t^2),
	 ;; computed as either
	 ;;
	 ;;   A: u^2-(1-m)
	 ;;   B: m-(1-u^2)
	 ;;
	 ;; Both cancel when u^2 is near 1-m, near the zero of cn.
	 ;; When m is small and u is near 1, the terms of A are near 1
	 ;; and 1-m has lost the low bits of m, while the terms of B are
	 ;; small: m is exact and 1-u^2 is accurate because it is
	 ;; computed as (1-u)*(1+u).  When m is near 1 and u is small,
	 ;; the terms of B are near 1, while those of A are small: u^2
	 ;; is accurate and 1-m is exact.
	 (c2 (bf-inverse-jacobi-choose (+ (abs v2)
                                          (abs (* (- 1 m)
                                                  t2)))
				       (- v2
                                          (* (- 1 m)
                                             t2))
				       (+ (abs (* m t2))
                                          (abs s2))
				       (- (* m t2)
                                          s2))))
    (cond ((and real-form-p
                (realp m)
                (< 0 m 1)
                (>= c2 0))
	   (bf-inverse-jacobi-rf-small-z (sqrt s2)
                                         c2
                                         (* m v2)
                                         (* m t2)
					 (* (sqrt m)
                                            tt)))
	  (t
	   (let* ((am (if (and (cl:numberp m)
                               (< (abs m)
                                  (expt 2d0 -500)))
			  (expt 2d0 -600)
			  1))
		  (ph (/ (sqrt am)
                         (sqrt m)))
		  (z (bf-inverse-jacobi-rf-small-z (* (sqrt s2)
                                                      ph)
						   (* am v2)
                                                   (/ (* am c2)
                                                      m)
                                                   (* am t2)
						   (* (sqrt am)
                                                      tt))))
	     (if reflect
		 (- (* 2 ph
                       (bf-inverse-jacobi-rf 0
                                             (/ (* am (- m 1))
                                                m)
                                             am))
		    z)
		 z))))))

;; inverse_jacobi_dn(u,m) is the z with dn(z|m) = u, defined by the
;; integral in DLMF 22.15.14 (https://dlmf.nist.gov/22.15.E14); see
;; also A&S 17.4.44 (https://personal.math.ubc.ca/~cbm/aands/page_596.htm).
;; From Gradshteyn & Ryzhik 8.153.6 (DLMF 22.17.4,
;; https://dlmf.nist.gov/22.17.E4), dn(z|m) = cn(sqrt(m)*z|1/m), so
;; sqrt(m)*z = inverse_jacobi_cn(u,1/m), and
;;
;;   inverse_jacobi_dn(u,m) = inverse_jacobi_cn(u,1/m)/sqrt(m)
;;
;; Using the formula for inverse_jacobi_cn with parameter 1/m (see
;; above for why Re(u) < 0 is different),
;;
;;   Re(u) >= 0:  inverse_jacobi_cn(u,1/m) = sqrt(1-u^2)*rf(u^2, 1-(1-u^2)/m, 1)
;;   Re(u) < 0:   inverse_jacobi_cn(u,1/m) = 2*K(1/m) - sqrt(1-u^2)*rf(u^2, 1-(1-u^2)/m, 1)
;;
;; We directly call inverse_jacobi_cn(u,1/m) because computing 1/m
;; first and then 1-(1/m)*(1-u^2) loses accuracy when m is near 1 and
;; u^2 is near 1-m (near the zero of cn), because the rounding error
;; in 1/m is not small compared with the result.  So this is rewritten
;; without 1/m, as
;;
;;   1-(1-u^2)/m = (u^2-(1-m))/m
;;
;; where 1-m is exact for m near 1.  Similarly, K(1/m) = rf(0, 1-1/m, 1)
;; is computed as rf(0, (m-1)/m, 1).  This gives
;;
;;   Re(u) >= 0:  z = sqrt(1-u^2)*rf(u^2, (u^2-(1-m))/m, 1)/sqrt(m)
;;   Re(u) < 0:   z = 2*rf(0, (m-1)/m, 1)/sqrt(m)
;;                    - sqrt(1-u^2)*rf(u^2, (u^2-(1-m))/m, 1)/sqrt(m)
;;
;; For real m in (0,1) and real u in [sqrt(1-m),1], where z is real and
;; in [0,K(m)], multiplying the arguments of rf by m (homogeneity) gives
;; a form with no division by m at all:
;;
;;   z = sqrt(1-u^2)*rf(u^2-(1-m), m*u^2, m)
;;
;; For double-float m with |m| < 2^-500, (u^2-(1-m))/m and (m-1)/m are
;; about -1/m and would overflow, in the division itself or in bf-rf.
;; The scaling of u above does not help, since this comes from m.  So
;; the arguments of rf are multiplied by 2^-600 before dividing by m,
;; and since rf(c*a, c*b, c*c') = rf(a,b,c')/sqrt(c), the result of rf
;; by sqrt(2^-600) = 2^-300.
(defun bf-inverse-jacobi-dn (u m)
  ;; dn(z|1) = sech(z), A&S 16.6.3
  ;; (https://personal.math.ubc.ca/~cbm/aands/page_571.htm) and DLMF
  ;; Table 22.5.4 (https://dlmf.nist.gov/22.5.T4).
  (when (= m 1)
    (return-from bf-inverse-jacobi-dn
      (bf-inverse-jacobi-asech u)))
  (when (bf-negative-imaginary-axis-p u)
    (return-from bf-inverse-jacobi-dn
      (conjugate (bf-inverse-jacobi-dn (conjugate u) (conjugate m)))))
  ;; For real m < 0, the formula divides by sqrt(m), with m on the cut
  ;; of sqrt.  For real m in (0,1) and Re(u) < 0, the reflection uses
  ;; K(1/m), with 1/m on the cut of K.  In both cases the same side of
  ;; the cut is taken for u and conjugate(u), so the results would not
  ;; be conjugates, as they should be for real m.  So compute only the
  ;; one with Im(u) < 0, and use the reflection principle (DLMF 1.10.5,
  ;; https://dlmf.nist.gov/1.10.E5) for the other.
  (when (and (realp m)
             (< m 1)
             (or (minusp m)
                 (minusp (realpart u)))
             (plusp (imagpart u)))
    (return-from bf-inverse-jacobi-dn
      (conjugate (bf-inverse-jacobi-dn (conjugate u) m))))
  (when (= u 1)
    (return-from bf-inverse-jacobi-dn
      (float 0 u)))
  ;; dn's R_F arguments, u^2, (u^2-(1-m))/m and 1, do not grow with m,
  ;; so scale on u alone.
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale u 0)
    (bf-inverse-jacobi-dn-aux v
                              tt
                              (bf-diff-of-squares tt v)
                              m
			      (minusp (realpart u))
			      (and (realp u)
                                   (<= 0 u 1)))))

;; jacobi_nd = 1/jacobi_dn (DLMF 22.2.6, https://dlmf.nist.gov/22.2.E6),
;; so inverse_jacobi_nd(u,m) = inverse_jacobi_dn(1/u,m) (DLMF 22.15.17,
;; https://dlmf.nist.gov/22.15.E17; A&S 17.4.43,
;; https://personal.math.ubc.ca/~cbm/aands/page_596.htm).  This is computed without
;; forming 1/u.  1/u has the sign of the real part of u, is on the
;; negative imaginary axis when u is on the positive one, and is in
;; [0,1] when u >= 1.
(defun bf-inverse-jacobi-nd (u m)
  ;; nc(z|1) = nd(z|1) = cosh(z), the reciprocal of sech(z) (DLMF Table
  ;; 22.5.4, https://dlmf.nist.gov/22.5.T4), so the inverse is acosh(u).
  (when (= m 1)
    (return-from bf-inverse-jacobi-nd
      (bf-inverse-jacobi-acosh u)))
  ;; For m /= 1, u = 0 is on the branch cut, where the limits from
  ;; either side differ.
  (when (zerop u)
    (bf-inverse-jacobi-pole "inverse_jacobi_nd" u m))
  (when (bf-negative-imaginary-axis-p (conjugate u))
    (return-from bf-inverse-jacobi-nd
      (conjugate (bf-inverse-jacobi-nd (conjugate u)
                                       (conjugate m)))))
  ;; As in bf-inverse-jacobi-dn, for real m < 0, or real m in (0,1)
  ;; and Re(u) < 0, compute only the result with Im(1/u) < 0, that is,
  ;; Im(u) > 0, and use the reflection principle for the other.
  (when (and (realp m)
             (< m 1)
             (or (minusp m)
                 (minusp (realpart u)))
             (minusp (imagpart u)))
    (return-from bf-inverse-jacobi-nd
      (conjugate (bf-inverse-jacobi-nd (conjugate u) m))))
  (when (= u 1)
    (return-from bf-inverse-jacobi-nd
      (float 0 u)))
  (multiple-value-bind (v tt)
      (bf-inverse-jacobi-scale-recip u 0)
    (bf-inverse-jacobi-dn-aux v
                              tt
                              (bf-diff-of-recip-squares tt v u)
                              m
			      (minusp (realpart u))
			      (and (realp u)
                                   (>= u 1)))))

(in-package :maxima)

;; If U and M are numbers (float, bigfloat, or complex), evaluate the
;; inverse Jacobi function FN, one of the bigfloat::bf-inverse-jacobi-*
;; functions, numerically.  Otherwise return NIL.
(defun inverse-jacobi-numerical-eval (fn u m)
  (let (args)
    (cond ((float-numerical-eval-p u m)
	   (to (funcall fn (bigfloat:to ($float u)) (bigfloat:to ($float m)))))
	  ((setf args (complex-float-numerical-eval-p u m))
	   (destructuring-bind (u m)
	       args
	     (to (funcall fn (bigfloat:to ($float u)) (bigfloat:to ($float m))))))
	  ((bigfloat-numerical-eval-p u m)
	   (to (funcall fn (bigfloat:to ($bfloat u)) (bigfloat:to ($bfloat m)))))
	  ((setf args (complex-bigfloat-numerical-eval-p u m))
	   (destructuring-bind (u m)
	       args
	     (to (funcall fn (bigfloat:to ($bfloat u)) (bigfloat:to ($bfloat m)))))))))

;; Tell maxima what the derivatives are.
;;
;; Lawden says the derivative wrt to k but that's not what we want.
;;
;; Here's the derivation we used, based on how Lawden gets his results.
;;
;; Let
;;
;; diff(sn(u,m),m) = s
;; diff(cn(u,m),m) = p
;; diff(dn(u,m),m) = q
;;
;; From the derivatives of sn, cn, dn wrt to u, we have
;;
;; diff(sn(u,m),u) = cn(u)*dn(u)
;; diff(cn(u,m),u) = -cn(u)*dn(u)
;; diff(dn(u,m),u) = -m*sn(u)*cn(u)
;;

;; Differentiate these wrt to m:
;;
;; diff(s,u) = p*dn + cn*q
;; diff(p,u) = -p*dn - q*dn
;; diff(q,u) = -sn*cn - m*s*cn - m*sn*q
;;
;; Also recall that
;;
;; sn(u)^2 + cn(u)^2 = 1
;; dn(u)^2 + m*sn(u)^2 = 1
;;
;; Differentiate these wrt to m:
;;
;; sn*s + cn*p = 0
;; 2*dn*q + sn^2 + 2*m*sn*s = 0
;;
;; Thus,
;;
;; p = -s*sn/cn
;; q = -m*s*sn/dn - sn^2/dn/2
;;
;; So
;; diff(s,u) = -s*sn*dn/cn - m*s*sn*cn/dn - sn^2*cn/dn/2
;;
;; or
;;
;; diff(s,u) + s*(sn*dn/cn + m*sn*cn/dn) = -1/2*sn^2*cn/dn
;;
;; diff(s,u) + s*sn/cn/dn*(dn^2 + m*cn^2) = -1/2*sn^2*cn/dn
;;
;; Multiply through by the integrating factor 1/cn/dn:
;;
;; diff(s/cn/dn, u) = -1/2*sn^2/dn^2 = -1/2*sd^2.
;;
;; Integrate this to get
;;
;; s/cn/dn = C + -1/2*int sd^2
;;
;; It can be shown that C is zero.
;;
;; We know that (by differentiating this expression)
;;
;; int dn^2 = (1-m)*u+m*sn*cd + m*(1-m)*int sd^2
;;
;; or
;;
;; int sd^2 = 1/m/(1-m)*int dn^2 - u/m - sn*cd/(1-m)
;;
;; Thus, we get
;;
;; s/cn/dn = u/(2*m) + sn*cd/(2*(1-m)) - 1/2/m/(1-m)*int dn^2
;;
;; or
;;
;; s = 1/(2*m)*u*cn*dn + 1/(2*(1-m))*sn*cn^2 - 1/2/(m*(1-m))*cn*dn*E(u)
;;
;; where E(u) = int dn^2 = elliptic_e(am(u)) = elliptic_e(asin(sn(u)))
;;
;; This is our desired result:
;;
;; s = 1/(2*m)*cn*dn*[u - elliptic_e(asin(sn(u)),m)/(1-m)] + sn*cn^2/2/(1-m)
;;
;;
;; Since diff(cn(u,m),m) = p = -s*sn/cn, we have
;;
;; p = -1/(2*m)*sn*dn[u - elliptic_e(asin(sn(u)),m)/(1-m)] - sn^2*cn/2/(1-m)
;;
;; diff(dn(u,m),m) = q = -m*s*sn/dn - sn^2/dn/2
;;
;; q = -1/2*sn*cn*[u-elliptic_e(asin(sn),m)/(1-m)] - m*sn^2*cn^2/dn/2/(1-m)
;;
;;      - sn^2/dn/2
;;
;;   = -1/2*sn*cn*[u-elliptic_e(asin(sn),m)/(1-m)] + dn*sn^2/2/(m-1)
;;
(defgrad %jacobi_sn ($u $m)
  #$$jacobi_cn(u,m)*jacobi_dn(u,m)$
  #$$(jacobi_cn(u,m)*jacobi_dn(u,m)*(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
  /(2*m)
  +(jacobi_cn(u,m)^2*jacobi_sn(u,m))/(2*(1-m))$)

(defgrad %jacobi_cn ($u $m)
  #$$ -(jacobi_dn(u,m)*jacobi_sn(u,m))$
  #$$ -((jacobi_dn(u,m)*jacobi_sn(u,m)*(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
 /(2*m))
 -(jacobi_cn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m))$)

(defgrad %jacobi_dn ($u $m)
  #$$ -(m*jacobi_cn(u,m)*jacobi_sn(u,m))$
  #$$ -((jacobi_cn(u,m)*jacobi_sn(u,m)*(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
 /2)
 -(jacobi_dn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m))$)

;; The inverse elliptic functions.
;;
;; F(phi|m) = asn(sin(phi),m)
;; 
;; so asn(u,m) = F(asin(u)|m)
(defgrad %inverse_jacobi_sn ($x $m)
  #$$ 1/(sqrt(1-x^2)*sqrt(1-m*x^2))$
  #$$ ((elliptic_e(asin(x),m)-(1-m)*elliptic_f(asin(x),m))/m
 -(x*sqrt(1-x^2))/sqrt(1-m*x^2))
/(1-m)$)

;; Let u = inverse_jacobi_cn(x).  Then jacobi_cn(u) = x or
;; sqrt(1-jacobi_sn(u)^2) = x.  Or
;;
;; jacobi_sn(u) = sqrt(1-x^2)
;;
;; So u = inverse_jacobi_sn(sqrt(1-x^2),m) = inverse_jacob_cn(x,m)
;;
(defgrad %inverse_jacobi_cn ($x $m)
     ;; Whittaker and Watson, 22.121
     ;; inverse_jacobi_cn(u,m) = integrate(1/sqrt(1-t^2)/sqrt(1-m+m*t^2), t, u, 1)
     ;; -> -1/sqrt(1-x^2)/sqrt(1-m+m*x^2)
  #$$-(1/(sqrt(1-x^2)*sqrt(m*x^2-m+1)))$
  #$$((elliptic_e(asin(sqrt(1-x^2)),m)-(1-m)*elliptic_f(asin(sqrt(1-x^2)),m))/m
 -(sqrt(1-x^2)*abs(x))/sqrt(1-m*(1-x^2)))
 /(1-m)$)

;; Let u = inverse_jacobi_dn(x).  Then
;;
;; jacobi_dn(u) = x or
;;
;; x^2 = jacobi_dn(u)^2 = 1 - m*jacobi_sn(u)^2
;;
;; so jacobi_sn(u) = sqrt(1-x^2)/sqrt(m)
;;
;; or u = inverse_jacobi_sn(sqrt(1-x^2)/sqrt(m))
(defgrad %inverse_jacobi_dn ($x $m)
  ;; Whittaker and Watson, 22.121
  ;; inverse_jacobi_dn(u,m) = integrate(1/sqrt(1-t^2)/sqrt(t^2-(1-m)), t, u, 1)
  ;; -> -1/sqrt(1-x^2)/sqrt(x^2+m-1)
  #$$1/(sqrt(1-x^2)*sqrt(x^2+m-1))$
  #$$ ((elliptic_e(asin(sqrt(1-x^2)/sqrt(m)),m)
 -(1-m)*elliptic_f(asin(sqrt(1-x^2)/sqrt(m)),m))
 /m
 -(sqrt(1-(1-x^2)/m)*sqrt(1-x^2))/(sqrt(m)*abs(x)))
 /(1-m)
 -sqrt(1-x^2)/(2*m^(3/2)*sqrt(1-(1-x^2)/m)*abs(x)) $)

;; Possible forms of a complex number:
;;
;; 2.3
;; $%i
;; ((mplus simp) 2.3 ((mtimes simp) 2.3 $%i))
;; ((mplus simp) 2.3 $%i))
;; ((mtimes simp) 2.3 $%i)
;;


(defun kc-arg (exp m)
  ;; Replace elliptic_kc(m) in the expression with sym.  Check to see
  ;; if the resulting expression is linear in sym and the constant
  ;; term is zero.  If so, return the coefficient of sym, i.e, the
  ;; coefficient of elliptic_kc(m).
  (let* ((sym (gensym))
	 (arg (maxima-substitute sym `((%elliptic_kc) ,m) exp)))
    (if (and (not (equalp arg exp))
	     (linearp arg sym)
	     (zerop1 (coefficient arg sym 0)))
	(coefficient arg sym 1)
	nil)))

(defun kc-arg2 (exp m)
  ;; Replace elliptic_kc(m) in the expression with sym.  Check to see
  ;; if the resulting expression is linear in sym and the constant
  ;; term is zero.  If so, return the coefficient of sym, i.e, the
  ;; coefficient of elliptic_kc(m), and the constant term.  Otherwise,
  ;; return NIL.
  (let* ((sym (gensym))
	 (arg (maxima-substitute sym `((%elliptic_kc) ,m) exp)))
    (if (and (not (equalp arg exp))
	     (linearp arg sym))
	(list (coefficient arg sym 1)
	      (coefficient arg sym 0))
	nil)))

;; Tell maxima how to simplify the functions

(def-simplifier jacobi_sn (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
       (to (bigfloat::sn (bigfloat:to ($float u)) (bigfloat:to ($float m)))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (to (bigfloat::sn (bigfloat:to ($float u)) (bigfloat:to ($float m))))))
      ((bigfloat-numerical-eval-p u m)
       (to (bigfloat::sn (bigfloat:to ($bfloat u)) (bigfloat:to ($bfloat m)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (to (bigfloat::sn (bigfloat:to ($bfloat u)) (bigfloat:to ($bfloat m))))))
      ((zerop1 u)
       ;; A&S 16.5.1
       0)
      ((zerop1 m)
       ;; A&S 16.6.1
       (ftake '%sin u))
      ((onep1 m)
       ;; A&S 16.6.1
       (ftake '%tanh u))
      ((and $trigsign (mminusp* u))
       (neg (ftake* '%jacobi_sn (neg u) m)))
      ((and $triginverses
	    (listp u)
	    (member (caar u) '(%inverse_jacobi_sn
			       %inverse_jacobi_ns
			       %inverse_jacobi_cn
			       %inverse_jacobi_nc
			       %inverse_jacobi_dn
			       %inverse_jacobi_nd
			       %inverse_jacobi_sc
			       %inverse_jacobi_cs
			       %inverse_jacobi_sd
			       %inverse_jacobi_ds
			       %inverse_jacobi_cd
			       %inverse_jacobi_dc))
	    (alike1 (third u) m))
       (let ((inv-arg (second u)))
	 (ecase (caar u)
	   (%inverse_jacobi_sn
	    ;; jacobi_sn(inverse_jacobi_sn(u,m), m) = u
	    inv-arg)
	   (%inverse_jacobi_ns
	    ;; inverse_jacobi_ns(u,m) = inverse_jacobi_sn(1/u,m)
	    (div 1 inv-arg))
	   (%inverse_jacobi_cn
	    ;; sn(x)^2 + cn(x)^2 = 1 so sn(x) = sqrt(1-cn(x)^2)
	    (power (sub 1 (mul inv-arg inv-arg)) 1//2))
	   (%inverse_jacobi_nc
	    ;; inverse_jacobi_nc(u) = inverse_jacobi_cn(1/u)
	    (ftake '%jacobi_sn (ftake '%inverse_jacobi_cn (div 1 inv-arg) m)
		   m))
	   (%inverse_jacobi_dn
	    ;; dn(x)^2 + m*sn(x)^2 = 1 so
	    ;; sn(x) = 1/sqrt(m)*sqrt(1-dn(x)^2)
	    (mul (div 1 (power m 1//2))
		 (power (sub 1 (mul inv-arg inv-arg)) 1//2)))
	   (%inverse_jacobi_nd
	    ;; inverse_jacobi_nd(u) = inverse_jacobi_dn(1/u)
	    (ftake '%jacobi_sn (ftake '%inverse_jacobi_dn (div 1 inv-arg) m)
		   m))
	   (%inverse_jacobi_sc
	    ;; See below for inverse_jacobi_sc.
	    (div inv-arg (power (add 1 (mul inv-arg inv-arg)) 1//2)))
	   (%inverse_jacobi_cs
	    ;; inverse_jacobi_cs(u) = inverse_jacobi_sc(1/u)
	    (ftake '%jacobi_sn (ftake '%inverse_jacobi_sc (div 1 inv-arg) m)
		   m))
	   (%inverse_jacobi_sd
	    ;; See below for inverse_jacobi_sd
	    (div inv-arg (power (add 1 (mul m (mul inv-arg inv-arg))) 1//2)))
	   (%inverse_jacobi_ds
	    ;; inverse_jacobi_ds(u) = inverse_jacobi_sd(1/u)
	    (ftake '%jacobi_sn (ftake '%inverse_jacobi_sd (div 1 inv-arg) m)
		   m))
	   (%inverse_jacobi_cd
	    ;; See below
	    (div (power (sub 1 (mul inv-arg inv-arg)) 1//2)
		 (power (sub 1 (mul m (mul inv-arg inv-arg))) 1//2)))
	   (%inverse_jacobi_dc
	    (ftake '%jacobi_sn (ftake '%inverse_jacobi_cd (div 1 inv-arg) m) m)))))
      ;; A&S 16.20.1 (Jacobi's Imaginary transformation)
      ((and $%iargs (multiplep u '$%i))
       (mul '$%i
	    (ftake* '%jacobi_sc (coeff u '$%i 1) (add 1 (neg m)))))
      ((setq coef (kc-arg2 u m))
       ;; sn(m*K+u)
       ;;
       ;; A&S 16.8.1
       (destructuring-bind (lin const)
	   coef
	 (cond ((integerp lin)
		(ecase (mod lin 4)
		  (0
		   ;; sn(4*m*K + u) = sn(u), sn(0) = 0
		   (if (zerop1 const)
		       0
		       (ftake '%jacobi_sn const m)))
		  (1
		   ;; sn(4*m*K + K + u) = sn(K+u) = cd(u)
		   ;; sn(K) = 1
		   (if (zerop1 const)
		       1
		       (ftake '%jacobi_cd const m)))
		  (2
		   ;; sn(4*m*K+2*K + u) = sn(2*K+u) = -sn(u)
		   ;; sn(2*K) = 0
		   (if (zerop1 const)
		       0
		       (neg (ftake '%jacobi_sn const m))))
		  (3
		   ;; sn(4*m*K+3*K+u) = sn(2*K + K + u) = -sn(K+u) = -cd(u)
		   ;; sn(3*K) = -1
		   (if (zerop1 const)
		       -1
		       (neg (ftake '%jacobi_cd const m))))))
	       ((and (alike1 lin 1//2)
		     (zerop1 const))
		;; A&S 16.5.2
		;;
		;; sn(1/2*K) = 1/sqrt(1+sqrt(1-m))
		(div 1
		     (power (add 1 (power (sub 1 m) 1//2))
			    1//2)))
	       ((and (alike1 lin 3//2)
		     (zerop1 const))
		;; A&S 16.5.2
		;;
		;; sn(1/2*K + K) = cd(1/2*K,m)
		(ftake '%jacobi_cd (mul 1//2
				       (ftake '%elliptic_kc m))
		       m))
	       (t
		(give-up)))))
      (t
       ;; Nothing to do
       (give-up)))))

(def-simplifier jacobi_cn (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
       (to (bigfloat::cn (bigfloat:to ($float u)) (bigfloat:to ($float m)))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (to (bigfloat::cn (bigfloat:to ($float u)) (bigfloat:to ($float m))))))
      ((bigfloat-numerical-eval-p u m)
       (to (bigfloat::cn (bigfloat:to ($bfloat u)) (bigfloat:to ($bfloat m)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (to (bigfloat::cn (bigfloat:to ($bfloat u)) (bigfloat:to ($bfloat m))))))
      ((zerop1 u)
       ;; A&S 16.5.1
       1)
      ((zerop1 m)
       ;; A&S 16.6.2
       (ftake '%cos u))
      ((onep1 m)
       ;; A&S 16.6.2
       (ftake '%sech u))
      ((and $trigsign (mminusp* u))
       (ftake* '%jacobi_cn (neg u) m))
      ((and $triginverses
	    (listp u)
	    (member (caar u) '(%inverse_jacobi_sn
			       %inverse_jacobi_ns
			       %inverse_jacobi_cn
			       %inverse_jacobi_nc
			       %inverse_jacobi_dn
			       %inverse_jacobi_nd
			       %inverse_jacobi_sc
			       %inverse_jacobi_cs
			       %inverse_jacobi_sd
			       %inverse_jacobi_ds
			       %inverse_jacobi_cd
			       %inverse_jacobi_dc))
	    (alike1 (third u) m))
       (cond ((eq (caar u) '%inverse_jacobi_cn)
	      (second u))
	     (t
	      ;; I'm lazy.  Use cn(x) = sqrt(1-sn(x)^2).  Hope
	      ;; this is right.
	      (power (sub 1 (power (ftake '%jacobi_sn u (third u)) 2))
		     1//2))))
      ;; A&S 16.20.2 (Jacobi's Imaginary transformation)
      ((and $%iargs (multiplep u '$%i))
       (ftake* '%jacobi_nc (coeff u '$%i 1) (add 1 (neg m))))
      ((setq coef (kc-arg2 u m))
       ;; cn(m*K+u)
       ;;
       ;; A&S 16.8.2
       (destructuring-bind (lin const)
	   coef
	 (cond ((integerp lin)
		(ecase (mod lin 4)
		  (0
		   ;; cn(4*m*K + u) = cn(u),
		   ;; cn(0) = 1
		   (if (zerop1 const)
		       1
		       (ftake '%jacobi_cn const m)))
		  (1
		   ;; cn(4*m*K + K + u) = cn(K+u) = -sqrt(m1)*sd(u)
		   ;; cn(K) = 0
		   (if (zerop1 const)
		       0
		       (neg (mul (power (sub 1 m) 1//2)
				 (ftake '%jacobi_sd const m)))))
		  (2
		   ;; cn(4*m*K + 2*K + u) = cn(2*K+u) = -cn(u)
		   ;; cn(2*K) = -1
		   (if (zerop1 const)
		       -1
		       (neg (ftake '%jacobi_cn const m))))
		  (3
		   ;; cn(4*m*K + 3*K + u) = cn(2*K + K + u) =
		   ;; -cn(K+u) = sqrt(m1)*sd(u)
		   ;;
		   ;; cn(3*K) = 0
		   (if (zerop1 const)
		       0
		       (mul (power (sub 1 m) 1//2)
			    (ftake '%jacobi_sd const m))))))
	       ((and (alike1 lin 1//2)
		     (zerop1 const))
		;; A&S 16.5.2
		;; cn(1/2*K) = (1-m)^(1/4)/sqrt(1+sqrt(1-m))
		(mul (power (sub 1 m) (div 1 4))
		     (power (add 1
				 (power (sub 1 m)
					1//2))
			    1//2)))
	       (t
		(give-up)))))
      (t
       (give-up)))))

(def-simplifier jacobi_dn (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
       (to (bigfloat::dn (bigfloat:to ($float u)) (bigfloat:to ($float m)))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (to (bigfloat::dn (bigfloat:to ($float u)) (bigfloat:to ($float m))))))
      ((bigfloat-numerical-eval-p u m)
       (to (bigfloat::dn (bigfloat:to ($bfloat u)) (bigfloat:to ($bfloat m)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (to (bigfloat::dn (bigfloat:to ($bfloat u)) (bigfloat:to ($bfloat m))))))
      ((zerop1 u)
       ;; A&S 16.5.1
       1)
      ((zerop1 m)
       ;; A&S 16.6.3
       1)
      ((onep1 m)
       ;; A&S 16.6.3
       (ftake '%sech u))
      ((and $trigsign (mminusp* u))
       (ftake* '%jacobi_dn (neg u) m))
      ((and $triginverses
	    (listp u)
	    (member (caar u) '(%inverse_jacobi_sn
			       %inverse_jacobi_ns
			       %inverse_jacobi_cn
			       %inverse_jacobi_nc
			       %inverse_jacobi_dn
			       %inverse_jacobi_nd
			       %inverse_jacobi_sc
			       %inverse_jacobi_cs
			       %inverse_jacobi_sd
			       %inverse_jacobi_ds
			       %inverse_jacobi_cd
			       %inverse_jacobi_dc))
	    (alike1 (third u) m))
       (cond ((eq (caar u) '%inverse_jacobi_dn)
	      ;; jacobi_dn(inverse_jacobi_dn(u,m), m) = u
	      (second u))
	     (t
	      ;; Express in terms of sn:
	      ;; dn(x) = sqrt(1-m*sn(x)^2)
	      (power (sub 1 (mul m
				 (power (ftake '%jacobi_sn u m) 2)))
		     1//2))))
      ((zerop1 ($ratsimp (sub u (power (sub 1 m) 1//2))))
       ;; A&S 16.5.3
       ;; dn(sqrt(1-m),m) = K(m)
       (ftake '%elliptic_kc m))
      ;; A&S 16.20.2 (Jacobi's Imaginary transformation)
      ((and $%iargs (multiplep u '$%i))
       (ftake* '%jacobi_dc (coeff u '$%i 1)
		 (add 1 (neg m))))
      ((setq coef (kc-arg2 u m))
       ;; A&S 16.8.3
       ;;
       ;; dn(m*K+u) has period 2K
       ;;
       (destructuring-bind (lin const)
	   coef
	 (cond ((integerp lin)
		(ecase (mod lin 2)
		  (0
		   ;; dn(2*m*K + u) = dn(u)
		   ;; dn(0) = 1
		   (if (zerop1 const)
		       1
		       ;; dn(4*m*K+2*K + u) = dn(2*K+u) = dn(u)
		       (ftake '%jacobi_dn const m)))
		  (1
		   ;; dn(2*m*K + K + u) = dn(K + u) = sqrt(1-m)*nd(u)
		   ;; dn(K) = sqrt(1-m)
		   (if (zerop1 const)
		       (power (sub 1 m) 1//2)
		       (mul (power (sub 1 m) 1//2)
			    (ftake '%jacobi_nd const m))))))
	       ((and (alike1 lin 1//2)
		     (zerop1 const))
		;; A&S 16.5.2
		;; dn(1/2*K) = (1-m)^(1/4)
		(power (sub 1 m)
		       (div 1 4)))
	       (t
		(give-up)))))
      (t (give-up)))))

;; Should we simplify the inverse elliptic functions into the
;; appropriate incomplete elliptic integral?  I think we should leave
;; it, but perhaps allow some way to do that transformation if
;; desired.

(def-simplifier inverse_jacobi_sn (u m)
    ;; To numerically evaluate inverse_jacobi_sn (asn), use
    ;;
    ;; asn(x,m) = F(asin(x),m)
    ;;
    ;; But F(phi,m) = sin(phi)*rf(cos(phi)^2, 1-m*sin(phi)^2,1).  Thus
    ;;
    ;; asn(x,m) = F(asin(x),m)
    ;;          = x*rf(1-x^2,1-m*x^2,1)
    ;;
    ;; I (rtoy) am not 100% about the first identity above for all
    ;; complex values of x and m, but tests seem to indicate that it
    ;; produces the correct value as verified by verifying
    ;; jacobi_sn(inverse_jacobi_sn(x,m),m) = x.
    (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-sn u m))
	  ((zerop1 u)
	   ;; asn(0,m) = 0
	   0)
	  ((onep1 u)
	   ;; asn(1,m) = elliptic_kc(m)
	   (ftake '%elliptic_kc m))
	  ((and (numberp u) (onep1 (- u)))
	   ;; asn(-1,m) = -elliptic_kc(m)
	   (mul -1 (ftake '%elliptic_kc m)))
	  ((zerop1 m)
	   ;; asn(x,0) = F(asin(x),0) = asin(x)
	   (ftake '%asin u))
	  ((onep1 m)
	   ;; asn(x,1) = F(asin(x),1) = log(tan(pi/4+asin(x)/2))
	   (ftake '%elliptic_f (ftake '%asin u) 1))
	  ((and (eq $triginverses '$all)
		(listp u)
		(eq (caar u) '%jacobi_sn)
		(alike1 (third u) m))
	   ;; inverse_jacobi_sn(sn(u)) = u
	   (second u))
	  (t
	   ;; Nothing to do
	   (give-up))))

(def-simplifier inverse_jacobi_cn (u m)
    (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-cn u m))
	  ((zerop1 m)
	   ;; asn(x,0) = F(acos(x),0) = acos(x)
	   (ftake '%elliptic_f (ftake '%acos u) 0))
	  ((onep1 m)
	   ;; asn(x,1) = F(asin(x),1) = log(tan(pi/2+asin(x)/2))
	   (ftake '%elliptic_f (ftake '%acos u) 1))
	  ((zerop1 u)
	   (ftake '%elliptic_kc m))
	  ((onep1 u)
	   0)
	  ((and (eq $triginverses '$all)
		(listp u)
		(eq (caar u) '%jacobi_cn)
		(alike1 (third u) m))
	   ;; inverse_jacobi_cn(cn(u)) = u
	   (second u))
	  (t
	   ;; Nothing to do
	   (give-up))))

(def-simplifier inverse_jacobi_dn (u m)
    (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-dn u m))
	  ((onep1 m)
	   ;; x = dn(u,1) = sech(u).  so u = asech(x)
	   (ftake '%asech u))
	  ((onep1 u)
	   ;; jacobi_dn(0,m) = 1
	   0)
	  ((zerop1 ($ratsimp (sub u (power (sub 1 m) 1//2))))
	   ;; jacobi_dn(K(m),m) = sqrt(1-m) so
	   ;; inverse_jacobi_dn(sqrt(1-m),m) = K(m)
	   (ftake '%elliptic_kc m))
	  ((and (eq $triginverses '$all)
		(listp u)
		(eq (caar u) '%jacobi_dn)
		(alike1 (third u) m))
	   ;; inverse_jacobi_dn(dn(u)) = u
	   (second u))
	  (t
	   ;; Nothing to do
	   (give-up))))

;;;; Elliptic integrals

(let ((errtol (expt (* 4 +flonum-epsilon+) 1/6))
      (c1 (float 1/24))
      (c2 (float 3/44))
      (c3 (float 1/14)))
  (declare (type flonum errtol c1 c2 c3))
  (defun crf (x y z)
    "Compute Carlson's incomplete or complete elliptic integral of the
first kind:

                   INF
                  /
                  [                     1
  RF(x, y, z) =   I    ----------------------------------- dt
                  ]    SQRT(x + t) SQRT(y + t) SQRT(z + t)
                  /
                   0

  x, y, and z may be complex.
"
    (declare (number x y z))
    (let ((x (coerce x '(complex flonum)))
	  (y (coerce y '(complex flonum)))
	  (z (coerce z '(complex flonum))))
      (declare (type (complex flonum) x y z))
      (loop
	 (let* ((mu (/ (+ x y z) 3))
		(x-dev (- 2 (/ (+ mu x) mu)))
		(y-dev (- 2 (/ (+ mu y) mu)))
		(z-dev (- 2 (/ (+ mu z) mu))))
	   (when (< (max (abs x-dev) (abs y-dev) (abs z-dev)) errtol)
	     (let ((e2 (- (* x-dev y-dev) (* z-dev z-dev)))
		   (e3 (* x-dev y-dev z-dev)))
	       (return (/ (+ 1
			     (* e2 (- (* c1 e2)
				      1/10
				      (* c2 e3)))
			     (* c3 e3))
			  (sqrt mu)))))
	   (let* ((x-root (sqrt x))
		  (y-root (sqrt y))
		  (z-root (sqrt z))
		  (lam (+ (* x-root (+ y-root z-root)) (* y-root z-root))))
	     (setf x (* (+ x lam) 1/4))
	     (setf y (* (+ y lam) 1/4))
	     (setf z (* (+ z lam) 1/4))))))))

;; Define the elliptic integrals for maxima
;;
;; We use the definitions given in A&S 17.2.6 and 17.2.8.  In particular:
;;
;;                 phi
;;                /
;;                [             1
;; F(phi|m)  =    I    ------------------- ds
;;                ]                  2
;;                /    SQRT(1 - m SIN (s))
;;                 0
;;
;; and
;;
;;              phi
;;             /
;;             [                  2
;; E(phi|m) =  I    SQRT(1 - m SIN (s)) ds
;;             ]
;;             /
;;              0
;;
;; That is, we do not use the modular angle, alpha, as the second arg;
;; the parameter m = sin(alpha)^2 is used.
;;


;; The derivative of F(phi|m) wrt to phi is easy.  The derivative wrt
;; to m is harder.  Here is a derivation.  Hope I got it right.
;;
;; diff(integrate(1/sqrt(1-m*sin(x)^2),x,0,phi), m);
;;
;; 			   PHI
;; 			  /	       2
;; 			  [	    SIN (x)
;; 			  I    ------------------ dx
;; 			  ]		 2    3/2
;; 			  /    (1 - m SIN (x))
;; 			   0
;;  			  --------------------------
;; 				      2
;;
;; 
;; Now use the following relationship that is easily verified:
;;
;;               2                 2
;;    (1 - m) SIN (x)           COS (x)                 COS(x) SIN(x)
;;  ------------------- = ------------------- - DIFF(-------------------, x)
;;                 2                     2                          2
;;  SQRT(1 - m SIN (x))   SQRT(1 - m SIN (x))         SQRT(1 - m SIN (x))
;;
;;
;; Now integrate this to get:
;;
;; 
;; 	       PHI
;; 	      /		    2
;; 	      [		 SIN (x)
;;    (1 - m) I	   ------------------- dx =
;; 	      ]			 2
;; 	      /	   SQRT(1 - m SIN (x))
;; 	       0

;;
;; 			   PHI
;; 			  /	        2
;; 			  [	     COS (x)
;;  			+ I    ------------------- dx
;; 			  ]		     2
;; 			  /    SQRT(1 - m SIN (x))
;; 			   0
;; 			       COS(PHI) SIN(PHI)
;;  			  -  ---------------------
;; 					   2
;; 			     SQRT(1 - m SIN (PHI))
;;
;; Use the fact that cos(x)^2 = 1 - sin(x)^2 to show that this
;; integral on the RHS is:
;;
;;
;;		  (1 - m) elliptic_F(PHI, m) + elliptic_E(PHI, m)
;; 		  -------------------------------------------
;;				       m
;; So, finally, we have
;;
;;
;; 
;;   d			    
;; 2 -- (elliptic_F(PHI, m)) = 
;;   dm				
;;
;;  elliptic_E(PHI, m) - (1 - m) elliptic_F(PHI, m)     COS(PHI) SIN(PHI)
;;  ---------------------------------------------- - ---------------------
;; 			   m					  2
;; 						     SQRT(1 - m SIN (PHI))
;;   ----------------------------------------------------------------------
;; 				     1 - m
(defgrad %elliptic_f ($phi $m)
  ;; diff wrt phi
  ;; 1/sqrt(1-m*sin(phi)^2)
  #$$1/sqrt(1-m*sin(phi)^2)$
  ;; diff wrt m
  #$$((elliptic_e(phi,m)-(1-m)*elliptic_f(phi,m))/m
 -(cos(phi)*sin(phi))/sqrt(1-m*sin(phi)^2))
 /(2*(1-m))$)

;;
;; The derivative of E(phi|m) wrt to m is much simpler to derive than F(phi|m).
;;
;; Take the derivative of the definition to get
;;
;; 	    PHI
;; 	   /		 2
;; 	   [	      SIN (x)
;; 	   I    ------------------- dx
;; 	   ]		      2
;; 	   /    SQRT(1 - m SIN (x))
;; 	    0
;; 	 - ---------------------------
;; 			2
;;
;; It is easy to see that
;;
;; 			    PHI
;; 			   /		 2
;; 			   [	      SIN (x)
;;  elliptic_F(PHI, m) - m I    ------------------- dx = elliptic_E(PHI, m)
;; 			   ]		      2
;; 			   /    SQRT(1 - m SIN (x))
;; 			    0
;;
;; So we finally have
;;
;;   d			       elliptic_E(PHI, m) - elliptic_F(PHI, m)
;;   -- (elliptic_E(PHI, m)) = ---------------------------------------
;;   dm					        2 m
(defgrad %elliptic_e ($phi $m)
  ;; sqrt(1-m*sin(phi)^2)
  #$$sqrt(1-m*sin(phi)^2)$   
  ;; diff wrt m
  #$$(elliptic_e(phi,m)-elliptic_f(phi,m))/(2*m)$)
		    
;; elliptic_f and elliptic_e are quasi-periodic in phi:
;;
;;   elliptic_f(phi, m) = elliptic_f(phi-k*%pi, m) + 2*k*elliptic_kc(m)
;;   elliptic_e(phi, m) = elliptic_e(phi-k*%pi, m) + 2*k*elliptic_ec(m)
;;
;; for any integer k. Return k = round(PHI/%pi) if it is not 0 and PHI is
;; a number or a rational multiple of %pi, where these identities keep the
;; expression small, else NIL.
;;
(defun elliptic-period-count (phi)
  (let ((r (div phi '$%pi)))
    (when (or ($numberp phi) (integerp r) (ratnump r))
      (let ((k ($round r)))
        (and (integerp k) (not (zerop k)) k)))))

(def-simplifier elliptic_f (phi m)
  (let (args periods)
    (cond ((float-numerical-eval-p phi m)
	   ;; Numerically evaluate it
	   (to (bigfloat::bf-elliptic-f ($float phi) ($float m))))
	  ((setf args (complex-float-numerical-eval-p phi m))
	   (destructuring-bind (phi m)
	       args
	     (to (bigfloat::bf-elliptic-f (bigfloat:to ($float phi))
					  (bigfloat:to ($float m))))))
	  ((bigfloat-numerical-eval-p phi m)
	   (to (bigfloat::bf-elliptic-f (bigfloat:to ($bfloat phi))
					(bigfloat:to ($bfloat m)))))
	  ((setf args (complex-bigfloat-numerical-eval-p phi m))
	   (destructuring-bind (phi m)
	       args
	     (to (bigfloat::bf-elliptic-f (bigfloat:to ($bfloat phi))
					  (bigfloat:to ($bfloat m))))))
	  ((zerop1 phi)
	   0)
	  ((zerop1 m)
	   ;; A&S 17.4.19
	   phi)
	  ((onep1 m)
	   ;; A&S 17.4.21.  Let's pick the log tan form.  But this
	   ;; isn't right if we know that abs(phi) > %pi/2, where
	   ;; elliptic_f is undefined (or infinity).
	   (cond ((not (eq '$pos (csign (sub ($abs phi) (div '$%pi 2)))))
		  (ftake '%log
			 (ftake '%tan
				(add (mul '$%pi (div 1 4))
				     (mul 1//2 phi)))))
		 (t
		  (merror (intl:gettext "elliptic_f: elliptic_f(~:M, ~:M) is undefined.")
					phi m))))
	  ((alike1 phi (div '$%pi 2))
	   ;; Complete elliptic integral
	   (ftake '%elliptic_kc m))
	  ((alike1 phi (div '$%pi -2))
	   (neg (ftake '%elliptic_kc m)))
	  ((setf periods (elliptic-period-count phi))
	   ;; Quasi-periodicity, see ELLIPTIC-PERIOD-COUNT
	   (add (ftake '%elliptic_f (sub phi (mul periods '$%pi)) m)
		(mul 2 periods (ftake '%elliptic_kc m))))
	  (t
	   ;; Nothing to do
	   (give-up)))))

(def-simplifier elliptic_e (phi m)
  (let (args periods)
    (cond ((float-numerical-eval-p phi m)
	   ;; Numerically evaluate it
	   (complexify (bigfloat::bf-elliptic-e ($float phi) ($float m))))
	  ((complex-float-numerical-eval-p phi m)
	   (complexify (bigfloat::bf-elliptic-e (complex ($float ($realpart phi)) ($float ($imagpart phi)))
						(complex ($float ($realpart m)) ($float ($imagpart m))))))
	  ((bigfloat-numerical-eval-p phi m)
	   (to (bigfloat::bf-elliptic-e (bigfloat:to ($bfloat phi))
					(bigfloat:to ($bfloat m)))))
	  ((setf args (complex-bigfloat-numerical-eval-p phi m))
	   (destructuring-bind (phi m)
	       args
	     (to (bigfloat::bf-elliptic-e (bigfloat:to ($bfloat phi))
					  (bigfloat:to ($bfloat m))))))
	  ((zerop1 phi)
	   0)
	  ((zerop1 m)
	   ;; A&S 17.4.23
	   phi)
	  ((onep1 m)
	   ;; A&S 17.4.25, but handle periodicity:
	   ;; elliptic_e(x,m) = elliptic_e(x-%pi*round(x/%pi), m)
	   ;;                    + 2*round(x/%pi)*elliptic_ec(m)
	   ;;
	   ;; Or
	   ;;
	   ;; elliptic_e(x,1) = sin(x-%pi*round(x/%pi)) + 2*round(x/%pi)*elliptic_ec(m)
	   ;;
	   (let ((mult-pi (ftake '%round (div phi '$%pi))))
	     (add (ftake '%sin (sub phi
				    (mul '$%pi
					 mult-pi)))
		  (mul 2
		       (mul mult-pi
			    (ftake '%elliptic_ec m))))))
	  ((alike1 phi (div '$%pi 2))
	   ;; Complete elliptic integral
	   (ftake '%elliptic_ec m))
	  ((alike1 phi (div '$%pi -2))
	   (neg (ftake '%elliptic_ec m)))
	  ((setf periods (elliptic-period-count phi))
	   ;; Quasi-periodicity, see ELLIPTIC-PERIOD-COUNT
	   (add (ftake '%elliptic_e (sub phi (mul periods '$%pi)) m)
		(mul 2 periods (ftake '%elliptic_ec m))))
	  (t
	   ;; Nothing to do
	   (give-up)))))

;; Complete elliptic integrals
;;
;; elliptic_kc(m) = elliptic_f(%pi/2, m)
;;
;; elliptic_ec(m) = elliptic_e(%pi/2, m)
;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; We support a simplim%function. The function is looked up in simplimit and 
;;; handles specific values of the function.

(defprop %elliptic_kc simplim%elliptic_kc simplim%function)

(defun simplim%elliptic_kc (expr var val)
  ;; Look for the limit of the argument
  (let ((m (limit (cadr expr) var val 'think)))
    (cond ((onep1 m)
           ;; For an argument 1 return $infinity.
           '$infinity)
          (t 
            ;; All other cases are handled by the simplifier of the function.
            (simplify (list '(%elliptic_kc) m))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-simplifier elliptic_kc (m)
  (let (args)
    (cond ((onep1 m)
           ;; elliptic_kc(1) is complex infinity. Maxima can not handle
           ;; infinities correctly, throw a Maxima error.
           (merror
             (intl:gettext "elliptic_kc: elliptic_kc(~:M) is undefined.")
             m))
          ((float-numerical-eval-p m)
	   ;; Numerically evaluate it
	   (to (bigfloat::bf-elliptic-k ($float m))))
	  ((complex-float-numerical-eval-p m)
	   (complexify (bigfloat::bf-elliptic-k (complex ($float ($realpart m)) ($float ($imagpart m))))))
	  ((setf args (complex-bigfloat-numerical-eval-p m))
	   (destructuring-bind (m)
	       args
	     (to (bigfloat::bf-elliptic-k (bigfloat:to ($bfloat m))))))
	  ((zerop1 m)
	   (mul 1//2 '$%pi))
	  ((alike1 m 1//2)
	   ;; http://functions.wolfram.com/EllipticIntegrals/EllipticK/03/01/
	   ;;
	   ;; elliptic_kc(1/2) = 8*%pi^(3/2)/gamma(-1/4)^2
	   (div (mul 8 (power '$%pi (div 3 2)))
		(power (gm (div -1 4)) 2)))
	  ((eql -1 m)
	   ;; elliptic_kc(-1) = gamma(1/4)^2/(4*sqrt(2*%pi))
	   (div (power (gm (div 1 4)) 2)
		(mul 4 (power (mul 2 '$%pi) 1//2))))
	  ((alike1 m (add 17 (mul -12 (power 2 1//2))))
	   ;; elliptic_kc(17-12*sqrt(2)) = 2*(2+sqrt(2))*%pi^(3/2)/gamma(-1/4)^2
	   (div (mul 2 (mul (add 2 (power 2 1//2))
			    (power '$%pi (div 3 2))))
		(power (gm (div -1 4)) 2)))
	  ((or (alike1 m (div (add 2 (power 3 1//2))
			      4))
	       (alike1 m (add (div (power 3 1//2)
				   4)
			      1//2)))
	   ;; elliptic_kc((sqrt(3)+2)/4) = sqrt(%pi)*gamma(1/3)/gamma(5/6).
	   ;;
	   ;; First evaluate this integral, where y = sqrt(1+t^3).
	   ;;
	   ;;   integrate(1/y,t,-1,inf) = integrate(1/y,t,-1,0) + integrate(1/y,t,0,inf).
	   ;;
	   ;; The second integral, maxima gives beta(1/6,1/3)/3.
	   ;;
	   ;; For the first, we can use the change of variable x=-u^(1/3) to get
	   ;;
	   ;;   integrate(1/sqrt(1-u)/u^(2/3),u,0,1)
	   ;;
	   ;; which is a beta integral that maxima can evaluate to
	   ;; beta(1/3,1/2)/3.  Then we see the value of the initial
	   ;; integral is
	   ;;
	   ;;    beta(1/6,1/3)/3 + beta(1/3,1/2)/3
	   ;;
	   ;; (Thanks to Guilherme Namen for this derivation on the mailing list, 2023-03-09.)
	   ;;
	   ;; We can simplify this expression by converting to gamma functions:
	   ;;
	   ;;   beta(1/6,1/3)/3 + beta(1/3,1/2)/3 = 
	   ;;     (gamma(1/3)*(gamma(1/6)*gamma(5/6)+%pi))/(3*sqrt(%pi)*gamma(5/6));
	   ;;
	   ;; Using the reflection formula gamma(1-z)*gamma(z) =
	   ;; %pi/sin(%pi*z), we can write gamma(1/6)*gamma(5/6) =
	   ;; %pi/sin(%pi*1/6) = 2*%pi.  Finally, we have
	   ;;
	   ;;   sqrt(%pi)*gamma(1/3)/gamma(5/6);
	   ;;
	   ;; All that remains is to show that integrate(1/y,t) can be
	   ;; written as an inverse_jacobi_cn function with modulus
	   ;; (sqrt(3)+2)/4.
	   ;;
	   ;; First apply the substitution
	   ;;
	   ;;    s = (t+sqrt(3)+1)/(t-sqrt(3)+1).  We then have the integral
	   ;;
	   ;;   C*integrate(1/sqrt(s^2-1)/sqrt(s^2+4*sqrt(3)+7),s)
	   ;;
	   ;; where C is some constant.  From A&S 14.4.49, we can see
	   ;; this integral is the inverse_jacobi_nc function with
	   ;; modulus of (4*sqrt(3)+7)/(4*sqrt(3)+7+1) =
	   ;; (sqrt(3)+2)/4.
	   (div (mul (power '$%pi 1//2)
		     (ftake '%gamma (div 1 3)))
		(ftake '%gamma (div 5 6))))
	  ($hypergeometric_representation
	   ;; See http://functions.wolfram.com/08.02.26.0001.01
	   ;;
	   ;;   elliptic_kc(z) = %pi/2*%f[2,1]([1/2,1/2],[1], z)
	   ;;
	   (mul (div '$%pi 2)
		(ftake '%hypergeometric
		       (make-mlist 1//2 1//2)
		       (make-mlist 1)
		       m)))
	  (t
	   ;; Nothing to do
	   (give-up)))))

(defgrad %elliptic_kc ($m)
  ;; diff wrt m
  #$$(elliptic_ec(m)-(1-m)*elliptic_kc(m))/(2*(1-m)*m)$)

(def-simplifier elliptic_ec (m)
  (let (args)
    (cond ((float-numerical-eval-p m)
	   ;; Numerically evaluate it
	   (complexify (bigfloat::bf-elliptic-ec ($float m))))
	  ((setf args (complex-float-numerical-eval-p m))
	   (destructuring-bind (m)
	       args
	     (complexify (bigfloat::bf-elliptic-ec (bigfloat:to ($float m))))))
	  ((setf args (complex-bigfloat-numerical-eval-p m))
	   (destructuring-bind (m)
	       args
	     (to (bigfloat::bf-elliptic-ec (bigfloat:to ($bfloat m))))))
	  ;; Some special cases we know about.
	  ((zerop1 m)
	   (div '$%pi 2))
	  ((onep1 m)
	   1)
	  ((alike1 m 1//2)
	   ;; elliptic_ec(1/2). Use the identity
	   ;;
	   ;;   elliptic_ec(z)*elliptic_kc(1-z) - elliptic_kc(z)*elliptic_kc(1-z)
	   ;;     + elliptic_ec(1-z)*elliptic_kc(z) = %pi/2;
	   ;;
	   ;; Let z = 1/2 to get
	   ;;
	   ;;   %pi^(3/2)*'elliptic_ec(1/2)/gamma(3/4)^2-%pi^3/(4*gamma(3/4)^4) = %pi/2
	   ;;
	   ;; since we know that elliptic_kc(1/2) = %pi^(3/2)/(2*gamma(3/4)^2).  Hence
	   ;;
	   ;;   elliptic_ec(1/2)
	   ;;      = (2*%pi*gamma(3/4)^4+%pi^3)/(4*%pi^(3/2)*gamma(3/4)^2)
	   ;;      = gamma(3/4)^2/(2*sqrt(%pi))+%pi^(3/2)/(4*gamma(3/4)^2)
	   ;;
	   (add (div (power (ftake '%gamma (div 3 4)) 2)
		     (mul 2 (power '$%pi 1//2)))
		(div (power '$%pi (div 3 2))
		     (mul 4 (power (ftake '%gamma (div 3 4)) 2)))))
	  ((zerop1 (add 1 m))
	   ;; elliptic_ec(-1). Use the identity
	   ;; http://functions.wolfram.com/08.01.17.0002.01
	   ;;
	   ;;
	   ;;   elliptic_ec(z) = sqrt(1 - z)*elliptic_ec(z/(z-1))
	   ;;
	   ;; Let z = -1 to get
	   ;;
	   ;;   elliptic_ec(-1) = sqrt(2)*elliptic_ec(1/2)
	   ;;
	   ;; Should we expand out elliptic_ec(1/2) using the above result?
	   (mul (power 2 1//2)
		(ftake '%elliptic_ec 1//2)))
	  ($hypergeometric_representation
	   ;; See http://functions.wolfram.com/08.01.26.0001.01
	   ;;
	   ;;   elliptic_ec(z) = %pi/2*%f[2,1]([-1/2,1/2],[1], z)
	   ;;
	   (mul (div '$%pi 2)
		(ftake '%hypergeometric
		       (make-mlist -1//2 1//2)
		       (make-mlist 1)
		       m)))
	  (t
	   ;; Nothing to do
	   (give-up)))))

(defgrad %elliptic_ec ($m)
  #$$(elliptic_ec(m)-elliptic_kc(m))/(2*m)$)

;;
;; Elliptic integral of the third kind:
;;
;; (A&S 17.2.14)
;;
;;                 phi
;;                /
;;                [                     1
;; PI(n;phi|m) =  I    ----------------------------------- ds
;;                ]                  2               2
;;                /    SQRT(1 - m SIN (s)) (1 - n SIN (s))
;;                 0
;;
;; As with E and F, we do not use the modular angle alpha but the
;; parameter m = sin(alpha)^2.
;;
;; Signal the error for elliptic_pi when m = 1 or n = 1 and the
;; complete integral, which is infinite, is needed.
(defun elliptic-pi-undefined (n phi m)
  (merror (intl:gettext "elliptic_pi: elliptic_pi(~:M, ~:M, ~:M) is undefined: ~%  ~ 
  the integral diverges for abs(phi) >= %pi/2 when ~A = 1.")
	  n phi m
	  (if (onep1 m) "m" "n")))

(def-simplifier elliptic_pi (n phi m)
  (let (args)
    (cond
      ((float-numerical-eval-p n phi m)
       ;; Numerically evaluate it
       (let ((n ($float n))
	     (phi ($float phi))
	     (m ($float m)))
	 (to (bigfloat:+ (bigfloat::bf-elliptic-pi n phi m)
			 (bigfloat::bf-elliptic-pi-residue n phi m)))))
      ((setf args (complex-float-numerical-eval-p n phi m))
       (destructuring-bind (n phi m)
	   args
	 (to (bigfloat::bf-elliptic-pi (bigfloat:to ($float n))
				       (bigfloat:to ($float phi))
				       (bigfloat:to ($float m))))))
      ((bigfloat-numerical-eval-p n phi m)
       (to (bigfloat:+ (bigfloat::bf-elliptic-pi (bigfloat:to n)
						 (bigfloat:to phi)
						 (bigfloat:to m))
		       (bigfloat::bf-elliptic-pi-residue (bigfloat:to n)
							 (bigfloat:to phi)
							 (bigfloat:to m)))))
      ((setq args (complex-bigfloat-numerical-eval-p n phi m))
       (destructuring-bind (n phi m)
	   args
	 (to (bigfloat::bf-elliptic-pi (bigfloat:to n)
				       (bigfloat:to phi)
				       (bigfloat:to m)))))
      ((and (or (onep1 m)
                (onep1 n))
	    (or (alike1 (ftake 'mabs phi)
                        (div '$%pi 2))
		(elliptic-period-count phi)))
       ;; The complete integral is infinite for m = 1 or n = 1.
       (elliptic-pi-undefined n phi m))
      ((zerop1 n)
       (ftake '%elliptic_f phi m))
      ((zerop1 m)
       ;; 3 cases depending on n < 1, n > 1, or n = 1.
       (let ((s (asksign (add -1 n))))
	 (case s
	   ($positive
	    (div (ftake '%atanh (mul (power (add n -1) 1//2)
				    (ftake '%tan phi)))
		 (power (add n -1) 1//2)))
	   ($negative
	    (div (ftake '%atan (mul (power (sub 1 n) 1//2)
				   (ftake '%tan phi)))
		 (power (sub 1 n) 1//2)))
	   ($zero
	    (ftake '%tan phi)))))
	  (t
	   ;; Nothing to do
	   (give-up)))))

;;; Deriviatives from functions.wolfram.com
;;; http://functions.wolfram.com/EllipticIntegrals/EllipticPi3/20/
(defgrad %elliptic_pi ($n $z $m)
  ;; Derivative wrt first argument
  #$$(-((n*sqrt(1-m*sin(z)^2)*sin(2*z))/(2*(1-n*sin(z)^2)))
 +((m-n)*elliptic_f(z,m))/n+elliptic_e(z,m)+((n^2-m)*elliptic_pi(n,z,m))/n)
 /(2*(m-n)*(n-1))$
  ;; Derivative wrt second argument
  #$$1/(sqrt(1-m*sin(z)^2)*(1-n*sin(z)^2))$
  ;; Derivative wrt third argument
  #$$(-((m*sin(2*z))/(2*(m-1)*sqrt(1-m*sin(z)^2)))
 +elliptic_e(z,m)/(m-1)+elliptic_pi(n,z,m))
 /(2*(n-m))$)

;; Define Carlson's elliptic integrals.

(def-simplifier carlson_rc (x y)
  (let (args)
    (flet ((calc (x y)
	     ;; At a pole the numerical algorithm fails or does not stop.
	     (when (zerop1 y)
	       (merror
		(intl:gettext "carlson_rc: carlson_rc(~:M, ~:M) is undefined.")
		x y))
	     (flet ((floatify (z)
		      ;; If z is a complex rational, convert to a
		      ;; complex double-float.  Otherwise, leave it as
		      ;; is.  If we don't do this, %i is handled as
		      ;; #c(0 1), which makes bf-rc use single-float
		      ;; arithmetic instead of the desired
		      ;; double-float.
		      (if (and (complexp z) (rationalp (realpart z)))
			  (complex (float (realpart z))
				   (float (imagpart z)))
			  z)))
	       (to (bigfloat::bf-rc (floatify (bigfloat:to x))
				    (floatify (bigfloat:to y)))))))
      ;; See comments from bf-rc
      (cond ((float-numerical-eval-p x y)
	     (calc ($float x) ($float y)))
	    ((bigfloat-numerical-eval-p x y)
	     (calc ($bfloat x) ($bfloat y)))
	    ((setf args (complex-float-numerical-eval-p x y))
	     (destructuring-bind (x y)
		 args
	       (calc ($float x) ($float y))))
	    ((setf args (complex-bigfloat-numerical-eval-p x y))
	     (destructuring-bind (x y)
		 args
	       (calc ($bfloat x) ($bfloat y))))
	    ((and (zerop1 x)
		  (onep1 y))
	     ;; rc(0, 1) = %pi/2
	     (div '$%pi 2))
	    ((and (zerop1 x)
		  (alike1 y (div 1 4)))
	     ;; rc(0,1/4) = %pi
	     '$%pi)
	    ((and (eql x 2)
		  (onep1 y))
	     ;; rc(2,1) = 1/2*integrate(1/sqrt(t+2)/(t+1), t, 0, inf)
	     ;;   = (log(sqrt(2)+1)-log(sqrt(2)-1))/2
	     ;; ratsimp(logcontract(%)),algebraic:
	     ;;   = -log(3-2^(3/2))/2
	     ;;   = -log(sqrt(3-2^(3/2)))
	     ;;   = -log(sqrt(2)-1)
	     ;;   = log(1/(sqrt(2)-1))
	     ;; ratsimp(%),algebraic;
	     ;;   = log(sqrt(2)+1)
	     (ftake '%log (add 1 (power 2 1//2))))
	    ((and (eq x '$%i)
		  (alike1 y (add 1 '$%i)))
	     ;; rc(%i, %i+1) = 1/2*integrate(1/sqrt(t+%i)/(t+%i+1), t, 0, inf)
	     ;;   = %pi/2-atan((-1)^(1/4))
	     ;; ratsimp(logcontract(ratsimp(rectform(%o42)))),algebraic;
	     ;;   = (%i*log(3-2^(3/2))+%pi)/4
	     ;;   = (%i*log(3-2^(3/2)))/4+%pi/4
	     ;;   = %i*log(sqrt(3-2^(3/2)))/2+%pi/4
	     ;; sqrtdenest(%);
	     ;;   = %pi/4 + %i*log(sqrt(2)-1)/2
	     (add (div '$%pi 4)
		  (mul '$%i
		       1//2
		       (ftake '%log (sub (power 2 1//2) 1)))))
	    ((and (zerop1 x)
		  (eq y '$%i))
	     ;; rc(0,%i) = 1/2*integrate(1/(sqrt(t)*(t+%i)), t, 0, inf)
	     ;;   = -((sqrt(2)*%i-sqrt(2))*%pi)/4
	     ;;   = ((1-%i)*%pi)/2^(3/2)
	     (div (mul (sub 1 '$%i)
		       '$%pi)
		  (power 2 3//2)))
	    ((and (alike1 x y)
		  (eq ($sign ($realpart x)) '$pos))
	     ;; carlson_rc(x,x) = 1/2*integrate(1/sqrt(t+x)/(t+x), t, 0, inf)
	     ;;    = 1/sqrt(x)
	     (power x -1//2))
	    ((and (alike1 x (power (div (add 1 y) 2) 2))
		  (eq ($sign ($realpart y)) '$pos))
	     ;; Rc(((1+x)/2)^2,x) = log(x)/(x-1) for x > 0.
	     ;;
	     ;; This is done by looking at Rc(x,y) and seeing if
	     ;; ((1+y)/2)^2 is the same as x.
	     (div (ftake '%log y)
		  (sub y 1)))
	    (t
	     (give-up))))))
  
(def-simplifier carlson_rd (x y z)
  (let (args)
    (flet ((calc (x y z)
	     ;; At a pole the numerical algorithm fails or does not stop.
	     (when (or (zerop1 z) (and (zerop1 x) (zerop1 y)))
	       (merror
		(intl:gettext "carlson_rd: carlson_rd(~:M, ~:M, ~:M) is undefined.")
		x y z))
	     (to (bigfloat::bf-rd (bigfloat:to x)
				  (bigfloat:to y)
				  (bigfloat:to z)))))
      ;; See https://dlmf.nist.gov/19.20.E18
      (cond ((and (eql x 1)
		  (eql x y)
		  (eql y z))
	     ;; Rd(1,1,1) = 1
	     1)
	    ((and (alike1 x y)
		  (alike1 y z))
	     ;; Rd(x,x,x) = x^(-3/2)
	     (power x (div -3 2)))
	    ((and (zerop1 x)
		  (alike1 y z))
	     ;; Rd(0,y,y) = 3/4*%pi*y^(-3/2)
	     (mul (div 3 4)
		  '$%pi
		  (power y (div -3 2))))
	    ((alike1 y z)
	     ;; Rd(x,y,y) = 3/(2*(y-x))*(Rc(x, y) - sqrt(x)/y)
	     (mul (div 3 (mul 2 (sub y x)))
		  (sub (ftake '%carlson_rc x y)
		       (div (power x 1//2)
			    y))))
	    ((alike1 x y)
	     ;; Rd(x,x,z) = 3/(z-x)*(Rc(z,x) - 1/sqrt(z))
	     (mul (div 3 (sub z x))
		  (sub (ftake '%carlson_rc z x)
		       (div 1 (power z 1//2)))))
	    ((and (eql z 1)
		  (or (and (eql x 0)
			   (eql y 2))
		      (and (eql x 2)
			   (eql y 0))))
	     ;; Rd(0,2,1) = 3*(gamma(3/4)^2)/sqrt(2*%pi)
	     ;; See https://dlmf.nist.gov/19.20.E22.
	     ;;
	     ;; But that's the same as
	     ;; 3*sqrt(%pi)*gamma(3/4)/gamma(1/4).  We can see this by
	     ;; taking the ratio to get
	     ;; gamma(1/4)*gamma(3/4)/sqrt(2)*%pi.  But
	     ;; gamma(1/4)*gamma(3/4) = beta(1/4,3/4) = sqrt(2)*%pi.
	     ;; Hence, the ratio is 1.
	     ;;
	     ;; Note also that Rd(x,y,z) = Rd(y,x,z)
	     (mul 3
		  (power '$%pi 1//2)
		  (div (ftake '%gamma (div 3 4))
		       (ftake '%gamma (div 1 4)))))
	    ((and (or (eql x 0) (eql y 0))
		  (eql z 1))
	     ;; 1/3*m*Rd(0,1-m,1) = K(m) - E(m).
	     ;; See https://dlmf.nist.gov/19.25.E1
	     ;;
	     ;; Thus, Rd(0,y,1) = 3/(1-y)*(K(1-y) - E(1-y))
	     ;;
	     ;; Note that Rd(x,y,z) = Rd(y,x,z).
	     (let ((m (sub 1 y)))
	       (mul (div 3 m)
		    (sub (ftake '%elliptic_kc m)
			 (ftake '%elliptic_ec m)))))
	    ((or (and (eql x 0)
		      (eql y 1))
		 (and (eql x 1)
		      (eql y 0)))
	     ;; 1/3*m*(1-m)*Rd(0,1,1-m) = E(m) - (1-m)*K(m)
	     ;; See https://dlmf.nist.gov/19.25.E1
	     ;;
	     ;; Thus
	     ;;  Rd(0,1,z) = 3/(z*(1-z))*(E(1-z) - z*K(1-z))
	     ;; Recall that Rd(x,y,z) = Rd(y,x,z).
	     (mul (div 3 (mul z (sub 1 z)))
		  (sub (ftake '%elliptic_ec (sub 1 z))
		       (mul z
			    (ftake '%elliptic_kc (sub 1 z))))))
	    ((float-numerical-eval-p x y z)
	     (calc ($float x) ($float y) ($float z)))
	    ((bigfloat-numerical-eval-p x y z)
	     (calc ($bfloat x) ($bfloat y) ($bfloat z)))
	    ((setf args (complex-float-numerical-eval-p x y z))
	     (destructuring-bind (x y z)
		 args
	       (calc ($float x) ($float y) ($float z))))
	    ((setf args (complex-bigfloat-numerical-eval-p x y z))
	     (destructuring-bind (x y z)
		 args
	       (calc ($bfloat x) ($bfloat y) ($bfloat z))))
	    (t
	     (give-up))))))

(def-simplifier carlson_rf (x y z)
  (let (args)
    (flet ((calc (x y z)
	     ;; At a pole the numerical algorithm fails or does not stop.
	     (when (<= 2 (count-if #'zerop1 (list x y z)))
	       (merror
		(intl:gettext "carlson_rf: carlson_rf(~:M, ~:M, ~:M) is undefined.")
		x y z))
	     (to (bigfloat::bf-rf (bigfloat:to x)
				  (bigfloat:to y)
				  (bigfloat:to z)))))
      ;; See https://dlmf.nist.gov/19.20.i
      (cond ((and (alike1 x y)
		  (alike1 y z))
	     ;; Rf(x,x,x) = x^(-1/2)
	     (power x -1//2))
	    ((and (zerop1 x)
		  (alike1 y z))
	     ;; Rf(0,y,y) = 1/2*%pi*y^(-1/2)
	     (mul 1//2 '$%pi
		  (power y -1//2)))
	    ((alike1 y z)
	     (ftake '%carlson_rc x y))
	    ((some #'(lambda (args)
		       (destructuring-bind (x y z)
			   args
			 (and (zerop1 x)
			      (eql y 1)
			      (eql z 2))))
		   (list (list x y z)
			 (list x z y)
			 (list y x z)
			 (list y z x)
			 (list z x y)
			 (list z y x)))
	     ;; Rf(0,1,2) = (gamma(1/4))^2/(4*sqrt(2*%pi))
	     ;;
	     ;; And Rf is symmetric in all the args, so check every
	     ;; permutation too.  This could probably be simplified
	     ;; without consing all the lists, but I'm lazy.
	     (div (power (ftake '%gamma (div 1 4)) 2)
		  (mul 4 (power (mul 2 '$%pi) 1//2))))
	    ((some #'(lambda (args)
		       (destructuring-bind (x y z)
			   args
			 (and (eq x '$%i)
			      (alike1 y (mul -1 '$%i))
			      (eql z 0))))
		   (list (list x y z)
			 (list x z y)
			 (list y x z)
			 (list y z x)
			 (list z x y)
			 (list z y x)))
	     ;; rf(%i, -%i, 0)
	     ;;   = 1/2*integrate(1/sqrt(t^2+1)/sqrt(t),t,0,inf)
	     ;;   = beta(1/4,1/4)/4;
	     ;; makegamma(%)
	     ;;   = gamma(1/4)^2/(4*sqrt(%pi))
	     ;;
	     ;; Rf is symmetric, so check all the permutations too.
	     (div (power (ftake '%gamma (div 1 4)) 2)
		  (mul 4 (power '$%pi 1//2))))
	    ((setf args
		   (some #'(lambda (args)
			     (destructuring-bind (x y z)
				 args
			       ;; Check that x = 0 and z = 1, and
			       ;; return y.
			       (and (zerop1 x)
				    (eql z 1)
				    y)))
			 (list (list x y z)
			       (list x z y)
			       (list y x z)
			       (list y z x)
			       (list z x y)
			       (list z y x))))
	     ;; Rf(0,1-m,1) = elliptic_kc(m).
	     ;; See https://dlmf.nist.gov/19.25.E1
	     (ftake '%elliptic_kc (sub 1 args)))
	    ((some #'(lambda (args)
		       (destructuring-bind (x y z)
			   args
			 (and (eq x '$%i)
			      (alike1 y (mul -1 '$%i))
			      (eql z 0))))
		   (list (list x y z)
			 (list x z y)
			 (list y x z)
			 (list y z x)
			 (list z x y)
			 (list z y x)))
	     ;; rf(%i, -%i, 0)
	     ;;   = 1/2*integrate(1/sqrt(t^2+1)/sqrt(t),t,0,inf)
	     ;;   = beta(1/4,1/4)/4;
	     ;; makegamma(%)
	     ;;   = gamma(1/4)^2/(4*sqrt(%pi))
	     ;;
	     ;; Rf is symmetric, so check all the permutations too.
	     (div (power (ftake '%gamma (div 1 4)) 2)
		  (mul 4 (power '$%pi 1//2))))
	    ((float-numerical-eval-p x y z)
	     (calc ($float x) ($float y) ($float z)))
	    ((bigfloat-numerical-eval-p x y z)
	     (calc ($bfloat x) ($bfloat y) ($bfloat z)))
	    ((setf args (complex-float-numerical-eval-p x y z))
	     (destructuring-bind (x y z)
		 args
	       (calc ($float x) ($float y) ($float z))))
	    ((setf args (complex-bigfloat-numerical-eval-p x y z))
	     (destructuring-bind (x y z)
		 args
	       (calc ($bfloat x) ($bfloat y) ($bfloat z))))
	    (t
	     (give-up))))))

(def-simplifier carlson_rj (x y z p)
  (let (args)
    (flet ((calc (x y z p)
	     ;; At a pole the numerical algorithm fails or does not stop.
	     (when (or (zerop1 p) (<= 2 (count-if #'zerop1 (list x y z))))
	       (merror
		(intl:gettext "carlson_rj: carlson_rj(~:M, ~:M, ~:M, ~:M) is undefined.")
		x y z p))
	     (to (bigfloat::bf-rj (bigfloat:to x)
				  (bigfloat:to y)
				  (bigfloat:to z)
				  (bigfloat:to p)))))
      ;; See https://dlmf.nist.gov/19.20.iii
      (cond ((and (alike1 x y)
		  (alike1 y z)
		  (alike1 z p))
	     ;; Rj(x,x,x,x) = x^(-3/2)
	     (power x (div -3 2)))
	    ((alike1 z p)
	     ;; Rj(x,y,z,z) = Rd(x,y,z)
	     (ftake '%carlson_rd x y z))
	    ((and (zerop1 x)
		  (alike1 y z))
	     ;; Rj(0,y,y,p) = 3*%pi/(2*(y*sqrt(p)+p*sqrt(y)))
	     (div (mul 3 '$%pi)
		  (mul 2
		       (add (mul y (power p 1//2))
			    (mul p (power y 1//2))))))
	    ((alike1 y z)
	     ;; Rj(x,y,y,p) = 3/(p-y)*(Rc(x,y) - Rc(x,p))
	     (mul (div 3 (sub p y))
		  (sub (ftake '%carlson_rc x y)
		       (ftake '%carlson_rc x p))))
	    ((and (alike1 y z)
		  (alike1 y p))
	     ;; Rj(x,y,y,y) = Rd(x,y,y)
	     (ftake '%carlson_rd x y y))
	    ((float-numerical-eval-p x y z p)
	     (calc ($float x) ($float y) ($float z) ($float p)))
	    ((bigfloat-numerical-eval-p x y z p)
	     (calc ($bfloat x) ($bfloat y) ($bfloat z) ($bfloat p)))
	    ((setf args (complex-float-numerical-eval-p x y z p))
	     (destructuring-bind (x y z p)
		 args
	       (calc ($float x) ($float y) ($float z) ($float p))))
	    ((setf args (complex-bigfloat-numerical-eval-p x y z p))
	     (destructuring-bind (x y z p)
		 args
	       (calc ($bfloat x) ($bfloat y) ($bfloat z) ($bfloat p))))
	    (t
	     (give-up))))))
		  
;;; Other Jacobian elliptic functions

;; jacobi_ns(u,m) = 1/jacobi_sn(u,m)
(defgrad %jacobi_ns ($u $m)
  ;; diff wrt u
  #$$ -((jacobi_cn(u,m)*jacobi_dn(u,m))/jacobi_sn(u,m)^2)$
  ;; diff wrt m
  #$$ -(((jacobi_cn(u,m)*jacobi_dn(u,m)
                  *(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
 /(2*m)
 +(jacobi_cn(u,m)^2*jacobi_sn(u,m))/(2*(1-m)))
 /jacobi_sn(u,m)^2)$)

(def-simplifier jacobi_ns (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
	   (to (bigfloat:/ (bigfloat::sn (bigfloat:to ($float u))
					 (bigfloat:to ($float m))))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (to (bigfloat:/ (bigfloat::sn (bigfloat:to ($float u))
				       (bigfloat:to ($float m)))))))
	  ((bigfloat-numerical-eval-p u m)
	   (let ((uu (bigfloat:to ($bfloat u)))
		 (mm (bigfloat:to ($bfloat m))))
	     (to (bigfloat:/ (bigfloat::sn uu mm)))))
	  ((setf args (complex-bigfloat-numerical-eval-p u m))
	   (destructuring-bind (u m)
	       args
	     (let ((uu (bigfloat:to ($bfloat u)))
		   (mm (bigfloat:to ($bfloat m))))
	       (to (bigfloat:/ (bigfloat::sn uu mm))))))
	  ((zerop1 m)
	   ;; A&S 16.6.10
	   (ftake '%csc u))
	  ((onep1 m)
	   ;; A&S 16.6.10
	   (ftake '%coth u))
	  ((zerop1 u)
	   (dbz-err1 'jacobi_ns))
	  ((and $trigsign (mminusp* u))
	   ;; ns is odd
	   (neg (ftake* '%jacobi_ns (neg u) m)))
	  ((and $triginverses
		(listp u)
		(member (caar u) '(%inverse_jacobi_sn
				   %inverse_jacobi_ns
				   %inverse_jacobi_cn
				   %inverse_jacobi_nc
				   %inverse_jacobi_dn
				   %inverse_jacobi_nd
				   %inverse_jacobi_sc
				   %inverse_jacobi_cs
				   %inverse_jacobi_sd
				   %inverse_jacobi_ds
				   %inverse_jacobi_cd
				   %inverse_jacobi_dc))
		(alike1 (third u) m))
	   (cond ((eq (caar u) '%inverse_jacobi_ns)
		  (second u))
		 (t
		  ;; Express in terms of sn:
		  ;; ns(x) = 1/sn(x)
		  (div 1 (ftake '%jacobi_sn u m)))))
	  ;; A&S 16.20 (Jacobi's Imaginary transformation)
	  ((and $%iargs (multiplep u '$%i))
	   ;; ns(i*u) = 1/sn(i*u) = -i/sc(u,m1) = -i*cs(u,m1)
	   (neg (mul '$%i
		     (ftake* '%jacobi_cs (coeff u '$%i 1) (add 1 (neg m))))))
	  ((setq coef (kc-arg2 u m))
	   ;; A&S 16.8.10
	   ;;
	   ;; ns(m*K+u) = 1/sn(m*K+u)
	   ;;
	   (destructuring-bind (lin const)
	       coef
	     (cond ((integerp lin)
		    (ecase (mod lin 4)
		      (0
		       ;; ns(4*m*K+u) = ns(u)
		       ;; ns(0) = infinity
		       (if (zerop1 const)
			   (dbz-err1 'jacobi_ns)
			   (ftake '%jacobi_ns const m)))
		      (1
		       ;; ns(4*m*K + K + u) = ns(K+u) = dc(u)
		       ;; ns(K) = 1
		       (if (zerop1 const)
			   1
			   (ftake '%jacobi_dc const m)))
		      (2
		       ;; ns(4*m*K+2*K + u) = ns(2*K+u) = -ns(u)
		       ;; ns(2*K) = infinity
		       (if (zerop1 const)
			   (dbz-err1 'jacobi_ns)
			   (neg (ftake '%jacobi_ns const m))))
		      (3
		       ;; ns(4*m*K+3*K+u) = ns(2*K + K + u) = -ns(K+u) = -dc(u)
		       ;; ns(3*K) = -1
		       (if (zerop1 const)
			   -1
			   (neg (ftake '%jacobi_dc const m))))))
		   ((and (alike1 lin 1//2)
			 (zerop1 const))
		    (div 1 (ftake '%jacobi_sn u m)))
		   (t
		    (give-up)))))	  
	  (t
	   ;; Nothing to do
	   (give-up)))))

;; jacobi_nc(u,m) = 1/jacobi_cn(u,m)
(defgrad %jacobi_nc ($u $m)
  ;; wrt u
  #$$(jacobi_dn(u,m)*jacobi_sn(u,m))/jacobi_cn(u,m)^2$
  ;; wrt m
  #$$-((-((jacobi_dn(u,m)*jacobi_sn(u,m)
                    *(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
 /(2*m))
 -(jacobi_cn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m)))
 /jacobi_cn(u,m)^2)$)

(def-simplifier jacobi_nc (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
	   (to (bigfloat:/ (bigfloat::cn (bigfloat:to ($float u))
					 (bigfloat:to ($float m))))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (to (bigfloat:/ (bigfloat::cn (bigfloat:to ($float u))
				       (bigfloat:to ($float m)))))))
	  ((bigfloat-numerical-eval-p u m)
	   (let ((uu (bigfloat:to ($bfloat u)))
		 (mm (bigfloat:to ($bfloat m))))
	     (to (bigfloat:/ (bigfloat::cn uu mm)))))
	  ((setf args (complex-bigfloat-numerical-eval-p u m))
	   (destructuring-bind (u m)
	       args
	     (let ((uu (bigfloat:to ($bfloat u)))
		   (mm (bigfloat:to ($bfloat m))))
	       (to (bigfloat:/ (bigfloat::cn uu mm))))))
	  ((zerop1 u)
	   1)
	  ((zerop1 m)
	   ;; A&S 16.6.8
	   (ftake '%sec u))
	  ((onep1 m)
	   ;; A&S 16.6.8
	   (ftake '%cosh u))
	  ((and $trigsign (mminusp* u))
	   ;; nc is even
	   (ftake* '%jacobi_nc (neg u) m))
	  ((and $triginverses
		(listp u)
		(member (caar u) '(%inverse_jacobi_sn
				   %inverse_jacobi_ns
				   %inverse_jacobi_cn
				   %inverse_jacobi_nc
				   %inverse_jacobi_dn
				   %inverse_jacobi_nd
				   %inverse_jacobi_sc
				   %inverse_jacobi_cs
				   %inverse_jacobi_sd
				   %inverse_jacobi_ds
				   %inverse_jacobi_cd
				   %inverse_jacobi_dc))
		(alike1 (third u) m))
	   (cond ((eq (caar u) '%inverse_jacobi_nc)
		  (second u))
		 (t
		  ;; Express in terms of cn:
		  ;; nc(x) = 1/cn(x)
		  (div 1 (ftake '%jacobi_cn u m)))))
	   ;; A&S 16.20 (Jacobi's Imaginary transformation)
	  ((and $%iargs (multiplep u '$%i))
	   ;; nc(i*u) = 1/cn(i*u) = 1/nc(u,1-m) = cn(u,1-m)
	   (ftake* '%jacobi_cn (coeff u '$%i 1) (add 1 (neg m))))
	  ((setq coef (kc-arg2 u m))
	   ;; A&S 16.8.8
	   ;;
	   ;; nc(u) = 1/cn(u)
	   ;;
	   (destructuring-bind (lin const)
	       coef
	     (cond ((integerp lin)
		    (ecase (mod lin 4)
		      (0
		       ;; nc(4*m*K+u) = nc(u)
		       ;; nc(0) = 1
		       (if (zerop1 const)
			   1
			   (ftake '%jacobi_nc const m)))
		      (1
		       ;; nc(4*m*K+K+u) = nc(K+u) = -ds(u)/sqrt(1-m)
		       ;; nc(K) = infinity
		       (if (zerop1 const)
			   (dbz-err1 'jacobi_nc)
			   (neg (div (ftake '%jacobi_ds const m)
				     (power (sub 1 m) 1//2)))))
		      (2
		       ;; nc(4*m*K+2*K+u) = nc(2*K+u) = -nc(u)
		       ;; nc(2*K) = -1
		       (if (zerop1 const)
			   -1
			   (neg (ftake '%jacobi_nc const m))))
		      (3
		       ;; nc(4*m*K+3*K+u) = nc(3*K+u) = nc(2*K+K+u) =
		       ;; -nc(K+u) = ds(u)/sqrt(1-m)
		       ;;
		       ;; nc(3*K) = infinity
		       (if (zerop1 const)
			   (dbz-err1 'jacobi_nc)
			   (div (ftake '%jacobi_ds const m)
				(power (sub 1 m) 1//2))))))
		   ((and (alike1 1//2 lin)
			 (zerop1 const))
		    (div 1 (ftake '%jacobi_cn u m)))
		   (t
		    (give-up)))))
	  (t
	   ;; Nothing to do
	   (give-up)))))

;; jacobi_nd(u,m) = 1/jacobi_dn(u,m)
(defgrad %jacobi_nd ($u $m)
  ;; wrt u
  #$$ (m*jacobi_cn(u,m)*jacobi_sn(u,m))/jacobi_dn(u,m)^2$
  ;; wrt m
  #$$ -((-((jacobi_cn(u,m)*jacobi_sn(u,m)
                     *(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
           /2)
          -(jacobi_dn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m)))
        /jacobi_dn(u,m)^2)$)
  

(def-simplifier jacobi_nd (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
	   (to (bigfloat:/ (bigfloat::dn (bigfloat:to ($float u))
					 (bigfloat:to ($float m))))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (to (bigfloat:/ (bigfloat::dn (bigfloat:to ($float u))
				       (bigfloat:to ($float m)))))))
	  ((bigfloat-numerical-eval-p u m)
	   (let ((uu (bigfloat:to ($bfloat u)))
		 (mm (bigfloat:to ($bfloat m))))
	     (to (bigfloat:/ (bigfloat::dn uu mm)))))
	  ((setf args (complex-bigfloat-numerical-eval-p u m))
	   (destructuring-bind (u m)
	       args
	     (let ((uu (bigfloat:to ($bfloat u)))
		   (mm (bigfloat:to ($bfloat m))))
	       (to (bigfloat:/ (bigfloat::dn uu mm))))))
	  ((zerop1 u)
	   1)
	  ((zerop1 m)
	   ;; A&S 16.6.6
	   1)
	  ((onep1 m)
	   ;; A&S 16.6.6
	   (ftake '%cosh u))
	  ((and $trigsign (mminusp* u))
	   ;; nd is even
	   (ftake* '%jacobi_nd (neg u) m))
	  ((and $triginverses
		(listp u)
		(member (caar u) '(%inverse_jacobi_sn
				   %inverse_jacobi_ns
				   %inverse_jacobi_cn
				   %inverse_jacobi_nc
				   %inverse_jacobi_dn
				   %inverse_jacobi_nd
				   %inverse_jacobi_sc
				   %inverse_jacobi_cs
				   %inverse_jacobi_sd
				   %inverse_jacobi_ds
				   %inverse_jacobi_cd
				   %inverse_jacobi_dc))
		(alike1 (third u) m))
	   (cond ((eq (caar u) '%inverse_jacobi_nd)
		  (second u))
		 (t
		  ;; Express in terms of dn:
		  ;; nd(x) = 1/dn(x)
		  (div 1 (ftake '%jacobi_dn u m)))))
	   ;; A&S 16.20 (Jacobi's Imaginary transformation)
	  ((and $%iargs (multiplep u '$%i))
	   ;; nd(i*u) = 1/dn(i*u) = 1/dc(u,1-m) = cd(u,1-m)
	   (ftake* '%jacobi_cd (coeff u '$%i 1) (add 1 (neg m))))
	  ((setq coef (kc-arg2 u m))
	   ;; A&S 16.8.6
	   ;;
	   (destructuring-bind (lin const)
	       coef
	     (cond ((integerp lin)
		    ;; nd has period 2K
		    (ecase (mod lin 2)
		      (0
		       ;; nd(2*m*K+u) = nd(u)
		       ;; nd(0) = 1
		       (if (zerop1 const)
			   1
			   (ftake '%jacobi_nd const m)))
		      (1
		       ;; nd(2*m*K+K+u) = nd(K+u) = dn(u)/sqrt(1-m)
		       ;; nd(K) = 1/sqrt(1-m)
		       (if (zerop1 const)
			   (power (sub 1 m) -1//2)
			   (div (ftake '%jacobi_nd const m)
				(power (sub 1 m) 1//2))))))
		   (t
		    (give-up)))))
	  (t
	   ;; Nothing to do
	   (give-up)))))

;; jacobi_sc(u,m) = jacobi_sn/jacobi_cn
(defgrad %jacobi_sc ($u $m)
  ;; wrt u
  #$$ jacobi_dn(u,m)/jacobi_cn(u,m)^2$
  ;; wrt m
  #$$ ((jacobi_cn(u,m)*jacobi_dn(u,m)*(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
       /(2*m)
       +(jacobi_cn(u,m)^2*jacobi_sn(u,m))/(2*(1-m)))
  /jacobi_cn(u,m)
  -(jacobi_sn(u,m)*(-((jacobi_dn(u,m)*jacobi_sn(u,m)
                                *(u-elliptic_e(asin(jacobi_sn(u,m)),m)
                                              /(1-m)))
                      /(2*m))
                     -(jacobi_cn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m))))
  /jacobi_cn(u,m)^2$)

(def-simplifier jacobi_sc (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
       (let ((fu (bigfloat:to ($float u)))
	     (fm (bigfloat:to ($float m))))
	 (to (bigfloat:/ (bigfloat::sn fu fm) (bigfloat::cn fu fm)))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((fu (bigfloat:to ($float u)))
	       (fm (bigfloat:to ($float m))))
	   (to (bigfloat:/ (bigfloat::sn fu fm) (bigfloat::cn fu fm))))))
      ((bigfloat-numerical-eval-p u m)
       (let ((uu (bigfloat:to ($bfloat u)))
	     (mm (bigfloat:to ($bfloat m))))
	 (to (bigfloat:/ (bigfloat::sn uu mm)
			 (bigfloat::cn uu mm)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((uu (bigfloat:to ($bfloat u)))
	       (mm (bigfloat:to ($bfloat m))))
	   (to (bigfloat:/ (bigfloat::sn uu mm)
			   (bigfloat::cn uu mm))))))
      ((zerop1 u)
       0)
      ((zerop1 m)
       ;; A&S 16.6.9
       (ftake '%tan u))
      ((onep1 m)
       ;; A&S 16.6.9
       (ftake '%sinh u))
      ((and $trigsign (mminusp* u))
       ;; sc is odd
       (neg (ftake* '%jacobi_sc (neg u) m)))
      ((and $triginverses
	    (listp u)
	    (member (caar u) '(%inverse_jacobi_sn
			       %inverse_jacobi_ns
			       %inverse_jacobi_cn
			       %inverse_jacobi_nc
			       %inverse_jacobi_dn
			       %inverse_jacobi_nd
			       %inverse_jacobi_sc
			       %inverse_jacobi_cs
			       %inverse_jacobi_sd
			       %inverse_jacobi_ds
			       %inverse_jacobi_cd
			       %inverse_jacobi_dc))
	    (alike1 (third u) m))
       (cond ((eq (caar u) '%inverse_jacobi_sc)
	      (second u))
	     (t
	      ;; Express in terms of sn and cn
	      ;; sc(x) = sn(x)/cn(x)
	      (div (ftake '%jacobi_sn u m)
		   (ftake '%jacobi_cn u m)))))
      ;; A&S 16.20 (Jacobi's Imaginary transformation)
      ((and $%iargs (multiplep u '$%i))
       ;; sc(i*u) = sn(i*u)/cn(i*u) = i*sc(u,m1)/nc(u,m1) = i*sn(u,m1)
       (mul '$%i
	    (ftake* '%jacobi_sn (coeff u '$%i 1) (add 1 (neg m)))))
      ((setq coef (kc-arg2 u m))
       ;; A&S 16.8.9
       ;; sc(2*m*K+u) = sc(u)
       (destructuring-bind (lin const)
	   coef
	 (cond ((integerp lin)
		(ecase (mod lin 2)
		  (0
		   ;; sc(2*m*K+ u) = sc(u)
		   ;; sc(0) = 0
		   (if (zerop1 const)
		       1
		       (ftake '%jacobi_sc const m)))
		  (1
		   ;; sc(2*m*K + K + u) = sc(K+u)= - cs(u)/sqrt(1-m)
		   ;; sc(K) = infinity
		   (if (zerop1 const)
		       (dbz-err1 'jacobi_sc)
		       (mul -1
			    (div (ftake* '%jacobi_cs const m)
				 (power (sub 1 m) 1//2)))))))
	       ((and (alike1 lin 1//2)
		     (zerop1 const))
		;; From A&S 16.3.3 and 16.5.2:
		;; sc(1/2*K) = 1/(1-m)^(1/4)
		(power (sub 1 m) (div -1 4)))
	       (t
		(give-up)))))
      (t
       ;; Nothing to do
       (give-up)))))

;; jacobi_sd(u,m) = jacobi_sn/jacobi_dn
(defgrad %jacobi_sd ($u $m)
  ;; wrt u
  #$$ jacobi_cn(u,m)/jacobi_dn(u,m)^2$
  ;; wrt m
  #$$ ((jacobi_cn(u,m)*jacobi_dn(u,m)*(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
       /(2*m)
       +(jacobi_cn(u,m)^2*jacobi_sn(u,m))/(2*(1-m)))
  /jacobi_dn(u,m)
 -(jacobi_sn(u,m)*(-((jacobi_cn(u,m)*jacobi_sn(u,m)
                               *(u-elliptic_e(asin(jacobi_sn(u,m)),m)
                                             /(1-m)))
                     /2)
                    -(jacobi_dn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m))))
  /jacobi_dn(u,m)^2$)

(def-simplifier jacobi_sd (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
       (let ((fu (bigfloat:to ($float u)))
	     (fm (bigfloat:to ($float m))))
	 (to (bigfloat:/ (bigfloat::sn fu fm) (bigfloat::dn fu fm)))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((fu (bigfloat:to ($float u)))
	       (fm (bigfloat:to ($float m))))
	   (to (bigfloat:/ (bigfloat::sn fu fm) (bigfloat::dn fu fm))))))
      ((bigfloat-numerical-eval-p u m)
       (let ((uu (bigfloat:to ($bfloat u)))
	     (mm (bigfloat:to ($bfloat m))))
	 (to (bigfloat:/ (bigfloat::sn uu mm)
			 (bigfloat::dn uu mm)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((uu (bigfloat:to ($bfloat u)))
	       (mm (bigfloat:to ($bfloat m))))
	   (to (bigfloat:/ (bigfloat::sn uu mm)
			   (bigfloat::dn uu mm))))))
      ((zerop1 u)
       0)
      ((zerop1 m)
       ;; A&S 16.6.5
       (ftake '%sin u))
      ((onep1 m)
       ;; A&S 16.6.5
       (ftake '%sinh u))
      ((and $trigsign (mminusp* u))
       ;; sd is odd
       (neg (ftake* '%jacobi_sd (neg u) m)))
      ((and $triginverses
	    (listp u)
	    (member (caar u) '(%inverse_jacobi_sn
			       %inverse_jacobi_ns
			       %inverse_jacobi_cn
			       %inverse_jacobi_nc
			       %inverse_jacobi_dn
			       %inverse_jacobi_nd
			       %inverse_jacobi_sc
			       %inverse_jacobi_cs
			       %inverse_jacobi_sd
			       %inverse_jacobi_ds
			       %inverse_jacobi_cd
			       %inverse_jacobi_dc))
	    (alike1 (third u) m))
       (cond ((eq (caar u) '%inverse_jacobi_sd)
	      (second u))
	     (t
	      ;; Express in terms of sn and dn
	      (div (ftake '%jacobi_sn u m)
		   (ftake '%jacobi_dn u m)))))
      ;; A&S 16.20 (Jacobi's Imaginary transformation)
      ((and $%iargs (multiplep u '$%i))
       ;; sd(i*u) = sn(i*u)/dn(i*u) = i*sc(u,m1)/dc(u,m1) = i*sd(u,m1)
       (mul '$%i
	    (ftake* '%jacobi_sd (coeff u '$%i 1) (add 1 (neg m)))))
      ((setq coef (kc-arg2 u m))
       ;; A&S 16.8.5
       ;; sd(4*m*K+u) = sd(u)
       (destructuring-bind (lin const)
	   coef
	 (cond ((integerp lin)
		(ecase (mod lin 4)
		  (0
		   ;; sd(4*m*K+u) = sd(u)
		   ;; sd(0) = 0
		   (if (zerop1 const)
		       0
		       (ftake '%jacobi_sd const m)))
		  (1
		   ;; sd(4*m*K+K+u) = sd(K+u) = cn(u)/sqrt(1-m)
		   ;; sd(K) = 1/sqrt(m1)
		   (if (zerop1 const)
		       (power (sub 1 m) 1//2)
		       (div (ftake '%jacobi_cn const m)
			    (power (sub 1 m) 1//2))))
		  (2
		   ;; sd(4*m*K+2*K+u) = sd(2*K+u) = -sd(u)
		   ;; sd(2*K) = 0
		   (if (zerop1 const)
		       0
		       (neg (ftake '%jacobi_sd const m))))
		  (3
		   ;; sd(4*m*K+3*K+u) = sd(3*K+u) = sd(2*K+K+u) =
		   ;; -sd(K+u) = -cn(u)/sqrt(1-m)
		   ;; sd(3*K) = -1/sqrt(m1)
		   (if (zerop1 const)
		       (neg (power (sub 1 m) -1//2))
		       (neg (div (ftake '%jacobi_cn const m)
				 (power (sub 1 m) 1//2)))))))
	       ((and (alike1 lin 1//2)
		     (zerop1 const))
		;; jacobi_sn/jacobi_dn
		(div (ftake '%jacobi_sn
			    (mul 1//2
				 (ftake '%elliptic_kc m))
			    m)
		     (ftake '%jacobi_dn
			    (mul 1//2
				 (ftake '%elliptic_kc m))
			    m)))
	       (t
		(give-up)))))
      (t
       ;; Nothing to do
       (give-up)))))

;; jacobi_cs(u,m) = jacobi_cn/jacobi_sn
(defgrad %jacobi_cs ($u $m)
  ;; wrt u
  #$$ -(jacobi_dn(u,m)/jacobi_sn(u,m)^2)$
  ;; wrt m
  #$$ (-((jacobi_dn(u,m)*jacobi_sn(u,m)
                   *(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
         /(2*m))
        -(jacobi_cn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m)))
  /jacobi_sn(u,m)
  -(jacobi_cn(u,m)*((jacobi_cn(u,m)*jacobi_dn(u,m)
                              *(u-elliptic_e(asin(jacobi_sn(u,m)),m)
                                            /(1-m)))
                    /(2*m)
                    +(jacobi_cn(u,m)^2*jacobi_sn(u,m))/(2*(1-m))))
  /jacobi_sn(u,m)^2$)

(def-simplifier jacobi_cs (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
       (let ((fu (bigfloat:to ($float u)))
	     (fm (bigfloat:to ($float m))))
	 (to (bigfloat:/ (bigfloat::cn fu fm) (bigfloat::sn fu fm)))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((fu (bigfloat:to ($float u)))
	       (fm (bigfloat:to ($float m))))
	   (to (bigfloat:/ (bigfloat::cn fu fm) (bigfloat::sn fu fm))))))
      ((bigfloat-numerical-eval-p u m)
       (let ((uu (bigfloat:to ($bfloat u)))
	     (mm (bigfloat:to ($bfloat m))))
	 (to (bigfloat:/ (bigfloat::cn uu mm)
			 (bigfloat::sn uu mm)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((uu (bigfloat:to ($bfloat u)))
	       (mm (bigfloat:to ($bfloat m))))
	   (to (bigfloat:/ (bigfloat::cn uu mm)
			   (bigfloat::sn uu mm))))))
      ((zerop1 m)
       ;; A&S 16.6.12
       (ftake '%cot u))
      ((onep1 m)
       ;; A&S 16.6.12
       (ftake '%csch u))
      ((zerop1 u)
       (dbz-err1 'jacobi_cs))
      ((and $trigsign (mminusp* u))
       ;; cs is odd
       (neg (ftake* '%jacobi_cs (neg u) m)))
      ((and $triginverses
	    (listp u)
	    (member (caar u) '(%inverse_jacobi_sn
			       %inverse_jacobi_ns
			       %inverse_jacobi_cn
			       %inverse_jacobi_nc
			       %inverse_jacobi_dn
			       %inverse_jacobi_nd
			       %inverse_jacobi_sc
			       %inverse_jacobi_cs
			       %inverse_jacobi_sd
			       %inverse_jacobi_ds
			       %inverse_jacobi_cd
			       %inverse_jacobi_dc))
	    (alike1 (third u) m))
       (cond ((eq (caar u) '%inverse_jacobi_cs)
	      (second u))
	     (t
	      ;; Express in terms of cn an sn
	      (div (ftake '%jacobi_cn u m)
		   (ftake '%jacobi_sn u m)))))
      ;; A&S 16.20 (Jacobi's Imaginary transformation)
      ((and $%iargs (multiplep u '$%i))
       ;; cs(i*u) = cn(i*u)/sn(i*u) = -i*nc(u,m1)/sc(u,m1) = -i*ns(u,m1)
       (neg (mul '$%i
		 (ftake* '%jacobi_ns (coeff u '$%i 1) (add 1 (neg m))))))
      ((setq coef (kc-arg2 u m))
       ;; A&S 16.8.12
       ;; 
       ;; cs(2*m*K + u) = cs(u)
       (destructuring-bind (lin const)
	   coef
	 (cond ((integerp lin)
		(ecase (mod lin 2)
		  (0
		   ;; cs(2*m*K + u) = cs(u)
		   ;; cs(0) = infinity
		   (if (zerop1 const)
		       (dbz-err1 'jacobi_cs)
		       (ftake '%jacobi_cs const m)))
		  (1
		   ;; cs(K+u) = -sqrt(1-m)*sc(u)
		   ;; cs(K) = 0
		   (if (zerop1 const)
		       0
		       (neg (mul (power (sub 1 m) 1//2)
				 (ftake '%jacobi_sc const m)))))))
	       ((and (alike1 lin 1//2)
		     (zerop1 const))
		;; 1/jacobi_sc
		(div 1
		     (ftake '%jacobi_sc (mul 1//2
					    (ftake '%elliptic_kc m))
			    m)))
	       (t
		(give-up)))))
      (t
       ;; Nothing to do
       (give-up)))))

;; jacobi_cd(u,m) = jacobi_cn/jacobi_dn
(defgrad %jacobi_cd ($u $m)
  ;; wrt u
  #$$ ((m-1)*jacobi_sn(u,m))/jacobi_dn(u,m)^2$
  ;; wrt m
  #$$ (-((jacobi_dn(u,m)*jacobi_sn(u,m)
                  *(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
 /(2*m))
 -(jacobi_cn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m)))
 /jacobi_dn(u,m)
 -(jacobi_cn(u,m)*(-((jacobi_cn(u,m)*jacobi_sn(u,m)
                                    *(u-elliptic_e(asin(jacobi_sn(u,m)),m)
                                        /(1-m)))
                  /2)
                  -(jacobi_dn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m))))
  /jacobi_dn(u,m)^2$
  )

(def-simplifier jacobi_cd (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
       (let ((fu (bigfloat:to ($float u)))
	     (fm (bigfloat:to ($float m))))
	 (to (bigfloat:/ (bigfloat::cn fu fm) (bigfloat::dn fu fm)))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((fu (bigfloat:to ($float u)))
	       (fm (bigfloat:to ($float m))))
	   (to (bigfloat:/ (bigfloat::cn fu fm) (bigfloat::dn fu fm))))))
      ((bigfloat-numerical-eval-p u m)
       (let ((uu (bigfloat:to ($bfloat u)))
	     (mm (bigfloat:to ($bfloat m))))
	 (to (bigfloat:/ (bigfloat::cn uu mm) (bigfloat::dn uu mm)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((uu (bigfloat:to ($bfloat u)))
	       (mm (bigfloat:to ($bfloat m))))
	   (to (bigfloat:/ (bigfloat::cn uu mm) (bigfloat::dn uu mm))))))
      ((zerop1 u)
       1)
      ((zerop1 m)
       ;; A&S 16.6.4
       (ftake '%cos u))
      ((onep1 m)
       ;; A&S 16.6.4
       1)
      ((and $trigsign (mminusp* u))
       ;; cd is even
       (ftake* '%jacobi_cd (neg u) m))
      ((and $triginverses
	    (listp u)
	    (member (caar u) '(%inverse_jacobi_sn
			       %inverse_jacobi_ns
			       %inverse_jacobi_cn
			       %inverse_jacobi_nc
			       %inverse_jacobi_dn
			       %inverse_jacobi_nd
			       %inverse_jacobi_sc
			       %inverse_jacobi_cs
			       %inverse_jacobi_sd
			       %inverse_jacobi_ds
			       %inverse_jacobi_cd
			       %inverse_jacobi_dc))
	    (alike1 (third u) m))
       (cond ((eq (caar u) '%inverse_jacobi_cd)
	      (second u))
	     (t
	      ;; Express in terms of cn and dn
	      (div (ftake '%jacobi_cn u m)
		   (ftake '%jacobi_dn u m)))))
      ;; A&S 16.20 (Jacobi's Imaginary transformation)
      ((and $%iargs (multiplep u '$%i))
       ;; cd(i*u) = cn(i*u)/dn(i*u) = nc(u,m1)/dc(u,m1) = nd(u,m1)
       (ftake* '%jacobi_nd (coeff u '$%i 1) (add 1 (neg m))))
      ((setf coef (kc-arg2 u m))
       ;; A&S 16.8.4
       ;;
       (destructuring-bind (lin const)
	   coef
	 (cond ((integerp lin)
		(ecase (mod lin 4)
		  (0
		   ;; cd(4*m*K + u) = cd(u)
		   ;; cd(0) = 1
		   (if (zerop1 const)
		       1
		       (ftake '%jacobi_cd const m)))
		  (1
		   ;; cd(4*m*K + K + u) = cd(K+u) = -sn(u)
		   ;; cd(K) = 0
		   (if (zerop1 const)
		       0
		       (neg (ftake '%jacobi_sn const m))))
		  (2
		   ;; cd(4*m*K + 2*K + u) = cd(2*K+u) = -cd(u)
		   ;; cd(2*K) = -1
		   (if (zerop1 const)
		       -1
		       (neg (ftake '%jacobi_cd const m))))
		  (3
		   ;; cd(4*m*K + 3*K + u) = cd(2*K + K + u) =
		   ;; -cd(K+u) = sn(u)
		   ;; cd(3*K) = 0
		   (if (zerop1 const)
		       0
		       (ftake '%jacobi_sn const m)))))
	       ((and (alike1 lin 1//2)
		     (zerop1 const))
		;; jacobi_cn/jacobi_dn
		(div (ftake '%jacobi_cn
			    (mul 1//2
				 (ftake '%elliptic_kc m))
			    m)
		     (ftake '%jacobi_dn
			    (mul 1//2
				 (ftake '%elliptic_kc m))
			    m)))
	       (t
		;; Nothing to do
		(give-up)))))
      (t
       ;; Nothing to do
       (give-up)))))  

;; jacobi_ds(u,m) = jacobi_dn/jacobi_sn
(defgrad %jacobi_ds ($u $m)
  ;; wrt u
  #$$ -(jacobi_cn(u,m)/jacobi_sn(u,m)^2)$
  ;; wrt m
  #$$ (-((jacobi_cn(u,m)*jacobi_sn(u,m)
                  *(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
 /2)
 -(jacobi_dn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m)))
 /jacobi_sn(u,m)
 -(jacobi_dn(u,m)*((jacobi_cn(u,m)*jacobi_dn(u,m)
                                  *(u-elliptic_e(asin(jacobi_sn(u,m)),m)
                                      /(1-m)))
                  /(2*m)
                  +(jacobi_cn(u,m)^2*jacobi_sn(u,m))/(2*(1-m))))
  /jacobi_sn(u,m)^2$)

(def-simplifier jacobi_ds (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
       (let ((fu (bigfloat:to ($float u)))
	     (fm (bigfloat:to ($float m))))
	 (to (bigfloat:/ (bigfloat::dn fu fm) (bigfloat::sn fu fm)))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((fu (bigfloat:to ($float u)))
	       (fm (bigfloat:to ($float m))))
	   (to (bigfloat:/ (bigfloat::dn fu fm) (bigfloat::sn fu fm))))))
      ((bigfloat-numerical-eval-p u m)
       (let ((uu (bigfloat:to ($bfloat u)))
	     (mm (bigfloat:to ($bfloat m))))
	 (to (bigfloat:/ (bigfloat::dn uu mm)
			 (bigfloat::sn uu mm)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((uu (bigfloat:to ($bfloat u)))
	       (mm (bigfloat:to ($bfloat m))))
	   (to (bigfloat:/ (bigfloat::dn uu mm)
			   (bigfloat::sn uu mm))))))
      ((zerop1 m)
       ;; A&S 16.6.11
       (ftake '%csc u))
      ((onep1 m)
       ;; A&S 16.6.11
       (ftake '%csch u))
      ((zerop1 u)
       (dbz-err1 'jacobi_ds))
      ((and $trigsign (mminusp* u))
       (neg (ftake* '%jacobi_ds (neg u) m)))
      ((and $triginverses
	    (listp u)
	    (member (caar u) '(%inverse_jacobi_sn
			       %inverse_jacobi_ns
			       %inverse_jacobi_cn
			       %inverse_jacobi_nc
			       %inverse_jacobi_dn
			       %inverse_jacobi_nd
			       %inverse_jacobi_sc
			       %inverse_jacobi_cs
			       %inverse_jacobi_sd
			       %inverse_jacobi_ds
			       %inverse_jacobi_cd
			       %inverse_jacobi_dc))
	    (alike1 (third u) m))
       (cond ((eq (caar u) '%inverse_jacobi_ds)
	      (second u))
	     (t
	      ;; Express in terms of dn and sn
	      (div (ftake '%jacobi_dn u m)
		   (ftake '%jacobi_sn u m)))))
      ;; A&S 16.20 (Jacobi's Imaginary transformation)
      ((and $%iargs (multiplep u '$%i))
       ;; ds(i*u) = dn(i*u)/sn(i*u) = -i*dc(u,m1)/sc(u,m1) = -i*ds(u,m1)
       (neg (mul '$%i
		 (ftake* '%jacobi_ds (coeff u '$%i 1) (add 1 (neg m))))))
      ((setf coef (kc-arg2 u m))
       ;; A&S 16.8.11
       (destructuring-bind (lin const)
	   coef
	 (cond ((integerp lin)
		(ecase (mod lin 4)
		  (0
		   ;; ds(4*m*K + u) = ds(u)
		   ;; ds(0) = infinity
		   (if (zerop1 const)
		       (dbz-err1 'jacobi_ds)
		       (ftake '%jacobi_ds const m)))
		  (1
		   ;; ds(4*m*K + K + u) = ds(K+u) = sqrt(1-m)*nc(u)
		   ;; ds(K) = sqrt(1-m)
		   (if (zerop1 const)
		       (power (sub 1 m) 1//2)
		       (mul (power (sub 1 m) 1//2)
			    (ftake '%jacobi_nc const m))))
		  (2
		   ;; ds(4*m*K + 2*K + u) = ds(2*K+u) = -ds(u)
		   ;; ds(0) = pole
		   (if (zerop1 const)
		       (dbz-err1 'jacobi_ds)
		       (neg (ftake '%jacobi_ds const m))))
		  (3
		   ;; ds(4*m*K + 3*K + u) = ds(2*K + K + u) =
		   ;; -ds(K+u) = -sqrt(1-m)*nc(u)
		   ;; ds(3*K) = -sqrt(1-m)
		   (if (zerop1 const)
		       (neg (power (sub 1 m) 1//2))
		       (neg (mul (power (sub 1 m) 1//2)
				 (ftake '%jacobi_nc u m)))))))
	       ((and (alike1 lin 1//2)
		     (zerop1 const))
		;; jacobi_dn/jacobi_sn
		(div
		 (ftake '%jacobi_dn
			(mul 1//2 (ftake '%elliptic_kc m))
			m)
		 (ftake '%jacobi_sn
			(mul 1//2 (ftake '%elliptic_kc m))
			m)))
	       (t
		;; Nothing to do
		(give-up)))))
      (t
       ;; Nothing to do
       (give-up)))))

;; jacobi_dc(u,m) = jacobi_dn/jacobi_cn
(defgrad %jacobi_dc ($u $m)
  ;; wrt u
  #$$ ((1-m)*jacobi_sn(u,m))/jacobi_cn(u,m)^2$
  ;; wrt m
  #$$ (-((jacobi_cn(u,m)*jacobi_sn(u,m)
                  *(u-elliptic_e(asin(jacobi_sn(u,m)),m)/(1-m)))
 /2)
 -(jacobi_dn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m)))
 /jacobi_cn(u,m)
 -(jacobi_dn(u,m)*(-((jacobi_dn(u,m)*jacobi_sn(u,m)
                                    *(u-elliptic_e(asin(jacobi_sn(u,m)),m)
                                        /(1-m)))
                  /(2*m))
                  -(jacobi_cn(u,m)*jacobi_sn(u,m)^2)/(2*(1-m))))
  /jacobi_cn(u,m)^2$
  )

(defgrad %jacobi_dc (u m)
  ;; wrt u
  '((mtimes) ((mplus) 1 ((mtimes) -1 m))
    ((mexpt) ((%jacobi_cn) u m) -2)
    ((%jacobi_sn) u m))
  ;; wrt m
  '((mplus)
   ((mtimes) ((mexpt) ((%jacobi_cn) u m) -1)
    ((mplus)
     ((mtimes) ((rat) -1 2)
      ((mexpt) ((mplus) 1 ((mtimes) -1 m)) -1)
      ((%jacobi_dn) u m)
      ((mexpt) ((%jacobi_sn) u m) 2))
     ((mtimes) ((rat) -1 2) ((%jacobi_cn) u m)
      ((%jacobi_sn) u m)
      ((mplus) u
       ((mtimes) -1
	         ((mexpt) ((mplus) 1 ((mtimes) -1 m)) -1)
	         ((%elliptic_e) ((%asin) ((%jacobi_sn) u m))
	                        m))))))
   ((mtimes) -1 ((mexpt) ((%jacobi_cn) u m) -2)
    ((%jacobi_dn) u m)
    ((mplus)
     ((mtimes) ((rat) -1 2)
      ((mexpt) ((mplus) 1 ((mtimes) -1 m)) -1)
      ((%jacobi_cn) u m)
      ((mexpt) ((%jacobi_sn) u m) 2))
     ((mtimes) ((rat) -1 2) ((mexpt) m -1)
      ((%jacobi_dn) u m) ((%jacobi_sn) u m)
      ((mplus) u
       ((mtimes) -1
	         ((mexpt) ((mplus) 1 ((mtimes) -1 m)) -1)
	         ((%elliptic_e) ((%asin) ((%jacobi_sn) u m))
	                        m))))))))

(def-simplifier jacobi_dc (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
       (let ((fu (bigfloat:to ($float u)))
	     (fm (bigfloat:to ($float m))))
	 (to (bigfloat:/ (bigfloat::dn fu fm) (bigfloat::cn fu fm)))))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((fu (bigfloat:to ($float u)))
	       (fm (bigfloat:to ($float m))))
	   (to (bigfloat:/ (bigfloat::dn fu fm) (bigfloat::cn fu fm))))))
      ((bigfloat-numerical-eval-p u m)
       (let ((uu (bigfloat:to ($bfloat u)))
	     (mm (bigfloat:to ($bfloat m))))
	 (to (bigfloat:/ (bigfloat::dn uu mm)
			 (bigfloat::cn uu mm)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
	   args
	 (let ((uu (bigfloat:to ($bfloat u)))
	       (mm (bigfloat:to ($bfloat m))))
	   (to (bigfloat:/ (bigfloat::dn uu mm)
			   (bigfloat::cn uu mm))))))
      ((zerop1 u)
       1)
      ((zerop1 m)
       ;; A&S 16.6.7
       (ftake '%sec u))
      ((onep1 m)
       ;; A&S 16.6.7
       1)
      ((and $trigsign (mminusp* u))
       (ftake* '%jacobi_dc (neg u) m))
      ((and $triginverses
	    (listp u)
	    (member (caar u) '(%inverse_jacobi_sn
			       %inverse_jacobi_ns
			       %inverse_jacobi_cn
			       %inverse_jacobi_nc
			       %inverse_jacobi_dn
			       %inverse_jacobi_nd
			       %inverse_jacobi_sc
			       %inverse_jacobi_cs
			       %inverse_jacobi_sd
			       %inverse_jacobi_ds
			       %inverse_jacobi_cd
			       %inverse_jacobi_dc))
	    (alike1 (third u) m))
       (cond ((eq (caar u) '%inverse_jacobi_dc)
	      (second u))
	     (t
	      ;; Express in terms of dn and cn
	      (div (ftake '%jacobi_dn u m)
		   (ftake '%jacobi_cn u m)))))
      ;; A&S 16.20 (Jacobi's Imaginary transformation)
      ((and $%iargs (multiplep u '$%i))
       ;; dc(i*u) = dn(i*u)/cn(i*u) = dc(u,m1)/nc(u,m1) = dn(u,m1)
       (ftake* '%jacobi_dn (coeff u '$%i 1) (add 1 (neg m))))
      ((setf coef (kc-arg2 u m))
       ;; See A&S 16.8.7
       (destructuring-bind (lin const)
	   coef
	 (cond ((integerp lin)
		(ecase (mod lin 4)
		  (0
		   ;; dc(4*m*K + u) = dc(u)
		   ;; dc(0) = 1
		   (if (zerop1 const)
		       1
		       (ftake '%jacobi_dc const m)))
		  (1
		   ;; dc(4*m*K + K + u) = dc(K+u) = -ns(u)
		   ;; dc(K) = pole
		   (if (zerop1 const)
		       (dbz-err1 'jacobi_dc)
		       (neg (ftake '%jacobi_ns const m))))
		  (2
		   ;; dc(4*m*K + 2*K + u) = dc(2*K+u) = -dc(u)
		   ;; dc(2K) = -1
		   (if (zerop1 const)
		       -1
		       (neg (ftake '%jacobi_dc const m))))
		  (3
		   ;; dc(4*m*K + 3*K + u) = dc(2*K + K + u) =
		   ;; -dc(K+u) = ns(u)
		   ;; dc(3*K) = ns(0) = inf
		   (if (zerop1 const)
		       (dbz-err1 'jacobi_dc)
		       (ftake '%jacobi_dc const m)))))
	       ((and (alike1 lin 1//2)
		     (zerop1 const))
		;; jacobi_dn/jacobi_cn
		(div
		 (ftake '%jacobi_dn
			(mul 1//2 (ftake '%elliptic_kc m))
			m)
		 (ftake '%jacobi_cn
			(mul 1//2 (ftake '%elliptic_kc m))
			m)))
	       (t
		;; Nothing to do
		(give-up)))))
      (t
       ;; Nothing to do
       (give-up)))))

;;; Other inverse Jacobian functions

;; inverse_jacobi_ns(x)
;;
;; Let u = inverse_jacobi_ns(x).  Then jacobi_ns(u) = x or
;; 1/jacobi_sn(u) = x or
;;
;; jacobi_sn(u) = 1/x
;;
;; so u = inverse_jacobi_sn(1/x)
(defgrad %inverse_jacobi_ns ($x $m)
  ;; wrt x
  ;; Whittaker and Watson, example in 22.122
  ;; inverse_jacobi_ns(u,m) = integrate(1/sqrt(t^2-1)/sqrt(t^2-m), t, u, inf)
  ;; -> -1/sqrt(x^2-1)/sqrt(x^2-m)
  #$$ -(1/(sqrt(x^2-1)*sqrt(x^2-m)))$
  ;; wrt m
  nil)

(def-simplifier inverse_jacobi_ns (u m)
  (cond
    ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-ns u m))
    ((zerop1 m)
     ;; ans(x,0) = F(asin(1/x),0) = asin(1/x)
     (ftake '%elliptic_f (ftake '%asin (div 1 u)) 0))
    ((onep1 m)
     ;; ans(x,1) = F(asin(1/x),1) = log(tan(pi/2+asin(1/x)/2))
     (ftake '%elliptic_f (ftake '%asin (div 1 u)) 1))
    ((onep1 u)
     (ftake '%elliptic_kc m))
    ((alike1 u -1)
     (neg (ftake '%elliptic_kc m)))
    ((and (eq $triginverses '$all)
	  (listp u)
	  (eq (caar u) '%jacobi_ns)
	  (alike1 (third u) m))
     ;; inverse_jacobi_ns(ns(u)) = u
     (second u))
    (t
     ;; Nothing to do
     (give-up))))

;; inverse_jacobi_nc(x)
;;
;; Let u = inverse_jacobi_nc(x).  Then jacobi_nc(u) = x or
;; 1/jacobi_cn(u) = x or
;;
;; jacobi_cn(u) = 1/x
;;
;; so u = inverse_jacobi_cn(1/x)
(defgrad %inverse_jacobi_nc ($x $m)
  ;; wrt x
  ;; Whittaker and Watson, example in 22.122
  ;; inverse_jacobi_nc(u,m) = integrate(1/sqrt(t^2-1)/sqrt((1-m)*t^2+m), t, 1, u)
  ;; -> 1/sqrt(x^2-1)/sqrt((1-m)*x^2+m)
  #$$ 1/(sqrt(x^2-1)*sqrt(m-(m-1)*x^2))$
  ;; wrt m
  nil)

(def-simplifier inverse_jacobi_nc (u m)
  (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-nc u m))
	((onep1 u)
	 0)
	((alike1 u -1)
	 (mul 2 (ftake '%elliptic_kc m)))
	((and (eq $triginverses '$all)
	      (listp u)
	      (eq (caar u) '%jacobi_nc)
	      (alike1 (third u) m))
	 ;; inverse_jacobi_nc(nc(u)) = u
	 (second u))
	(t
	 ;; Nothing to do
	 (give-up))))

;; inverse_jacobi_nd(x)
;;
;; Let u = inverse_jacobi_nd(x).  Then jacobi_nd(u) = x or
;; 1/jacobi_dn(u) = x or
;;
;; jacobi_dn(u) = 1/x
;;
;; so u = inverse_jacobi_dn(1/x)
(defgrad %inverse_jacobi_nd ($x $m)
  ;; wrt x
  ;; Whittaker and Watson, example in 22.122
  ;; inverse_jacobi_nd(u,m) = integrate(1/sqrt(t^2-1)/sqrt(1-(1-m)*t^2), t, 1, u)
  ;; -> 1/sqrt(u^2-1)/sqrt(1-(1-m)*t^2)
  #$$ 1/(sqrt(x^2-1)*sqrt((m-1)*x^2+1))$
  ;; wrt m
  nil
  )

(def-simplifier inverse_jacobi_nd (u m)
  (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-nd u m))
	((onep1 u)
	 0)
	((onep1 ($ratsimp (mul (power (sub 1 m) 1//2) u)))
	 ;; jacobi_nd(1/sqrt(1-m),m) = K(m).  This follows from
	 ;; jacobi_dn(sqrt(1-m),m) = K(m).
	 (ftake '%elliptic_kc m))
	((and (eq $triginverses '$all)
	      (listp u)
	      (eq (caar u) '%jacobi_nd)
	      (alike1 (third u) m))
	 ;; inverse_jacobi_nd(nd(u)) = u
	 (second u))
	(t
	 ;; Nothing to do
	 (give-up))))

;; inverse_jacobi_sc(x)
;;
;; Let u = inverse_jacobi_sc(x).  Then jacobi_sc(u) = x or
;; x = jacobi_sn(u)/jacobi_cn(u)
;;
;; x^2 = sn^2/cn^2
;;     = sn^2/(1-sn^2)
;;
;; so
;;
;; sn^2 = x^2/(1+x^2)
;;
;; sn(u) = x/sqrt(1+x^2)
;;
;; u = inverse_sn(x/sqrt(1+x^2))
;;
(defgrad %inverse_jacobi_sc ($x $m)
  ;; wrt x
  ;; Whittaker and Watson, example in 22.122
  ;; inverse_jacobi_sc(u,m) = integrate(1/sqrt(1+t^2)/sqrt(1+(1-m)*t^2), t, 0, u)
  ;; -> 1/sqrt(1+x^2)/sqrt(1+(1-m)*x^2)
  #$$ 1/(sqrt(x^2+1)*sqrt(1-(m-1)*x^2))$
  ;; wrt m
  nil
)


(def-simplifier inverse_jacobi_sc (u m)
  (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-sc u m))
	((zerop1 u)
	 ;; jacobi_sc(0,m) = 0
	 0)
	((and (eq $triginverses '$all)
	      (listp u)
	      (eq (caar u) '%jacobi_sc)
	      (alike1 (third u) m))
	 ;; inverse_jacobi_sc(sc(u)) = u
	 (second u))
	(t
	 ;; Nothing to do
	 (give-up))))

;; inverse_jacobi_sd(x)
;;
;; Let u = inverse_jacobi_sd(x).  Then jacobi_sd(u) = x or
;; x = jacobi_sn(u)/jacobi_dn(u)
;;
;; x^2 = sn^2/dn^2
;;     = sn^2/(1-m*sn^2)
;;
;; so
;;
;; sn^2 = x^2/(1+m*x^2)
;;
;; sn(u) = x/sqrt(1+m*x^2)
;;
;; u = inverse_sn(x/sqrt(1+m*x^2))
;;
(defgrad %inverse_jacobi_sd ($x $m)
  ;; wrt x
  ;; Whittaker and Watson, example in 22.122
  ;; inverse_jacobi_sd(u,m) = integrate(1/sqrt(1-(1-m)*t^2)/sqrt(1+m*t^2), t, 0, u)
  ;; -> 1/sqrt(1-(1-m)*x^2)/sqrt(1+m*x^2)
  #$$ 1/(sqrt((m-1)*x^2+1)*sqrt(m*x^2+1))$
  ;; wrt m
  nil)

(def-simplifier inverse_jacobi_sd (u m)
  (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-sd u m))
	((zerop1 u)
	 0)
	((eql 0 ($ratsimp (sub u (div 1 (power (sub 1 m) 1//2)))))
	 ;; inverse_jacobi_sd(1/sqrt(1-m), m) = elliptic_kc(m)
	 ;;
	 ;; We can see this from inverse_jacobi_sd(x,m) =
	 ;; inverse_jacobi_sn(x/sqrt(1+m*x^2), m).  So
	 ;; inverse_jacobi_sd(1/sqrt(1-m),m) = inverse_jacobi_sn(1,m)
	 (ftake '%elliptic_kc m))
	((and (eq $triginverses '$all)
	      (listp u)
	      (eq (caar u) '%jacobi_sd)
	      (alike1 (third u) m))
	 ;; inverse_jacobi_sd(sd(u)) = u
	 (second u))
	(t
	 ;; Nothing to do
	 (give-up))))

;; inverse_jacobi_cs(x)
;;
;; Let u = inverse_jacobi_cs(x).  Then jacobi_cs(u) = x or
;; 1/x = 1/jacobi_cs(u) = jacobi_sc(u)
;;
;; u = inverse_sc(1/x)
;;
(defgrad %inverse_jacobi_cs ($x $m)
  ;; wrt x
  ;; Whittaker and Watson, example in 22.122
  ;; inverse_jacobi_cs(u,m) = integrate(1/sqrt(t^2+1)/sqrt(t^2+(1-m)), t, u, inf)
  ;; -> -1/sqrt(x^2+1)/sqrt(x^2+(1-m))
  #$$ -(1/(sqrt(x^2+1)*sqrt(x^2-m+1)))$
  ;; wrt m
  nil
)

(def-simplifier inverse_jacobi_cs (u m)
  (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-cs u m))
	((zerop1 u)
	 (ftake '%elliptic_kc m))
	(t
	 ;; Nothing to do
	 (give-up))))

;; inverse_jacobi_cd(x)
;;
;; Let u = inverse_jacobi_cd(x).  Then jacobi_cd(u) = x or
;; x = jacobi_cn(u)/jacobi_dn(u)
;;
;; x^2 = cn^2/dn^2
;;     = (1-sn^2)/(1-m*sn^2)
;;
;; or
;;
;; sn^2 = (1-x^2)/(1-m*x^2)
;;
;; sn(u) = sqrt(1-x^2)/sqrt(1-m*x^2)
;;
;; u = inverse_sn(sqrt(1-x^2)/sqrt(1-m*x^2))
;;
(defgrad %inverse_jacobi_cd ($x $m)
  ;; wrt x
  ;; Whittaker and Watson, example in 22.122
  ;; inverse_jacobi_cd(u,m) = integrate(1/sqrt(1-t^2)/sqrt(1-m*t^2), t, u, 1)
  ;; -> -1/sqrt(1-x^2)/sqrt(1-m*x^2)
  #$$ -(1/(sqrt(1-x^2)*sqrt(1-m*x^2)))$
  ;; wrt m
  nil
)

(def-simplifier inverse_jacobi_cd (u m)
  (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-cd u m))
	((onep1 u)
	 0)
	((zerop1 u)
	 (ftake '%elliptic_kc m))
	((and (eq $triginverses '$all)
	      (listp u)
	      (eq (caar u) '%jacobi_cd)
	      (alike1 (third u) m))
	 ;; inverse_jacobi_cd(cd(u)) = u
	 (second u))
	(t
	 ;; Nothing to do
	 (give-up))))

;; inverse_jacobi_ds(x)
;;
;; Let u = inverse_jacobi_ds(x).  Then jacobi_ds(u) = x or
;; 1/x = 1/jacobi_ds(u) = jacobi_sd(u)
;;
;; u = inverse_sd(1/x)
;;
(defgrad %inverse_jacobi_ds ($x $m)
  ;; wrt x
  ;; Whittaker and Watson, example in 22.122
  ;; inverse_jacobi_ds(u,m) = integrate(1/sqrt(t^2-(1-m))/sqrt(t^2+m), t, u, inf)
  ;; -> -1/sqrt(x^2-(1-m))/sqrt(x^2+m)
  #$$ -(1/(sqrt(x^2+m-1)*sqrt(x^2+m)))$
  ;; wrt m
  nil)
  
(def-simplifier inverse_jacobi_ds (u m)
  (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-ds u m))
	((and $trigsign (mminusp* u))
	 (neg (ftake* '%inverse_jacobi_ds (neg u) m)))
	((eql 0 ($ratsimp (sub u (power (sub 1 m) 1//2))))
	 ;; inverse_jacobi_ds(sqrt(1-m),m) = elliptic_kc(m)
	 ;;
	 ;; Since inverse_jacobi_ds(sqrt(1-m), m) =
	 ;; inverse_jacobi_sd(1/sqrt(1-m),m).  And we know from
	 ;; above that this is elliptic_kc(m)
	 (ftake '%elliptic_kc m))
	((and (eq $triginverses '$all)
	      (listp u)
	      (eq (caar u) '%jacobi_ds)
	      (alike1 (third u) m))
	 ;; inverse_jacobi_ds(ds(u)) = u
	 (second u))
	(t
	 ;; Nothing to do
	 (give-up))))


;; inverse_jacobi_dc(x)
;;
;; Let u = inverse_jacobi_dc(x).  Then jacobi_dc(u) = x or
;; 1/x = 1/jacobi_dc(u) = jacobi_cd(u)
;;
;; u = inverse_cd(1/x)
;;
(defgrad %inverse_jacobi_dc ($x $m)
  ;; wrt x
  ;; Note: Whittaker and Watson, example in 22.122 says
  ;; inverse_jacobi_dc(u,m) = integrate(1/sqrt(t^2-1)/sqrt(t^2-m),
  ;; t, u, 1) but that seems wrong.  A&S 17.4.47 says
  ;; integrate(1/sqrt(t^2-1)/sqrt(t^2-m), t, a, u) =
  ;; inverse_jacobi_cd(x,m).  Lawden 3.2.8 says the same.
  ;; functions.wolfram.com says the derivative is
  ;; 1/sqrt(t^2-1)/sqrt(t^2-m).
  #$$ 1/(sqrt(x^2-1)*sqrt(x^2-m))$
  ;; wrt m
  nil
)

(def-simplifier inverse_jacobi_dc (u m)
  (cond ((inverse-jacobi-numerical-eval #'bigfloat::bf-inverse-jacobi-dc u m))
	((onep1 u)
	 0)
	((and (eq $triginverses '$all)
	      (listp u)
	      (eq (caar u) '%jacobi_dc)
	      (alike1 (third u) m))
	 ;; inverse_jacobi_dc(dc(u)) = u
	 (second u))
	(t
	 ;; Nothing to do
	 (give-up))))

;; Convert an inverse Jacobian function into the equivalent elliptic
;; integral F.
;;
;; See A&S 17.4.41-17.4.52.
(defun make-elliptic-f (e)
  (cond ((atom e)
	 e)
	((member (caar e) '(%inverse_jacobi_sc %inverse_jacobi_cs
			    %inverse_jacobi_nd %inverse_jacobi_dn
			    %inverse_jacobi_sn %inverse_jacobi_cd
			    %inverse_jacobi_dc %inverse_jacobi_ns
			    %inverse_jacobi_nc %inverse_jacobi_ds
			    %inverse_jacobi_sd %inverse_jacobi_cn))
	 ;; We have some inverse Jacobi function.  Convert it to the F form.
	 (destructuring-bind ((fn &rest ops) u m)
	     e
	   (declare (ignore ops))
	   (ecase fn
	     (%inverse_jacobi_sc
	      ;; A&S 17.4.41
	      (ftake '%elliptic_f (ftake '%atan u) m))
	     (%inverse_jacobi_cs
	      ;; A&S 17.4.42
	      (ftake '%elliptic_f (ftake '%atan (div 1 u)) m))
	     (%inverse_jacobi_nd
	      ;; A&S 17.4.43
	      (ftake '%elliptic_f
		     (ftake '%asin
			    (mul (power m -1//2)
				 (div 1 u)
				 (power (add -1 (mul u u))
					1//2)))
		     m))
	     (%inverse_jacobi_dn
	      ;; A&S 17.4.44
	      (ftake '%elliptic_f
		     (ftake '%asin (mul
				   (power m  -1//2)
				   (power (sub 1 (power u 2)) 1//2)))
		     m))
	     (%inverse_jacobi_sn
	      ;; A&S 17.4.45
	      (ftake '%elliptic_f (ftake '%asin u) m))
	     (%inverse_jacobi_cd
	      ;; A&S 17.4.46
	      (ftake '%elliptic_f
		     (ftake '%asin
			    (power (div (sub 1 (mul u u))
					(sub 1 (mul m u u)))
				   1//2))
		     m))
	     (%inverse_jacobi_dc
	      ;; A&S 17.4.47
	      (ftake '%elliptic_f
		     (ftake '%asin
			    (power (div (sub (mul u u) 1)
					(sub (mul u u) m))
				   1//2))
		     m))
	     (%inverse_jacobi_ns
	      ;; A&S 17.4.48
	      (ftake '%elliptic_f (ftake '%asin (div 1 u)) m))
	     (%inverse_jacobi_nc
	      ;; A&S 17.4.49
	      (ftake '%elliptic_f (ftake '%acos (div 1 u)) m))
	     (%inverse_jacobi_ds
	      ;; A&S 17.4.50
	      (ftake '%elliptic_f
		     (ftake '%asin
			    (power (add m (mul u u))
				   -1//2))
		     m))
	     (%inverse_jacobi_sd
	      ;; A&S 17.4.51
	      (ftake '%elliptic_f
		     (ftake '%asin
			    (div u
				 (power (add 1 (mul m u u))
					1//2)))
		     m))
	     (%inverse_jacobi_cn
	      ;; A&S 17.4.52
	      (ftake '%elliptic_f (ftake '%acos u) m)))))
	(t
	 (recur-apply #'make-elliptic-f e))))

(defmfun $make_elliptic_f (e)
  (if (atom e)
      e
      (simplify (make-elliptic-f e))))

(defun make-elliptic-e (e)
  (cond ((atom e) e)
	((eq (caar e) '%jacobi_epsilon)
	 (destructuring-bind ((ffun &rest ops) u m) e
	   (declare (ignore ffun ops))
	   (ftake '%elliptic_e (ftake '%jacobi_am u m) m)))
	(t
	 (recur-apply #'make-elliptic-e e))))

(defmfun $make_elliptic_e (e)
  (if (atom e)
      e
      (simplify (make-elliptic-e e))))
  

(in-package :bigfloat)
;; Eu(u,m) = integrate(jacobi_dn(v,m)^2,v,0,u)
;;         = integrate(sqrt((1-m*t^2)/(1-t^2)),t,0,jacobi_sn(u,m))
;;
;; Eu(u,m) = E(am(u),m)
;;
;; where E(u,m) is elliptic-e above.
;;
;; Checks.
;; Lawden gives the following relationships
;;
;; E(u+v,m) = E(u,m) + E(v,m) - m*sn(u,m)*sn(v,m)*sn(u+v,m)
;; E(u,0) = u, E(u,1) = tanh u
;;
;; E(i*u,k) = i*sc(u,k')*dn(u,k') - i*E(u,k') + i*u
;;
;; E(2*i*K',m) = 2*i*(K'(m)-E'(m))
;;
;; E(u + 2*i*K',m) = E(u,m) + 2*i*(K'(m) - E'(m))
;;
;; E(u+K,m) = E(u,m) + E(m) - m*sn(u,m)*cd(u,m)
(defun jacobi-epsilon (u m)
  (cond
    ((zerop m)
     ;; dn(u|0) = 1 so E(u|m) = u
     u)
    ((= m 1)
     ;; dn(u|1) = sech(u).  Then
     ;;
     ;;   E(u|1) = integrate(dn(t|1)^2, t, 0, u)
     ;;          = integrate(sech(t)^2, t, 0, u)
     ;;          = tanh(u)
     (tanh u))
    ((or (minusp (realpart u))
         (and (zerop (realpart u)) (minusp (imagpart u))))
     ;; E(u|m) is odd in u.  Evaluate it only for realpart(u) > 0, or
     ;; for u on the nonnegative imaginary axis, so that E(-u|m) =
     ;; -E(u|m) exactly.
     (- (jacobi-epsilon (- u) m)))
    ((complexp m)
     ;; Notation: E(u|m) is jacobi_epsilon(u,m), E(m) is elliptic_ec(m), and
     ;; K(m) is elliptic_kc(m).  K(m), E(m), K(1-m) and E(1-m) are ELL-K,
     ;; ELL-E, ELL-KP and ELL-EP below.
     ;;
     ;; E(u|m) is quasi-periodic:
     ;;
     ;;   E(z + 2*K(m)|m) = E(z|m) + 2*E(m)
     ;;   E(z + 2*i*K(1-m)|m) = E(z|m) + 2*i*(K(1-m) - E(1-m))
     ;;
     ;; Write u = a*2*K(m) + b*2*i*K(1-m) with a and b real, and reduce u
     ;; to w = u - j*2*K(m) - k*2*i*K(1-m) with j = round(a), k = round(b),
     ;; so E(u|m) = E(w|m) + 2*j*E(m) + 2*i*k*(K(1-m) - E(1-m)).  For
     ;; complex m, the descending Landen transformation in sn, cn and dn
     ;; scales the argument by a complex factor, so a large argument gives
     ;; sin an argument with a large imaginary part and sn, cn and dn
     ;; overflow or lose all accuracy.
     ;;
     ;; Carlson's idea: with s = sn(w|m), c = cn(w|m), d = dn(w|m),
     ;;
     ;;   w' = s*rf(c^2, d^2, 1)
     ;;      = integrate(1/sqrt((1-t^2)*(1-m*t^2)), t, 0, s)
     ;;
     ;;   e  = s*rf(c^2, d^2, 1) - (m/3)*s^3*rd(c^2, d^2, 1)
     ;;      = w' - (m/3)*s^3*rd(c^2, d^2, 1)
     ;;      = integrate(sqrt(1-m*t^2)/sqrt(1-t^2), t, 0, s)
     ;;
     ;; The integrals above are along the same path.  See (Carlson,
     ;; Numer. Algorithms 10 (1995), eqs. (59)-(60)).
     ;;
     ;; Substituting t = sn(v|m), dt = cn(v|m)*dn(v|m)*dv, turns the
     ;; first into integrate(1, v, 0, w') and the second into
     ;; integrate(dn(v|m)^2, v, 0, w'), so e = E(w'|m) with sn(w'|m) =
     ;; s.
     ;;
     ;; w' is a principal inverse of sn and need not be w.  sn(w|m) has
     ;; periods 4*K(m) and 2*i*K(1-m), so sn(w'|m) = sn(w|m) means that,
     ;; for some integers p and q, either
     ;;
     ;;   w = w' + 2*p*K(m) + 2*i*q*K(1-m)
     ;;
     ;; or
     ;;
     ;;   w = 2*K(m) - w' + 2*p*K(m) + 2*i*q*K(1-m).
     ;;
     ;; With the quasi-periodicity and E(2*K(m) - z|m) = 2*E(m) - E(z|m),
     ;; the two cases give
     ;;
     ;;   E(w|m) = e + 2*p*E(m) + 2*i*q*(K(1-m) - E(1-m))
     ;;   E(w|m) = 2*E(m) - e + 2*p*E(m) + 2*i*q*(K(1-m) - E(1-m))
     ;;
     ;; p and q are the lattice coordinates of w - w' or of
     ;; w + w' - 2*K(m); the case that holds is the one whose coordinates
     ;; are integers.
     (let* ((ell-k (bf-elliptic-k m))
            (ell-e (bf-elliptic-ec m))
            (ell-kp (bf-elliptic-k (- 1 m)))
            (ell-ep (bf-elliptic-ec (- 1 m)))
            ;; w1 = 2*K(m)
            (w1 (* 2 ell-k))
            ;; w2 = 2*%i*K'(m) = 2*%i*K(1-m)
            (w2 (* #c(0 2) ell-kp))
            (det (- (* (realpart w1) (imagpart w2))
                    (* (realpart w2) (imagpart w1)))))
       (flet ((lattice-coords (z)
                ;; Real a and b such that z = a*w1 + b*w2.
                ;; Write this in real and imaginary parts:
                ;;
                ;;   a*Re(w1) + b*Re(w2) = Re(z)
                ;;   a*Im(w1) + b*Im(w2) = Im(z)
                ;;
                ;; Solve for a and b and return these values. DET is
                ;; the determinant of the above matrix.
                (values (/ (- (* (realpart z) (imagpart w2))
                              (* (realpart w2) (imagpart z)))
                           det)
                        (/ (- (* (realpart w1) (imagpart z))
                              (* (realpart z) (imagpart w1)))
                           det)))
              (lattice-e (j k)
                ;; E(z + j*w1 + k*w2|m) - E(z|m)
                ;;   = 2*j*E(m) + 2*i*k*(K(1-m) - E(1-m))
                (+ (* 2 j ell-e)
                   (* #c(0 2) k (- ell-kp ell-ep))))
              (off-lattice (a b)
                ;; How far a*w1 + b*w2 is from a period: 0 when a and
                ;; b are integers.
                (+ (abs (nth-value 1 (round a)))
                   (abs (nth-value 1 (round b))))))
         (multiple-value-bind (a b)
             (lattice-coords u)
           ;; Reduce u to w = u - j*w1 - k*w2, near the origin, so sn,
           ;; cn and dn are evaluated at a small argument.  Then
           ;; E(u|m) = E(w|m) + LATTICE-E(j, k).
           (let* ((j (round a))
                  (k (round b))
                  (w (- u (* j w1) (* k w2))))
             ;; Compute sn(w|m), cn(w|m), and dn(w|m)
             (multiple-value-bind (s c d)
                 (elliptic-sn-cn-dn-descending w m (sqrt (- 1 m)))
               ;; Use Carlson's idea to compute w' (W-PRIME) and e (E).
               (let* ((c2 (* c c))
                      (d2 (* d d))
                      (rf (bf-rf c2 d2 1))
                      (w-prime (* s rf))
                      (e (- w-prime
                            (* (/ m 3) s s s (bf-rd c2 d2 1)))))
                 ;; Since w' = s*rf, e = s*rf - (m/3)*s^3*rd(c^2, d^2, 1)
                 ;; is Carlson's form of E, and e = E(w'|m).  Either
                 ;; w - w' or w + w' - 2*K(m) is a period.  A1 and B1
                 ;; are the lattice coordinates of w - w', and A2 and B2
                 ;; those of w + w' - 2*K(m).
                 (multiple-value-bind (a1 b1)
                     (lattice-coords (- w w-prime))
                   (multiple-value-bind (a2 b2)
                       (lattice-coords (- (+ w w-prime) w1))
                     ;; In exact arithmetic one pair of coordinates is
                     ;; integers.  With rounding, neither is exactly, so
                     ;; OFF-LATTICE measures how far each pair is from
                     ;; the nearest integers, |a - round(a)| +
                     ;; |b - round(b)|, and the case with the smaller
                     ;; distance is the one that holds:
                     ;;
                     ;;   If w - w' = a1*w1 + b1*w2,
                     ;;   E(w|m) = e + LATTICE-E(round(a1), round(b1)).
                     ;;
                     ;;   If w + w' - 2*K(m) = a2*w1 + b2*w2,
                     ;;   E(w|m) = 2*E(m) - e + LATTICE-E(round(a2), round(b2)).
                     (+ (lattice-e j k)
                        (if (<= (off-lattice a1 b1)
                                (off-lattice a2 b2))
                            (+ e (lattice-e (round a1) (round b1)))
                            (+ (- (* 2 ell-e) e)
                               (lattice-e (round a2) (round b2))))))))))))))
    ((realp u)
     (cond ((> m 1)
            ;; E(u|m) = sqrt(m)*E(sqrt(m)*u|1/m) - (m-1)*u
            ;;
            ;; From A&S 16.11:
            ;;
            ;;   dn(u,m) = cn(sqrt(m)*u,1/m)
            ;;
            ;; So, let s = sqrt(m)*t:
            ;;
            ;;   E(u|m) = integrate(dn^2(t,m), t, 0, u)
            ;;          = integrate(cn^2(s,1/m), s, 0, sqrt(m)*u)/sqrt(m)
            ;;
            ;; But A&S 16.9.1 gives cn^2(z,mu) = 1 - 1/mu + dn^2(z,mu)/mu,
            ;; so with mu = 1/m, cn^2(s,1/m) = (1 - m) + m*dn^2(s,1/m) and
            ;;
            ;;   E(u|m) = ((1-m)*sqrt(m)*u + m*E(sqrt(m)*u|1/m))/sqrt(m)
            ;;          = sqrt(m)*E(sqrt(m)*u|1/m) - (m-1)*u
            (let ((root-m (sqrt m)))
              (- (* root-m (jacobi-epsilon (* root-m u) (/ m)))
                 (* (- m 1) u))))
           (t
            ;; DLMF https://dlmf.nist.gov/22.16.E28:
            ;;
            ;; E(u + 2*n*K|m) = E(u|m) + 2*n*E(m)
            (let ((ell-k (bf-elliptic-k m))
                  (ell-e (bf-elliptic-ec m)))
              (multiple-value-bind (n u-rem)
                  (floor u (* 2 ell-k))
                ;; 0 <= u-rem < 2*K
                (+ (* 2 n ell-e)
                   (cond ((>= u-rem ell-k)
                          ;; 0 <= u-rem - K < K so
                          ;; E(u + K|m) = E(u|m) + E(m) - m*sn(u|m)*cd(u|m)
                          ;;
                          ;; See https://dlmf.nist.gov/22.16.E28
                          (let ((u-k (- u-rem ell-k)))
                            (- (+ (bf-elliptic-e (atan (sn u-k m) (cn u-k m)) m)
                                  ell-e)
                               (/ (* m (sn u-k m) (cn u-k m))
                                  (dn u-k m)))))
                         (t
                          ;; Eu(u|m) = E(am(w,m)|m).  But using
                          ;; am(w,m) = asin(sn(w,m)) is
                          ;; ill-conditioned as sn -> 1.  Instead,
                          ;; note that sn(w,m) = sin(am(w,m)) and
                          ;; cn(w,m) = cos(am(w,m)).  Then
                          ;; sn(w,m)/cn(w,m) = tan(am(w,m)) so
                          ;; atan(sn(w,m)/cn(w,m)) = am(w,m).  But
                          ;; use atan2 to get the desired angle.
                          (bf-elliptic-e (atan (sn u-rem m) (cn u-rem m))
                                         m)))))))))
    ((complexp u)
     ;; From Lawden:
     ;;
     ;; E(u+i*v, m) = E(u,m) -i*E(v,m') + i*v + i*sc(v,m')*dn(v,m')
     ;;                -i*m*sn(u,m)*sc(v,m')*sn(u+i*v,m)
     ;;
     ;; This cancels badly near cn(v,m') = 0.  For m > 0, reduce v to
     ;; |v| <= K'/2 with
     ;;
     ;; E(u + 2*i*K') = E(u) + 2*i*(K' - E')
     ;; E(u + s*i*K') = E(u) + cs(u)*dn(u) + s*i*(K' - E'), s = 1 or -1
     ;;
     ;; For m <= 0, cn(v,m') = dn(sqrt(m')*v,1/m') > 0.
     (let* ((u-r (realpart u))
            (m1 (- 1 m))
            (reducep (< m1 1))
            (ell-kp (if reducep (bf-elliptic-k m1) 0))
            (ell-ep (if reducep (bf-elliptic-ec m1) 0))
            (n (if reducep (round (imagpart u) (* 2 ell-kp)) 0))
            (v (- (imagpart u) (* 2 n ell-kp)))
            (s (cond ((not reducep) 0)
                     ((> v (/ ell-kp 2)) 1)
                     ((< v (- (/ ell-kp 2))) -1)
                     (t 0)))
            (u-i (- v (* s ell-kp)))
            (w (complex u-r u-i)))
       (+ (jacobi-epsilon u-r m)
          (* #c(0 1) (+ (* 2 n) s) (- ell-kp ell-ep))
          (if (zerop s)
              0
              (/ (* (cn w m) (dn w m))
                 (sn w m)))
          (* #c(0 1)
             (- (+ u-i
                   (/ (* (sn u-i m1) (dn u-i m1))
                      (cn u-i m1)))
                (+ (jacobi-epsilon u-i m1)
                   (/ (* m (sn u-r m) (sn u-i m1) (sn w m))
                      (cn u-i m1))))))))))

(in-package :maxima)

(defgrad %jacobi_epsilon ($u $m)
  ;; wrt u
  #$$ jacobi_dn(u,m)^2 $
  ;; wrt m
  nil
)

(def-simplifier jacobi_epsilon (u m)
  (let (coef args)
    (cond
      ((float-numerical-eval-p u m)
       (bigfloat::jacobi-epsilon ($float u) ($float m)))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
           args
         (to (bigfloat::jacobi-epsilon (bigfloat:to ($float u))
                                       (bigfloat:to ($float m))))))
      ((bigfloat-numerical-eval-p u m)
       (to (bigfloat::jacobi-epsilon (bigfloat:to ($bfloat u))
                                     (bigfloat:to ($bfloat m)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
           args
         (to (bigfloat::jacobi-epsilon (bigfloat:to ($bfloat u))
                                       (bigfloat:to ($bfloat m))))))
      ((zerop1 u)
       0)
      ((zerop1 m)
       ;; dn(u|0) = 1, so E(u|0) = u
       u)
      ((onep1 m)
       ;; dn(u|1) = sech(u), so E(u|1) = tanh(u)
       (ftake '%tanh u))
      ((setq coef (kc-arg2 u m))
       ;; u = lin*K(m) + const.  The same cases as JACOBI_SN.  With
       ;; E(u + 2*K(m)|m) = E(u|m) + 2*E(m) and
       ;; E(u + K(m)|m) = E(u|m) + E(m) - m*sn(u|m)*cd(u|m)
       ;; (https://dlmf.nist.gov/22.16.E28),
       ;;
       ;;   E(2*k*K(m) + u|m) = E(u|m) + 2*k*E(m)
       ;;   E((2*k+1)*K(m) + u|m) = E(u|m) + (2*k+1)*E(m) - m*sn(u|m)*cd(u|m)
       (destructuring-bind (lin const)
           coef
         (cond ((integerp lin)
                ;; lin-e = lin*E(m), complete elliptic E
                (let ((lin-e (mul lin (ftake '%elliptic_ec m))))
                  (cond ((zerop1 const)
                         ;; E(n*K(m)|m) = n*E(m)
                         lin-e)
                        ((evenp lin)
                         ;; lin = 2*k:
                         ;;   E(2*k*K(m) + u|m) = E(u|m) + 2*k*E(m)
                          (add (ftake '%jacobi_epsilon const m) lin-e))
                        (t
                         ;; lin = 2*k+1:
                         ;;   E((2*k+1)*K(m) + u|m)
                         ;;     = E(u|m) + (2*k+1)*E(m) - m*sn(u|m)*cd(u|m)
                         (add (ftake '%jacobi_epsilon const m)
                              lin-e
                              (neg (mul m
                                        (ftake '%jacobi_sn const m)
                                        (ftake '%jacobi_cd const m))))))))
               ((and (alike1 lin 1//2)
                     (zerop1 const))
                ;; E(K(m)|m) = 2*E(K(m)/2|m) - m*sn(K(m)/2|m)^2 by the
                ;; addition formula, and sn(K(m)/2|m)^2 = 1/(1+sqrt(1-m))
                ;; (A&S 16.5.2), so
                ;;
                ;;   E(K(m)/2|m) = (E(m) + 1 - sqrt(1-m))/2
                (div (add (ftake '%elliptic_ec m)
                          1
                          (neg (power (sub 1 m) 1//2)))
                     2))
               ((and (alike1 lin 3//2)
                     (zerop1 const))
                ;; From the odd case above with u = K(m)/2, since
                ;; m*sn(K(m)/2|m)*cd(K(m)/2|m) = 1 - sqrt(1-m):
                ;;
                ;;   E(3*K(m)/2|m) = (3*E(m) - 1 + sqrt(1-m))/2
                (div (add (mul 3 (ftake '%elliptic_ec m))
                          -1
                          (power (sub 1 m) 1//2))
                     2))
               (t
                (give-up)))))
      (t
       (give-up)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Integrals.  At present with respect to first argument only.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A&S 16.24.1: integrate(jacobi_sn(u,m),u)
;;              = log(jacobi_dn(u,m)-sqrt(m)*jacobi_cn(u,m))/sqrt(m)
(defprop %jacobi_sn
  ((u m)
   ((mtimes simp) ((mexpt simp) m ((rat simp) -1 2))
    ((%log simp)
     ((mplus simp)
      ((mtimes simp) -1 ((mexpt simp) m ((rat simp) 1 2))
       ((%jacobi_cn simp) u m))
      ((%jacobi_dn simp) u m))))
   nil)
  integral)

;; A&S 16.24.2: integrate(jacobi_cn(u,m),u) = acos(jacobi_dn(u,m))/sqrt(m)
(defprop %jacobi_cn
  ((u m)
   ((mtimes simp) ((mexpt simp) m ((rat simp) -1 2))
    ((%acos simp) ((%jacobi_dn simp) u m))) 
   nil)
  integral)

;; A&S 16.24.3: integrate(jacobi_dn(u,m),u) = asin(jacobi_sn(u,m))
(defprop %jacobi_dn
  ((u m)
   ((%asin simp) ((%jacobi_sn simp) u m)) 
   nil)
  integral)

;; A&S 16.24.4: integrate(jacobi_cd(u,m),u) 
;;              = log(jacobi_nd(u,m)+sqrt(m)*jacobi_sd(u,m))/sqrt(m)
(defprop %jacobi_cd
  ((u m)
   ((mtimes simp) ((mexpt simp) m ((rat simp) -1 2))
    ((%log simp)
     ((mplus simp) ((%jacobi_nd simp) u m)
      ((mtimes simp) ((mexpt simp) m ((rat simp) 1 2))
       ((%jacobi_sd simp) u m))))) 
   nil)
  integral)

;; integrate(jacobi_sd(u,m),u)
;;
;; A&S 16.24.5 gives
;;   asin(-sqrt(m)*jacobi_cd(u,m))/sqrt(m*m_1), where m + m_1 = 1
;;  but this does not pass some simple tests.
;;
;; functions.wolfram.com 09.35.21.001.01 gives
;;  -asin(sqrt(m)*jacobi_cd(u,m))*sqrt(1-m*jacobi_cd(u,m)^2)*jacobi_dn(u,m)/((1-m)*sqrt(m))
;; and this does pass.
(defprop %jacobi_sd
  ((u m)
   ((mtimes simp) -1
    ((mexpt simp) ((mplus simp) 1 ((mtimes simp) -1 m)) -1)
    ((mexpt simp) m ((rat simp) -1 2))
    ((mexpt simp)
     ((mplus simp) 1
      ((mtimes simp) -1 m ((mexpt simp) ((%jacobi_cd simp) u m) 2)))
     ((rat simp) 1 2))
    ((%jacobi_dn simp) u m)
    ((%asin simp)
     ((mtimes simp) ((mexpt simp) m ((rat simp) 1 2))
      ((%jacobi_cd simp) u m)))) 
   nil)
  integral)

;; integrate(jacobi_nd(u,m),u)
;; 
;;  A&S 16.24.6 gives
;;    acos(jacobi_cd(u,m))/sqrt(m_1), where m + m_1 = 1
;;  but this does not pass some simple tests.
;;
;; functions.wolfram.com 09.32.21.0001.01 gives
;;  sqrt(1-jacobi_cd(u,m)^2)*acos(jacobi_cd(u,m))/((1-m)*jacobi_sd(u,m))
;; and this does pass.
(defprop %jacobi_nd
  ((u m)
   ((mtimes simp) ((mexpt simp) ((mplus simp) 1 ((mtimes simp) -1 m)) -1)
    ((mexpt simp)
     ((mplus simp) 1
      ((mtimes simp) -1 ((mexpt simp) ((%jacobi_cd simp) u m) 2)))
     ((rat simp) 1 2))
    ((mexpt simp) ((%jacobi_sd simp) u m) -1)
    ((%acos simp) ((%jacobi_cd simp) u m))) 
   nil)
  integral)

;; A&S 16.24.7: integrate(jacobi_dc(u,m),u) = log(jacobi_nc(u,m)+jacobi_sc(u,m))
(defprop %jacobi_dc
  ((u m)
   ((%log simp) ((mplus simp) ((%jacobi_nc simp) u m) ((%jacobi_sc simp) u m))) 
  nil)
  integral)

;; A&S 16.24.8: integrate(jacobi_nc(u,m),u) 
;;              = log(jacobi_dc(u,m)+sqrt(m_1)*jacobi_sc(u,m))/sqrt(m_1), where m + m_1 = 1
(defprop %jacobi_nc
  ((u m)
   ((mtimes simp)
    ((mexpt simp) ((mplus simp) 1 ((mtimes simp) -1 m))
     ((rat simp) -1 2))
    ((%log simp)
     ((mplus simp) ((%jacobi_dc simp) u m)
      ((mtimes simp)
       ((mexpt simp) ((mplus simp) 1 ((mtimes simp) -1 m))
	((rat simp) 1 2))
       ((%jacobi_sc simp) u m))))) 
   nil)
  integral)

;; A&S 16.24.9: integrate(jacobi_sc(u,m),u) 
;;              = log(jacobi_dc(u,m)+sqrt(m_1)*jacobi_nc(u,m))/sqrt(m_1), where m + m_1 = 1
(defprop %jacobi_sc
  ((u m)
   ((mtimes simp)
    ((mexpt simp) ((mplus simp) 1 ((mtimes simp) -1 m))
     ((rat simp) -1 2))
    ((%log simp)
     ((mplus simp) ((%jacobi_dc simp) u m)
      ((mtimes simp)
       ((mexpt simp) ((mplus simp) 1 ((mtimes simp) -1 m))
	((rat simp) 1 2))
       ((%jacobi_nc simp) u m))))) 
   nil)
  integral)

;; A&S 16.24.10: integrate(jacobi_ns(u,m),u) 
;;               = log(jacobi_ds(u,m)-jacobi_cs(u,m))
(defprop %jacobi_ns
  ((u m)
   ((%log simp)
    ((mplus simp) ((mtimes simp) -1 ((%jacobi_cs simp) u m))
     ((%jacobi_ds simp) u m)))
   nil)
  integral)

;; integrate(jacobi_ds(u,m),u)
;;
;;  A&S 16.24.11 gives
;;   log(jacobi_ds(u,m)-jacobi_cs(u,m))
;; but this does not pass some simple tests.
;;
;; functions.wolfram.com 09.30.21.0001.01 gives
;;   log((1-jacobi_cn(u,m))/jacobi_sn(u,m))
;; 
(defprop %jacobi_ds
  ((u m)
   ((%log simp)
    ((mtimes simp)
     ((mplus simp) 1 ((mtimes simp) -1 ((%jacobi_cn simp) u m)))
     ((mexpt simp) ((%jacobi_sn simp) u m) -1)))
   nil)
  integral)

;; A&S 16.24.12: integrate(jacobi_cs(u,m),u) = log(jacobi_ns(u,m)-jacobi_ds(u,m))
(defprop %jacobi_cs
  ((u m)
   ((%log simp)
    ((mplus simp) ((mtimes simp) -1 ((%jacobi_ds simp) u m))
     ((%jacobi_ns simp) u m)))
   nil)
  integral)

;; functions.wolfram.com 09.48.21.0001.01
;; integrate(inverse_jacobi_sn(u,m),u) =
;;   inverse_jacobi_sn(u,m)*u
;;   - log(         jacobi_dn(inverse_jacobi_sn(u,m),m) 
;;         -sqrt(m)*jacobi_cn(inverse_jacobi_sn(u,m),m)) / sqrt(m)
(defprop %inverse_jacobi_sn
  ((u m)
   ((mplus simp) ((mtimes simp) u ((%inverse_jacobi_sn simp) u m))
    ((mtimes simp) -1 ((mexpt simp) m ((rat simp) -1 2))
     ((%log simp)
      ((mplus simp)
       ((mtimes simp) -1 ((mexpt simp) m ((rat simp) 1 2))
	((%jacobi_cn simp) ((%inverse_jacobi_sn simp) u m) m))
       ((%jacobi_dn simp) ((%inverse_jacobi_sn simp) u m) m)))))
   nil)
  integral)

;; functions.wolfram.com 09.38.21.0001.01
;; integrate(inverse_jacobi_cn(u,m),u) =
;;   u*inverse_jacobi_cn(u,m)
;;    -%i*log(%i*jacobi_dn(inverse_jacobi_cn(u,m),m)/sqrt(m)
;;              -jacobi_sn(inverse_jacobi_cn(u,m),m))
;;      /sqrt(m)
(defprop %inverse_jacobi_cn
  ((u m)
   ((mplus simp) ((mtimes simp) u ((%inverse_jacobi_cn simp) u m))
    ((mtimes simp) -1 $%i ((mexpt simp) m ((rat simp) -1 2))
     ((%log simp)
      ((mplus simp)
       ((mtimes simp) $%i ((mexpt simp) m ((rat simp) -1 2))
	((%jacobi_dn simp) ((%inverse_jacobi_cn simp) u m) m))
       ((mtimes simp) -1
	((%jacobi_sn simp) ((%inverse_jacobi_cn simp) u m) m))))))
   nil)
  integral)

;; functions.wolfram.com 09.41.21.0001.01
;; integrate(inverse_jacobi_dn(u,m),u) =
;;   u*inverse_jacobi_dn(u,m)
;;   - %i*log(%i*jacobi_cn(inverse_jacobi_dn(u,m),m)
;;              +jacobi_sn(inverse_jacobi_dn(u,m),m))
(defprop %inverse_jacobi_dn
  ((u m)
   ((mplus simp) ((mtimes simp) u ((%inverse_jacobi_dn simp) u m))
    ((mtimes simp) -1 $%i
     ((%log simp)
      ((mplus simp)
       ((mtimes simp) $%i
	((%jacobi_cn simp) ((%inverse_jacobi_dn simp) u m) m))
       ((%jacobi_sn simp) ((%inverse_jacobi_dn simp) u m) m))))) 
  nil)
  integral)


;; Real and imaginary part for Jacobi elliptic functions.
(defprop %jacobi_sn risplit-sn-cn-dn risplit-function)
(defprop %jacobi_cn risplit-sn-cn-dn risplit-function)
(defprop %jacobi_dn risplit-sn-cn-dn risplit-function)

(defun risplit-sn-cn-dn (expr)
  (let* ((arg (second expr))
	 (param (third expr)))
    ;; We only split on the argument, not the order
    (destructuring-bind (arg-r . arg-i)
	(risplit arg)
      (cond ((=0 arg-i)
	     ;; Pure real
	     (cons (take (first expr) arg-r param)
		   0))
	    (t
	     (let* ((s (ftake '%jacobi_sn arg-r param))
		    (c (ftake '%jacobi_cn arg-r param))
		    (d (ftake '%jacobi_dn arg-r param))
		    (s1 (ftake '%jacobi_sn arg-i (sub 1 param)))
		    (c1 (ftake '%jacobi_cn arg-i (sub 1 param)))
		    (d1 (ftake '%jacobi_dn arg-i (sub 1 param)))
		    (den (add (mul c1 c1)
			      (mul param
				   (mul (mul s s)
					(mul s1 s1))))))
	       ;; Let s = jacobi_sn(x,m)
	       ;;     c = jacobi_cn(x,m)
	       ;;     d = jacobi_dn(x,m)
	       ;;     s1 = jacobi_sn(y,1-m)
	       ;;     c1 = jacobi_cn(y,1-m)
	       ;;     d1 = jacobi_dn(y,1-m)
	       (case (caar expr)
		 (%jacobi_sn
		  ;; A&S 16.21.1
		  ;; jacobi_sn(x+%i*y,m) =
		  ;;
		  ;;  s*d1 + %i*c*d*s1*c1
		  ;;  -------------------
		  ;;    c1^2+m*s^2*s1^2
		  ;;
		  (cons (div (mul s d1) den)
			(div (mul c (mul d (mul s1 c1)))
			     den)))
		 (%jacobi_cn
		  ;; A&S 16.21.2
		  ;;
		  ;; cn(x+%i_y, m) =
		  ;;
		  ;;  c*c1 - %i*s*d*s1*d1
		  ;;  -------------------
		  ;;    c1^2+m*s^2*s1^2
		  (cons (div (mul c c1) den)
			(div (mul -1
				  (mul s (mul d (mul s1 d1))))
			     den)))
		 (%jacobi_dn
		  ;; A&S 16.21.3
		  ;;
		  ;; dn(x+%i_y, m) =
		  ;;
		  ;;  d*c1*d1 - %i*m*s*c*s1
		  ;;  ---------------------
		  ;;    c1^2+m*s^2*s1^2
		  (cons (div (mul d (mul c1 d1))
			     den)
			(div (mul -1 (mul param (mul s (mul c s1))))
			     den))))))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Jacobi amplitude function.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-simplifier jacobi_am (u m)
  (let (args)
    (cond
      ((zerop1 u)
       ;; am(0,m) = 0
       0)
      ((zerop1 m)
       ;; See https://dlmf.nist.gov/22.16.E4
       ;;
       ;; am(u,0) = u
       u)
      ((eql m 1)
       ;; See https://dlmf.nist.gov/22.16.E5.  This is equivalent to
       ;; the Gudermannian function.
       ;;
       ;; am(u,1) = 2*atan(exp(u))-%pi/2
       (sub (mul 2 (ftake '%atan (ftake '%exp u)))
            (div '$%pi 2)))
      ((float-numerical-eval-p u m)
       (to (bigfloat::bf-jacobi-am ($float u)
                                   ($float m)
                                   double-float-epsilon)))
      ((setf args (complex-float-numerical-eval-p u m))
       (destructuring-bind (u m)
           args
         (to (bigfloat::bf-jacobi-am (bigfloat:to ($float u))
                                     (bigfloat:to ($float m))
                                     double-float-epsilon))))
      ((bigfloat-numerical-eval-p u m)
       (to (bigfloat::bf-jacobi-am (bigfloat:to ($bfloat u))
                                   (bigfloat:to ($bfloat m))
                                   (expt 2 (- fpprec)))))
      ((setf args (complex-bigfloat-numerical-eval-p u m))
       (destructuring-bind (u m)
           args
         (to (bigfloat::bf-jacobi-am (bigfloat:to ($bfloat u))
                                     (bigfloat:to ($bfloat m))
                                     (expt 2 (- fpprec))))))
      (t
       ;; Nothing to do
       (give-up)))))

;; Derivative of jacobi_am wrt z and m.
(defgrad %jacobi_am ($z $m)
  ;; WRT z.  From  http://functions.wolfram.com/09.24.20.0001.01
  ;; jacobi_dn(z,m)
  #$$ jacobi_dn(z,m)$
  ;; WRT m.  From http://functions.wolfram.com/09.24.20.0003.01.
  ;; There are 5 different formulas listed; we chose the first,
  ;; arbitrarily.
  ;;
  ;; (((m-1)*z+elliptic_e(jacobi_am(z,m),m))*jacobi_dn(z,m)
  ;;   - m*jacobi_cn(z,m)*jacobi_sn(z,m))/(2*m*(m-1))
  #$$ (jacobi_dn(z,m)*(elliptic_e(jacobi_am(z,m),m)+(m-1)*z)
 -m*jacobi_cn(z,m)*jacobi_sn(z,m))
 /(2*(m-1)*m)$
)


(in-package #:bigfloat)

;; Jacobi theta functions with nome q, |q| < 1, equivalent to DLMF
;; 20.2.1-20.2.4, with q^(1/4) factored out of theta1 and theta2.
;; q^(1/4) is the principal value.  Equivalently, q = exp(%i*%pi*tau)
;; with
;;
;;   tau = -%i*log(q)/%pi
;;
;; using the principal log, so that -1 < Re(tau) <= 1, Im(tau) > 0 and
;; q^(1/4) = exp(%i*%pi*tau/4).
;;
;; The series converge slowly when |q| is near 1, and the terms can be
;; large when |Im(z)| is large.  So (z, tau) is first reduced using
;; the modular transformations
;;
;;   tau -> tau + 1 (DLMF 20.7.26-20.7.29):
;;     theta1(z|tau+1) = exp(%i*%pi/4)*theta1(z|tau)
;;     theta2(z|tau+1) = exp(%i*%pi/4)*theta2(z|tau)
;;     theta3(z|tau+1) = theta4(z|tau)
;;     theta4(z|tau+1) = theta3(z|tau)
;;
;;   tau -> tau' = -1/tau (DLMF 20.7.30-20.7.33):
;;     theta1(z|tau) = -%i*A*theta1(z*tau'|tau')
;;     theta2(z|tau) = A*theta4(z*tau'|tau')
;;     theta3(z|tau) = A*theta3(z*tau'|tau')
;;     theta4(z|tau) = A*theta2(z*tau'|tau')
;;   where A = (-%i*tau)^(-1/2)*exp(%i*tau'*z^2/%pi)
;;
;; until |Re(tau)| <= 1/2 and |tau| >= 1, so that |q| <=
;; exp(-%pi*sqrt(3)/2) < 0.066.  Before each transformation, z is
;; reduced to |Re(z)| <= %pi/2 and |Im(z)| <= %pi*Im(tau)/2 using the
;; quasi-periodicity (DLMF 20.2.6-20.2.9):
;;
;;   theta_j(z + n*%pi|tau) = (-1)^n*theta_j(z|tau), j = 1, 2
;;   theta_j(z + n*%pi|tau) = theta_j(z|tau), j = 3, 4
;;   theta_j(z + n*%pi*tau|tau) = s^n*q^(-n^2)*exp(-2*%i*n*z)*theta_j(z|tau)
;;
;; where s = -1 for j = 1, 4 and s = 1 for j = 2, 3.  The factors
;; from the transformations are accumulated as a power of
;; exp(%i*%pi/4), kept exactly, and the log of the remaining factor.

;; The terms of each series are summed until they are negligible
;; compared to the first term for theta1 and theta2, and to the n = 1
;; term for theta3 and theta4.

;; 2*q^(1/4)*sum((-1)^n*q^(n*(n+1))*sin((2*n+1)*z), n, 0, inf)
;;
;; With y = Im(z), |sin((2*n+1)*z)| <= cosh((2*n+1)*y), so
;; |sin((2*n+1)*z)| is at most about exp(2*n*|y|) times |sin(z)|.  The
;; sum stops when (2*n+1)*|q|^(n*(n+1))*exp(2*n*|y|) <= eps.  The
;; factor 2*n+1 covers small z, where sin((2*n+1)*z)/sin(z) is about
;; 2*n+1.  ey2 = exp(2*|y|) and ey = exp(2*n*|y|).
(defun bf-jacobi-theta1-series (z q)
  (let ((eps (epsilon (abs q)))
	(q2 (* q q))
	(ey2 (exp (* 2 (abs (imagpart z)))))
	(sum (sin z))
	(qn 1)
	(qn2 1)
	(ey 1)
	(s 1))
    (loop for n from 1
	  do
	     (setf qn2 (* qn2 q2)
		   qn (* qn qn2)
		   ey (* ey ey2)
		   s (- s))
	     (when (<= (* (+ n n 1) (abs qn) ey) eps)
	       (return))
	     (setf sum (+ sum (* s qn (sin (* (+ n n 1) z))))))
    (* 2 (exp (/ (log q) 4)) sum)))

;; 2*q^(1/4)*sum(q^(n*(n+1))*cos((2*n+1)*z), n, 0, inf)
;;
;; With y = Im(z), |cos((2*n+1)*z)| <= cosh((2*n+1)*y), so
;; |cos((2*n+1)*z)| is at most about exp(2*n*|y|) times |cos(z)|.  The
;; sum stops when (2*n+1)*|q|^(n*(n+1))*exp(2*n*|y|) <= eps.  The
;; factor 2*n+1 covers z near %pi/2, where |cos((2*n+1)*z)/cos(z)| is
;; about 2*n+1.  ey2 = exp(2*|y|) and ey = exp(2*n*|y|).
(defun bf-jacobi-theta2-series (z q)
  (let ((eps (epsilon (abs q)))
	(q2 (* q q))
	(ey2 (exp (* 2 (abs (imagpart z)))))
	(sum (cos z))
	(qn 1)
	(qn2 1)
	(ey 1))
    (loop for n from 1
	  do
	     (setf qn2 (* qn2 q2)
		   qn (* qn qn2)
		   ey (* ey ey2))
	     (when (<= (* (+ n n 1) (abs qn) ey) eps)
	       (return))
	     (setf sum (+ sum (* qn (cos (* (+ n n 1) z))))))
    (* 2 (exp (/ (log q) 4)) sum)))

;; 1 + 2*sum(q^(n^2)*cos(2*n*z), n, 1, inf)
;;
;; With y = Im(z), |cos(2*n*z)| <= cosh(2*n*y) <= exp(2*n*|y|).  The
;; sum stops when |q|^(n^2)*exp(2*n*|y|) <= eps*|q|*exp(2*|y|), that
;; is, when the term is negligible compared to the n = 1 term, not the
;; leading 1.  Otherwise, for tiny q, the n = 1 term would be dropped,
;; although it can be all of the imaginary part.  ey2 = exp(2*|y|) and
;; ey = exp(2*n*|y|).
(defun bf-jacobi-theta3-series (z q)
  (let ((eps (epsilon (abs q)))
	(q2 (* q q))
	(ey2 (exp (* 2 (abs (imagpart z)))))
	(sum 0)
	(qn 1)
	(qn2 (/ q))
	(ey 1))
    (loop for n from 1
	  do
	     (setf qn2 (* qn2 q2)
		   qn (* qn qn2)
		   ey (* ey ey2))
	     (when (<= (* (abs qn) ey) (* eps (abs q) ey2))
	       (return))
	     (setf sum (+ sum (* qn (cos (* 2 n z))))))
    (+ 1 (* 2 sum))))

;; 1 + 2*sum((-1)^n*q^(n^2)*cos(2*n*z), n, 1, inf)
;;
;; With y = Im(z), |cos(2*n*z)| <= cosh(2*n*y) <= exp(2*n*|y|).  The
;; sum stops when |q|^(n^2)*exp(2*n*|y|) <= eps*|q|*exp(2*|y|), that
;; is, when the term is negligible compared to the n = 1 term, not the
;; leading 1.  Otherwise, for tiny q, the n = 1 term would be dropped,
;; although it can be all of the imaginary part.  ey2 = exp(2*|y|) and
;; ey = exp(2*n*|y|).
(defun bf-jacobi-theta4-series (z q)
  (let ((eps (epsilon (abs q)))
	(q2 (* q q))
	(ey2 (exp (* 2 (abs (imagpart z)))))
	(sum 0)
	(qn 1)
	(qn2 (/ q))
	(ey 1)
	(s 1))
    (loop for n from 1
	  do
	     (setf qn2 (* qn2 q2)
		   qn (* qn qn2)
		   ey (* ey ey2)
		   s (- s))
	     (when (<= (* (abs qn) ey) (* eps (abs q) ey2))
	       (return))
	     (setf sum (+ sum (* s qn (cos (* 2 n z))))))
    (+ 1 (* 2 sum))))

;; exp(%i*%pi*k/4), with the precision of the real float X.
(defun bf-jacobi-theta-root-of-unity (k x)
  (let ((r (sqrt (/ (float 1 x) 2))))
    (ecase (mod k 8)
      (0 1)
      (1 (complex r r))
      (2 (complex 0 1))
      (3 (complex (- r) r))
      (4 -1)
      (5 (complex (- r) (- r)))
      (6 (complex 0 -1))
      (7 (complex r (- r))))))

;; %i*w
(defun bf-jacobi-theta-mul-i (w)
  (complex (- (imagpart w)) (realpart w)))

;; theta_j(z,q) for j = 1, 2, 3, 4 and 0 < |q| < 1, computed with the
;; current precision.
;;
;; When |q| is near 1, reduce it using the modular transformation,
;; where q = exp(%i*%pi*tau):
;;
;;   tau -> tau + 1 (DLMF 20.7.26-20.7.29):
;;     theta1(z|tau+1) = exp(%i*%pi/4)*theta1(z|tau)
;;     theta2(z|tau+1) = exp(%i*%pi/4)*theta2(z|tau)
;;     theta3(z|tau+1) = theta4(z|tau)
;;     theta4(z|tau+1) = theta3(z|tau)
;;
;;   tau -> tau' = -1/tau (DLMF 20.7.30-20.7.33):
;;     theta1(z|tau) = -%i*A*theta1(z*tau'|tau')
;;     theta2(z|tau) = A*theta4(z*tau'|tau')
;;     theta3(z|tau) = A*theta3(z*tau'|tau')
;;     theta4(z|tau) = A*theta2(z*tau'|tau')
;;   where A = (-%i*tau)^(-1/2)*exp(%i*tau'*z^2/%pi)
;;
;; Also use the quasi-periodicity of the theta functions:
;;
;;   theta1(z+(m+n*tau)*%pi|tau) = (-1)^(m+n)*q^(-n^2)*exp(-2*%i*n*z)
;;                                   * theta1(z|tau)
;;   theta2(z+(m+n*tau)*%pi|tau) = (-1)^m*q^(-n^2)*exp(-2*%i*n*z)
;;                                   * theta2(z|tau)
;;   theta3(z+(m+n*tau)*%pi|tau) = q^(-n^2)*exp(-2*%i*n*z)
;;                                   * theta3(z|tau)
;;   theta4(z+(m+n*tau)*%pi|tau) = (-1)^n*q^(-n^2)*exp(-2*%i*n*z)
;;                                   * theta4(z|tau)
;;
;; With tau = -%i*log(q)/%pi, so that q = exp(%i*%pi*tau), each pass
;; of the loop:
;;
;;   1. shifts tau by an integer k, tau -> tau - k, so that
;;      |Re(tau)| <= 1/2 (DLMF 20.7.26-20.7.29);
;;   2. reduces z by a multiple of %pi*tau, so that
;;      |Im(z)| <= %pi*Im(tau)/2, using the quasi-periodicity in
;;      %pi*tau (DLMF 20.2.8-20.2.9).  When Re(tau) is not 0, this
;;      also changes Re(z);
;;   3. reduces z by a multiple of %pi, so that |Re(z)| <= %pi/2, using
;;      the periodicity in %pi (DLMF 20.2.6-20.2.7);
;;   4. stops if |tau| >= 1, and otherwise applies tau -> -1/tau,
;;      z -> -z/tau (Jacobi's imaginary transformation, DLMF
;;      20.7.30-20.7.33).
;;
;; The reduction of z is important because:
;;
;;   1. The series terms are about |q|^(n^2)*exp(2*n*|Im z|).  By
;;      reducing Im z, the terms stay smaller.  Without this, the
;;      terms in the series grow before converging to 0.  This makes
;;      the terms bounded by about |q|^(n^2-n).
;;   2. Without reduction, the sum has terms far larger than the
;;      final result.  This causes unwanted extra round-off.
;;   3. The inversion tau -> -1/tau maps z to -z/tau.  This can make
;;      the new z have a large imaginary part.  Thus, reduce to bring
;;      it back.
;;
;; When it stops, tau is in the fundamental domain, so Im(tau) >=
;; sqrt(3)/2 and |q| <= exp(-%pi*sqrt(3)/2) < 0.066, and the series at
;; the reduced z and q converges quickly.  Steps 1 and 4 can change
;; which theta function is computed, and each step multiplies the
;; result by a known factor, which is kept in EIGHTHS and LOGFAC (see
;; below).
(defun bf-jacobi-theta-reduced (j z q)
  (let* ((one (float 1 (realpart (+ z q))))
	 (bfpi (%pi one))
	 (log-q (log q))
         ;; tau = -%i/%pi*log(q)
	 (tau (complex (/ (imagpart log-q) bfpi)
		       (- (/ (realpart log-q) bfpi))))
	 (eighths 0)
	 (logfac 0))
    ;; Throughout the loop, the original theta_j(z|tau) equals
    ;;
    ;;   exp(%i*%pi*eighths/4)*exp(logfac)*theta_j(z|tau)
    ;;
    ;; with the current j, z, and tau.  EIGHTHS collects the factors
    ;; that are powers of exp(%i*%pi/4), so they can be applied exactly,
    ;; and LOGFAC the log of the rest.  Each pass shifts tau, reduces z,
    ;; and inverts tau if |tau| < 1.  The inversion increases Im(tau)
    ;; by the factor 1/|tau|^2 > 1, so the loop ends with tau in the
    ;; fundamental domain, |Re(tau)| <= 1/2 and |tau| >= 1.
    (loop
      ;; Make |Re(tau)| <= 1/2, using tau -> tau + k:
      ;;
      ;;   theta_j(z|tau+k) = exp(%i*%pi*k/4)*theta_j(z|tau), j = 1, 2
      ;;
      ;; and theta3 and theta4 are swapped (j -> 7 - j) when k is odd.
      (let ((k (round (realpart tau))))
	(unless (zerop k)
	  (setf tau (- tau k))
	  (if (<= j 2)
	      (incf eighths k)
	      (when (oddp k)
		(setf j (- 7 j))))))
      ;; Make |Im(z)| <= %pi*Im(tau)/2, using z -> z - n*%pi*tau:
      ;;
      ;;   theta_j(z + n*%pi*tau|tau) = s^n*q^(-n^2)*exp(-2*%i*n*z)*theta_j(z|tau)
      ;;
      ;; with s = -1 for theta1 and theta4 and s = 1 otherwise.  s^n
      ;; goes into EIGHTHS, and the log of the rest,
      ;; -%i*n*(n*%pi*tau + 2*z) with the new z, into LOGFAC.
      (let ((n (round (imagpart z)
                      (* bfpi (imagpart tau)))))
	(unless (zerop n)
	  (setf z (- z
                     (* n bfpi tau)))
	  (when (and (oddp n)
                     (or (= j 1)
                         (= j 4)))
	    (incf eighths 4))
	  (setf logfac
		(- logfac
		   (* n (bf-jacobi-theta-mul-i
			 (+ (* n bfpi tau)
                            (* 2 z))))))))
      ;; Make |Re(z)| <= %pi/2, using z -> z - n*%pi.  theta1 and
      ;; theta2 change sign when n is odd; theta3 and theta4 are
      ;; unchanged.
      (let ((n (round (realpart z) bfpi)))
	(unless (zerop n)
	  (setf z (- z (* n bfpi)))
	  (when (and (oddp n)
                     (<= j 2))
	    (incf eighths 4))))
      (when (>= (abs tau) 1)
	(return))
      ;; Apply tau -> tau1 = -1/tau:
      ;;
      ;;   theta_j(z|tau) = c_j*A*theta_j'(z*tau1|tau1)
      ;;   A = (-%i*tau)^(-1/2)*exp(%i*tau1*z^2/%pi)
      ;;
      ;; with j' = 1, 4, 3, 2 for j = 1, 2, 3, 4, and c_1 = -%i =
      ;; exp(-2*%i*%pi/4), c_j = 1 otherwise.  log(A) goes into LOGFAC.
      (let ((tau1 (/ -1 tau)))
	(setf logfac
	      (+ logfac
		 (* -1/2 (log (complex (imagpart tau)
                                       (- (realpart tau)))))
		 (/ (bf-jacobi-theta-mul-i (* tau1 z z))
                    bfpi)))
	(when (= j 1)
	  (decf eighths 2))
	(setf j (ecase j
                  (1 1)
                  (2 4)
                  (3 3)
                  (4 2)))
	(setf z (* z tau1)
	      tau tau1)))
    ;; |Re(tau)| <= 1/2 here, so |arg(q)| <= %pi/2 and the principal
    ;; q^(1/4) used in the series is exp(%i*%pi*tau/4).
    (let ((q (exp (bf-jacobi-theta-mul-i (* bfpi tau)))))
      (* (bf-jacobi-theta-root-of-unity eighths one)
	 (if (zerop logfac) 1 (exp logfac))
	 (ecase j
	   (1 (bf-jacobi-theta1-series z q))
	   (2 (bf-jacobi-theta2-series z q))
	   (3 (bf-jacobi-theta3-series z q))
	   (4 (bf-jacobi-theta4-series z q)))))))

;; Near a zero of theta_j, the result is much smaller than the terms
;; that sum to it, so more bits are needed.  The zeros are known from
;; the infinite products (DLMF 20.5.1-20.5.4): with z/%pi = x + y*tau,
;; they are at integer x and y for theta1, with x shifted by 1/2 for
;; theta2, x and y shifted by 1/2 for theta3, and y shifted by 1/2 for
;; theta4.  DELTA, the larger of the distances of x and y from the
;; nearest zero, measures how close z is.  Measuring it in x and y,
;; rather than in z, makes it independent of Im(tau): the reduction
;; maps (x, y) by an integer matrix, so a small DELTA stays small.
;; About log2(1/DELTA) extra bits are needed.

;; DELTA and |x| + |y|, computed with the precision of Z and Q.
(defun bf-jacobi-theta-zero-delta (j z q)
  (let* ((bfpi (%pi (realpart z)))
	 (log-q (log q))
	 (re-tau (/ (imagpart log-q) bfpi))
	 (im-tau (- (/ (realpart log-q) bfpi)))
	 (y (/ (imagpart z) (* bfpi im-tau)))
	 (x (- (/ (realpart z) bfpi) (* y re-tau)))
	 (dx (- x (if (member j '(2 3)) 1/2 0)))
	 (dy (- y (if (member j '(3 4)) 1/2 0))))
    (values (max (abs (- dx (round dx)))
		 (abs (- dy (round dy))))
	    (+ (abs x) (abs y)))))

;; The number of extra bits needed near a zero.  DELTA is first
;; computed in double float, and that is used if it cannot be wrong:
;; DELTA > 2^-20, 1 - |q| > 2^-20, so that log(q) has no significant
;; error, and |x| + |y| < 2^20.  Otherwise it is computed with PREC +
;; EXTRA bits, and again with twice as many bits while it is not
;; resolved, up to 4*PREC + EXTRA.
(defun bf-jacobi-theta-zero-bits (j z q prec extra)
  (flet ((bits (delta)
	   (max 0 (- (integer-length (floor (/ delta))) 4))))
    (let ((zd (cl:complex (float (realpart z) 1d0) (float (imagpart z) 1d0)))
	  (qd (cl:complex (float (realpart q) 1d0) (float (imagpart q) 1d0)))
	  (small (cl:scale-float 1d0 -20)))
      (when (< (abs qd) (- 1 small))
	(multiple-value-bind (delta size)
	    (bf-jacobi-theta-zero-delta j zd qd)
	  (when (and (> delta small) (< size (/ small)))
	    (return-from bf-jacobi-theta-zero-bits (bits delta))))))
    (let ((nbits (+ prec extra))
	  (cap (+ (* 4 prec) extra)))
      (loop
	(maxima::bind-fpprec (ceiling (* nbits 30103) 100000)
	  (let* ((zb (bigfloat z))
		 (delta (bf-jacobi-theta-zero-delta j zb (bigfloat q))))
	    (cond ((and (not (zerop delta))
			(> delta (scale-float (float 1 (realpart zb))
					      (- 12 nbits))))
		   (return (bits delta)))
		  ((>= nbits cap)
		   (return (- cap prec extra)))
		  (t
		   (setf nbits (min cap (* 2 nbits)))))))))))

;; theta_j(z,q) for j = 1, 2, 3, 4 and |q| < 1.
;;
;; The reduction of z and the factors from the transformations lose
;; accuracy when |z| is large or when Im(tau) is large or small.  The
;; quantity |z|^2/Im(tau) is unchanged by tau -> -1/tau, z -> z*tau',
;; so the computation is done in bigfloat with enough extra bits to
;; cover the loss, and the result rounded to the precision of the
;; arguments.  This is done for double-float arguments too, since the
;; reduced z and tau can lie outside the double-float range.
(defun bf-jacobi-theta (j z q)
  (let ((one (float 1 (realpart (+ z q)))))
    (cond
      ((zerop q)
       (if (<= j 2)
           (* 0 one)
           one))
      ((and (= j 1) (zerop z))
       (* 0 one))
      (t
       (let* ((absz (abs z))
	      (imtau (/ (- (log (abs q)))
                        (%pi one)))
	      (extra (+ 16
			(integer-length
			 (ceiling (+ 1 absz
                                     (/ (* absz absz)
                                               imtau)
				     imtau
                                     (/ imtau))))))
	      ;; Add the bits needed near a zero.
	      (extra (+ extra
			(bf-jacobi-theta-zero-bits
			 j z q
			 (if (typep one 'bigfloat)
			     maxima::fpprec
			     (float-digits one))
			 extra)))
	      (real-result-p (and (realp z) (realp q)
				  (or (plusp q)
                                      (>= j 3))))
	      (result
		(if (or (typep z '(or bigfloat complex-bigfloat))
			(typep q '(or bigfloat complex-bigfloat)))
		    (with-extra-precision (extra (z q))
		      (bf-jacobi-theta-reduced j z q))
		    (maxima::bind-fpprec
			(ceiling (* (+ (float-digits one) extra)
                                    30103)
                                 100000)
		      (let ((r (bf-jacobi-theta-reduced j
                                                        (bigfloat z)
							(bigfloat q))))
			(if (complexp r)
			    (cl:complex (float (realpart r) one)
					(float (imagpart r) one))
			    (float r one)))))))
	 (if real-result-p
	     (realpart result)
	     result))))))

(in-package :maxima)

;; If Z and Q are numbers (float, bigfloat, or complex), evaluate
;; jacobi_theta(N, Z, Q) numerically.  Otherwise return NIL.
(defun jacobi-theta-numerical-eval (n z q)
  (let ((args (cond ((float-numerical-eval-p z q)
		     (list ($float z) ($float q)))
		    ((complex-float-numerical-eval-p z q)
		     (list ($float z) ($float q)))
		    ((or (bigfloat-numerical-eval-p z q)
			 (complex-bigfloat-numerical-eval-p z q))
		     (list ($bfloat z) ($bfloat q))))))
    (when args
      (destructuring-bind (z q)
	  (mapcar #'bigfloat:to args)
	(when (bigfloat:>= (bigfloat:abs q) 1)
	  (merror (intl:gettext "jacobi_theta: |q| must be less than 1; found ~M")
		  (to q)))
	(to (bigfloat::bf-jacobi-theta n z q))))))

(def-simplifier jacobi_theta (n z q)
  (cond
    ((not (mnump n))
     (give-up))
    (t
     (let ((j ($rationalize n))
           result)
       (cond
         ((not (member j '(1 2 3 4)))
	  (merror (intl:gettext "jacobi_theta: index must be 1, 2, 3, or 4; found ~M")
		  n))
         ((setf result (jacobi-theta-numerical-eval j z q))
          result)
         ((zerop1 q)
          (if (<= j 2) 0 1))
         ((and (= j 1)
               (zerop1 z))
          0)
         ((and $trigsign (mminusp* z))
          (if (= j 1)
	      (neg (ftake* '%jacobi_theta j (neg z) q))
	      (ftake* '%jacobi_theta j (neg z) q)))
         (t
          ;; If we get here, (integral) float values for n are
          ;; converted to the integer value.  This parameter is an
          ;; integer index representing which Jacobi theta we want.
          (give-up :args (list j z q))))))))
