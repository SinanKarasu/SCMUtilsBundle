                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Extensions to Scheme numbers

;; [scmutils-lispkit] stripped MIT declare form

;;; Everybody wants to know about these.

(define zero 0)
(define one 1)
(define -one -1)
(define two 2)
(define three 3)

(define pi (* 4 (atan 1 1)))
(define -pi (- pi))
(define pi/6 (/ pi 6))
(define -pi/6 (- pi/6))
(define pi/4 (/ pi 4))
(define -pi/4 (- pi/4))
(define pi/3 (/ pi 3))
(define -pi/3 (- pi/3))
(define pi/2 (/ pi 2))
(define -pi/2 (- pi/2))
(define |2pi| (+ pi pi))
(define |-2pi| (- |2pi|))

(define :zero zero)
(define :one one)
(define :-one -one)
(define :two two)
(define :three three)

(define :pi pi)
(define :+pi pi)
(define :-pi -pi)
(define :pi/6 pi/6)
(define :+pi/6 pi/6)
(define :-pi/6 -pi/6)
(define :pi/4 pi/4)
(define :+pi/4 pi/4)
(define :-pi/4 -pi/4)
(define :pi/3 pi/3)
(define :+pi/3 pi/3)
(define :-pi/3 -pi/3)
(define :pi/2 pi/2)
(define :+pi/2 pi/2)
(define :-pi/2 -pi/2)
(define :2pi |2pi|)
(define :+2pi |2pi|)
(define :-2pi |-2pi|)


;;; *machine-epsilon* is the smallest number that when added to 1.0
;;;  gives a different number.

(define *machine-epsilon*
  (let loop ((e 1.0))
     (if (= 1.0 (+ e 1.0))
         (* 2 e)
         (loop (/ e 2)))))

;;; In 64-bit IEEE-754 floating point 
;;; *machine-epsilon* = 2.220446049250313e-16 = 2^(-52)


;;; (ulp x) is the distance to the next represented floating-point
;;;  number after x.

(define (ulp x)
 (let ((x (abs (exact->inexact x))))
   (- (* x (+ 1 *machine-epsilon*)) x)))

;;; (ulp 1.0) = *machine-epsilon*
;;; (ulp 2.0) = 2*(ulp 1.0)
;;; (ulp 3.0) = 4*(ulp 1.0)
;;; (ulp 4.0) = 4*(ulp 1.0)
;;; (ulp 5.0) = 4*(ulp 1.0)
;;; (ulp 6.0) = 8*(ulp 1.0)

;;; (ulpr x) is an alternate measure.

(define (ulpr x)
  (let ((x (exact->inexact x)))
    (abs (/ (* x *machine-epsilon*) 2))))

;;; (ulpr 1.0) = *machine-epsilon*/2


(define *sqrt-machine-epsilon* 
  (sqrt *machine-epsilon*))

(define :euler 0.57721566490153286)

(define :phi (/ (+ 1 (sqrt 5)) 2))

(define (exact-zero? x)
  (and (number? x) (exact? x) (= x 0)))

(define (exact-one? x)
  (and (number? x) (exact? x) (= x 1)))

(define :ln2 (log 2.0))
(define :ln10 (log 10.0))

(define (log10 x)
  (/ (log x) :ln10))

(define (log2 x)
  (/ (log x) :ln2))

(define (exp10 x)
  (expt 10 x))

(define (exp2 x)
  (expt 2 x))

(define :minlog -1000.0)

(define (safelog x)
  (if (and (real? x) (> x 0))
      (max (log x) :minlog)
      (error "Out of range -- SAFELOG" x)))

(define (principal-value cuthigh)
  (let ((cutlow (- cuthigh :+2pi)))
    (define (the-principal-value x)
      (if (and (<= cutlow x) (< x cuthigh))
	  x
	  (let ((y (- x (* :+2pi (floor (/ x :+2pi))))))
	    (if (< y cuthigh) 
		y
		(- y :+2pi)))))
    the-principal-value))


(define (principal-value-minus-pi-to-pi x)
  (if (or (<= x :-pi) (> x :+pi))
      (let ((y (- x (* :+2pi (floor (/ x :+2pi))))))
	(if (< y :+pi) 
	    y
	    (- y :+2pi)))
      x))

(define (principal-value-zero-to-2pi x)
  (if (or (< x 0.0) (>= x :+2pi))
      (- x (* :+2pi (floor (/ x :+2pi))))
      x))


(define principal-range (lambda (period) (lambda (index)
  (let ((t (- index (* period (floor (/ index period))))))
    (if (< t (/ period 2.))
        t
        (- t period))))))


(define (one? x) (= x 1))		; Exactness?

(define (square x) (* x x))
(define (cube x) (* x x x))

(define (negate x) (- x))
(define (invert x) (/ x))

(define (cot x)
  (/ 1 (tan x)))

(define (sec x)
  (/ 1 (cos x)))

(define (csc x)
  (/ 1 (sin x)))

(define (sinh x)
  (/ (- (exp x) (exp (- x))) 2))

(define (cosh x)
  (/ (+ (exp x) (exp (- x))) 2))

(define (tanh x)
  (/ (sinh x) (cosh x)))

(define (sech x)
  (/ 1 (cosh x)))

(define (csch x)
  (/ 1 (sinh x)))

(define (factorial n)
  (define (f n)
    (if (= n 0)
	1
	(* n (f (- n 1)))))
  (assert (and (exact-integer? n) (not (negative? n))))
  (f n))


(define (exact-quotient n d)
  (let ((qr (integer-divide n d)))
    (assert (= 0 (integer-divide-remainder qr)))
    (integer-divide-quotient qr)))


(define (binomial-coefficient n m)
  (assert (and (exact-integer? n) (exact-integer? m) (<= 0 m n)))
  (let ((d (- n m)))
    (let ((t (max m d)) (s (min m d)))
      (define (lp count prod)
	(if (= count t)
	    (exact-quotient prod (factorial s))
	    (lp (- count 1) (* count prod))))
      (lp n 1))))


(define (stirling-first-kind n k)
  (assert (and (int:<= 1 k) (int:<= k n)))
  (letrec ((lp
            (linear-memoize
             (lambda (n k)
	       (cond ((int:= n 0)
		      (if (int:= k 0) 1 0))
		     (else
		      (let ((np (int:- n 1)))
			(int:+ (lp np (int:- k 1))
			       (int:* np
				      (lp np k)))))))
             0)))
    (lp n k)))

  
                         
         

                         
         

                         
         

                         
         

                         
         

                         
          

                         
            
  

(define (stirling-second-kind n k)
  (assert (and (int:<= 1 k) (int:<= k n)))
  (letrec ((lp
            (linear-memoize
             (lambda (n k)
	       (cond ((int:= k 1) 1)
		     ((int:= n k) 1)
		     (else
		      (let ((np (int:- n 1)))
			(int:+ (* k (lp np k))
			       (lp np (int:- k 1)))))))
             0)))
    (lp n k)))

  
                          
          
  

;;; Zero testing is hard, because of floating-point roundoff.

(define-optionals* (~0? x (slack scmutils:default-object))
  (if (exact? x)
      (= x 0)
      (<= (magnitude x)
          (* (if (default-object? slack)
                 100
                 slack)
             *machine-epsilon*))))


(define (close-enuf? h1 h2 tolerance)
  (<= (magnitude (- h1 h2))
      (* .5 (max tolerance *machine-epsilon*)
	 (+ (magnitude h1) (magnitude h2) 2.0))))

  
                                               

                                                      
                                 
                                         
                             
                       
                           
                  
                  
                                          
              
  

  
                                       
                                       

                          
                           
                      
    
                                  


                                
                                 
                      
    
                                      
                                         

                                 
  

(define (sigma-KahanBabushkaNeumaier f low high)
  (let lp ((i low) (sum 0) (c 0))
    (if (fix:> i high)
	(+ sum c)
        (let ((fv (f i)))
          (let ((t (+ sum fv)))
            (lp (+ i 1)
                t
                (+ (if (>= (abs sum) (abs fv))
                       (+ (- sum t) fv)
                       (+ (- fv t) sum))
                   c)))))))


;;; I adopt skbn:

(define sigma sigma-KahanBabushkaNeumaier)
  
                                        
                                            
                                         
             

                         
                    
         
                                      
                          

                                
             
         
                                      
                          

                                         
                              

                                            
                                         
                          

                                            
                              
                                
                                 
                      
    
                                      
                                         
                   

                                               
                         

                                        
                              

  

  
                    

              
                                    
                    

                         
                         

                         
               
         
                                      
                         

                           
             
         
                                      
                         

                                    
                         
  

  
                         
                                                  
                                   
                        
      
                                        
                                           
                            
               
                                   
                                         
             
            
                                         
                  
                                    
             
                            
               
                                   
                                         
             
                                
                                  
                  
                                    
               
             
                     
                                                     
               
        

                        
                                  
                            
                                 
                                
                                    
            
  

;;; The following is arbitrary, but chosen to make Euclid's algorithm 
;;; for polynomials over the rationals (defined with pseudo-division)
;;; have only small fractions.

;; [scmutils-lispkit] stripped MIT self-access alias for make-rational
(define (gcd-rational p/q r/s)
  (gcd (numerator p/q) (numerator r/s)))


;;; Euclid's algorithm for Exact Complex Numbers
;;;   suggested by William Throwe, to allow simplification
;;;   of rational functions with complex coefficients.

(define (round-complex z)
  (make-rectangular (round (real-part z))
		    (round (imag-part z))))

(define (gcd-complex a b)
  (cond ((zero? a) b)
        ((zero? b) a)
        (else
         (let ((q (round-complex (/ a b))))
           (gcd-complex b (- a (* q b)))))))

(define (exact-complex? x)
  (and (number? x) (exact? x)))

(define (scheme-number-gcd x y)
  (cond ((or (inexact? x) (inexact? y)) 1)
	((and (exact-integer? x) (exact-integer? y))
	 (gcd x y))
	((and (exact-rational? x) (exact-rational? y))
	 (gcd-rational x y))
	((and (exact-complex? x) (exact-complex? y))
	 (gcd-complex x y))
	(else 1)))


(define *no-rationals-in-divide* #f)

(define (scheme-number-divide n d c)
  (if (and *no-rationals-in-divide*
	   (exact-integer? n)
	   (exact-integer? d))
      (let ((qr (integer-divide n d)))
	(c (integer-divide-quotient qr)
	   (integer-divide-remainder qr)))
      (c (/ n d) 0)))



(define (sgn x)
  (if (real? x)
      (if (negative? x) -1 +1)
      ;; This is a kludge, needed so that rational 
      ;; functions can be canonicalized, even if 
      ;; coefficients are complex.
      (if (negative? (real-part x)) -1 +1)))
  


;;; From Hamming, gives roots of quadratic without bad roundoff.
;;; a*x^2 + b*x + c = 0

(define quadratic (opt*-lambda (a b c two-roots (complex-roots scmutils:default-object) (double-root scmutils:default-object) (linear scmutils:default-object) (no-solution scmutils:default-object))
  (if (zero? a)
      (if (zero? b)
	  (if (default-object? no-solution)
	      (error "No solution -- QUADRATIC" a b c)
	      (no-solution a b c))
	  (if (default-object? linear)
	      (error "Not QUADRATIC" a b c)
	      (linear (/ (- c) b))))
      (let ((d (- (* b b) (* 4 a c))))
	(if (zero? d)
	    (let ((root (/ b (* -2 a))))
	      (if (default-object? double-root)
		  (two-roots root root)
		  (double-root root)))
	    (let ((q (* -1/2 (+ b (* (sgn b) (sqrt d))))))
	      (let ((r1 (/ q a)) (r2 (/ c q)))
		(if (or (> d 0)
			(default-object? complex-roots))
		    (two-roots r1 r2)
		    (complex-roots r1 r2)))))))))


;;; From Numerical Recipes... for real coefficients
;;; x^3 + a*x^2 + b*x + c = 0

(define (cubic a b c cont)
  (let ((q (/ (- (square a) (* 3 b)) 9))
	(r (/ (+ (* 2 (cube a)) (* -9 a b) (* 27 c)) 54)))
    (let ((aa
	   (* -1
	      (sgn r)
	      (expt (+ (abs r)
		       (sqrt (- (square r) (cube q))))
		    1/3))))
      (let ((bb (if (zero? aa) 0 (/ q aa))))
	(let ((u (+ aa bb))
	      (v (* -1/3 a))
	      (w (* (/ (sqrt 3) 2) (- aa bb))))
	  (cont (+ u v)
		(+ (* -1/2 u) v (* +i w))
		(+ (* -1/2 u) v (* -i w))))))))


;;; From MachineLearning stuff

(define (softmax vector-of-numbers)
  (let ((es (vector-map exp vector-of-numbers)))
    (let ((s (reduce + 0 (vector->list es))))
      (make-initialized-vector (vector-length es)
	(lambda (i) (/ (vector-ref es i) s))))))