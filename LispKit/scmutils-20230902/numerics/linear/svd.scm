                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Linear System Solver -- SVD -- Singular-Value Decomposition

;;; This file contains the following definitions:
;;;
;;; (svd-invert A b succeed fail)
;;;
;;; (svd A continue)
;;;      where continue = (lambda (U SIGMA V W)
;;;                          ;;A = U * SIGMA * (transpose V)
;;;                          ...)
;;; After execution the first n columns of U will contain 
;;; left singular vectors, W be a vector of singular values,
;;; and V will contain right singular vectors.  SIGMA will be
;;; a square matrix with the singular values on the diagonal.

;;; More precisely: 

;;; Columns, j, of U whose wj are nonzero form an orthonormal basis
;;;  for the range of A.

;;; Columns, j, of V whose qj are zero form an orthonormal basis for
;;;  the null space of A.
;;;    Note: These are solutions of the homogeneous equation A*x = 0

;;; Note: the following moved.
;;; (svd-solve-linear-system A-matrix b-vector) => x-vector
;;;   This is now in the file svd-solve-linear-system.scm

;; [scmutils-lispkit] stripped MIT declare form

(define (svd a continue)
  (svd-internal (matrix->array a)
    (lambda (u sigma v w)
      (continue (array->matrix u)
		(array->matrix sigma)
		(array->matrix v)
		w))))

(define-optionals* (svd-invert a (eps scmutils:default-object))
  (if (default-object? eps) (set! eps 1e-15))
  (svd a
       (lambda (u sigma v w)
	 (let ((inverted-w
		(let ((wmin
		       (cond ((number? eps)
			      (* eps (apply max (vector->list w))))
			     ((procedure? eps)
			      (* (eps w) (apply max (vector->list w))))
			     (else
			      (error "Bad cutoff -- SVD" eps)))))
		  (make-initialized-vector (vector-length w)
		    (lambda (i) 
		      (let ((wi (vector-ref w i)))
			(if (< wi wmin) 0 (/ 1 wi))))))))
	   (matrix*matrix v
			  (matrix*matrix (m:make-diagonal inverted-w)
					 (m:transpose u)))))))

  
                              
                                              
                                             
        
                            
                   
             
                             
                                              
                         
                                                  
             
                                            
                                              
                  
                                    
                                    
                    
                            
                                       
                      

                                                  
  

;;;              Singular-Value Decomposition

;;;    Blind, ugly translation of Fortran SVD algorithm given in
;;; Forsythe, Malcolm, and Moler, "Computer Methods For Mathematical
;;; Computations", Chapter 9, Section 9.5, p.227.

;;;    Obtained from RZ in Common Lisp 
;;;     and Transliterated to Scheme by GJS.

;;; Given m by n matrix A, compute the Singular Value Decomposition,
;;;     A = U * SIGMA * (transpose V).  A is not modified.  
;;; After execution the first n columns of *SVD.U* will contain 
;;; left singular vectors, *SVD.W* will contain singular values, and
;;; *SVD.V* will contain right singular vectors.

(define-optionals* (svd-internal a continue (matu scmutils:default-object) (matv scmutils:default-object))
  (if (default-object? matu) (set! matu true))
  (if (default-object? matv) (set! matv true))
  ;; continue = (lambda (u sigma v w) ...)
  (let* ((m (num-rows a)) (n (num-cols a))
	 ;;(nm (max n m))
	 (ierr 0)
	 (g #f) (scale #f) (anorm #f)
	 (l #f) (f #f) (h #f) (s #f)
	 (its #f) (flag1 #f) (flag2 #f) (l1 #f) (c #f) (flag3 #f) (k1 #f)
	 (convergence #f)
	 (x #f) (y #f) (z #f)
	 (i #f)

	 (*svd.a* (array-copy a))
	 (*svd.u* (array-copy a))
	 (*svd.v* (generate-array n n (lambda (i j) 0)))
	 (*svd.w* (make-vector n 0))
	 (*svd.rv1* (make-vector n 0)))

    (set! g 0.0)
    (set! scale 0.0)
    (set! anorm 0.0)

    ;; Perform Householder bidiagonalization

    (do-up 0 n			;DO 300 I=1,N
      (lambda (i)
	(set! l (fix:+ i 1))
	;; Perform column Householder
	;; (write-line "column Householder")
	(vector-set! *svd.rv1* i (* scale g))
	(set! g 0.0)
	(set! s 0.0)
	(set! scale 0.0)
	(if (not (fix:> i (fix:- m 1)))
	    (begin
	     (do-up i m
	       (lambda (k)
		 (set! scale
		       (+ scale
			  (magnitude (array-ref *svd.u* k i))))))
	     (if (not (zero? scale))
		 (begin
		  (do-up i m
		    (lambda (k)
		      (array-set! *svd.u* k i
				   (/ (array-ref *svd.u* k i)
				      scale))
		      (set! s (+ s (square (array-ref *svd.u* k i))))))
		  (set! f (array-ref *svd.u* i i))  
		  (set! g (if (negative? f) (sqrt s) (- (sqrt s))))
		  (set! h (- (* f g) s))
		  (array-set! *svd.u* i i (- f g))
		  (if (not (fix:= i (fix:- n 1)))
		      (do-up l n
			(lambda (j)
			  (set! s 0.0)
			  (do-up i m
			    (lambda (k)
			      (set! s
				    (+ s
				       (* (array-ref *svd.u* k i)
					  (array-ref *svd.u* k j))))))
			  (set! f (/ s h))
			  (do-up i m
			    (lambda (k)
			      (array-set! *svd.u* k j
					   (+ (array-ref *svd.u* k j)
					      (* f (array-ref *svd.u* k i)))))))))
		  (do-up i m
		    (lambda (k)
		      (array-set! *svd.u* k i (* scale (array-ref *svd.u* k i)))))))))
	(vector-set! *svd.w* i (* scale g))

	;; Perform row Householder
	;; (write-line "row Householder")

	(set! g 0.0)			;S210 + 1
	(set! s 0.0)
	(set! scale 0.0)

	(if (not (or (fix:> i (fix:- m 1)) (fix:= i (fix:- n 1))))
	    (begin
	     (do-up l n
	       (lambda (k)
		 (set! scale (+ scale (magnitude (array-ref *svd.u* i k))))))

	     (if (not (zero? scale))
		 (begin
		  (do-up l n
		    (lambda (k)
		      (array-set! *svd.u* i k
				   (/ (array-ref *svd.u* i k)
				      scale))
		      (set! s (+ s (square (array-ref *svd.u* i k))))))
		  (set! f (array-ref *svd.u* i l)) 
		  (set! g (if (negative? f) (sqrt s) (- (sqrt s))))
		  (set! h (- (* f g) s)) 
		  (array-set! *svd.u* i l (- f g))
		  (do-up l n
		    (lambda (k)
		      (vector-set! *svd.rv1* k (/ (array-ref *svd.u* i k) h))))

		  (if (not (fix:= i (fix:- m 1)))
		      (do-up l m
		        (lambda (j)
			  (set! s 0.0)
			  (do-up l n
			    (lambda (k)
			      (set! s
				    (+ s
				       (* (array-ref *svd.u* j k)
					  (array-ref *svd.u* i k))))))
			  (do-up l n
			    (lambda (k)
			      (array-set! *svd.u* j k
					   (+ (array-ref *svd.u* j k)
					      (* s (vector-ref *svd.rv1* k)))))))))
		  (do-up l n
		    (lambda (k)
		      (array-set! *svd.u* i k (* scale (array-ref *svd.u* i k)))))))))

	(set! anorm
	      (max anorm
		   (+ (magnitude (vector-ref *svd.w* i))
		      (magnitude (vector-ref *svd.rv1* i)))))))
    ;;S300

    ;; Accumulation of right-hand transformations

    (if matv
	(do-down (fix:- n 1) -1
	  (lambda (i)
	    (if (not (fix:= i (fix:- n 1)))
		(begin
		 (if (not (= g 0.0))
		     (begin
		      (do-up l n
			(lambda (j)
			  (array-set! *svd.v* j i
				       (/ (/ (array-ref *svd.u* i j)
					     (array-ref *svd.u* i l))
					  g))))
		      (do-up l n
			(lambda (j)
			  (set! s 0.0)
			  (do-up l n
			    (lambda (k)
			      (set! s (+ s (* (array-ref *svd.u* i k)
					      (array-ref *svd.v* k j))))))
			  (do-up l n
			    (lambda (k)
			      (array-set! *svd.v* k j
					   (+ (array-ref *svd.v* k j)
					     (* s (array-ref *svd.v* k i))))))))))
		    (do-up l n
		      (lambda (j)
			(array-set! *svd.v* i j 0.0)
			(array-set! *svd.v* j i 0.0)))))
	    (array-set! *svd.v* i i 1.0)
	    (set! g (vector-ref *svd.rv1* i))
	    (set! l i))))

    ;; Accumulation of left-hand transformations

    (if matu
      (do-down (fix:- (if (fix:< m n) m n) 1) -1
	(lambda (i)
	  (set! l (fix:+ i 1))
	  (set! g (vector-ref *svd.w* i))
	  (if (not (fix:= i (fix:- n 1)))
	      (do-up l n
		(lambda (j)
		  (array-set! *svd.u* i j 0.0))))
	  (if (not (zero? g))
	      (begin
	       (if (not (fix:= i (fix:- (if (fix:< m n) m n) 1)))
		   (do-up l n
		     (lambda (j)
		       (set! s 0.0)
		       (do-up l m
			 (lambda (k)
			   (set! s (+ s (* (array-ref *svd.u* k i)
					   (array-ref *svd.u* k j))))))
		       (set! f (/ (/ s (array-ref *svd.u* i i)) g))
		       (do-up i m
			 (lambda (k)
			   (array-set! *svd.u* k j
					(+ (array-ref *svd.u* k j)
					   (* f (array-ref *svd.u* k i)))))))))
	       (do-up i m
		 (lambda (j)
		   (array-set! *svd.u* j i (/ (array-ref *svd.u* j i) g)))))
	    (do-up i m
	      (lambda (j)
		(array-set! *svd.u* j i 0.0))))
	  (array-set! *svd.u* i i (+ (array-ref *svd.u* i i) 1.0)))))

    ;; Bidiagonalization complete
    ;; (write-line "Bidiagonal form (diagonal followed by superdiagonal):")
    ;; (write-line *svd.w*) 
    ;; (write-line *svd.rv1*)


    ;; Diagonalization of bidiagonal form
    
    (do-down (- n 1) -1
      (lambda (k)
	(set! k1 (fix:- k 1))
	(set! its 0)
	(set! flag1 false)
	(set! flag2 false)
      
	(set! convergence false)
	(let lp ()
	  (if (not convergence)
	      (begin
	       (set! flag1 false)
	       (set! flag2 false)
	       (let ll-lp ((ll k))
		 (if (not (or (fix:< l 0) flag1 flag2))
		     (begin
		      (set! l ll)
		      (set! l1 (fix:- l 1))
		      (set! flag1 (= (+ (magnitude (vector-ref *svd.rv1* l)) anorm) anorm))
		      (if (not flag1)
			  (set! flag2
				(= (+ (magnitude (vector-ref *svd.w* l1))
				      anorm)
				   anorm)))
		      (ll-lp (fix:- ll 1)))))
	       (if (not flag1)
		   (begin
		    (set! c 0.0)
		    (set! s 1.0)
		    (set! flag3 false)
		    (let i-lp ((i l))
			 (if (not (or (fix:> i k) flag3))
			     (begin 
			      (set! f (* s (vector-ref *svd.rv1* i)))
			      (vector-set! *svd.rv1* i (* c (vector-ref *svd.rv1* i)))
			      (set! flag3 (= (+ (magnitude f) anorm) anorm))
			      (if (not flag3)
				  (begin
				   (set! g (vector-ref *svd.w* i))
				   (set! h (sqrt (+ (* f f) (* g g))))
				   (vector-set! *svd.w* i h)
				   (set! c (/ g h))
				   (set! s (/ (- f) h))
				   (if matu
				       (do ((j 0 (fix:+ j 1)))
					   ((fix:= j m))
					   (set! y (array-ref *svd.u* j l1))
					   (set! z (array-ref *svd.u* j i))
					   (array-set! *svd.u* j l1 (+ (* y c) (* z s)))
					   (array-set! *svd.u* j i (+ (* (- y) s) (* z c)))))))
			      (i-lp (fix:+ i 1)))))))

	       ;; test for convergence

	       (set! z (vector-ref *svd.w* k))
	       (cond ((fix:= l k)
		      (set! convergence true))
		     (else
		      (if (fix:= its 30)
			  (error "SVD: No convergence after 30 iterations."))
		      (set! its (|1+| its))
		      (set! x (vector-ref *svd.w* l))
		      (set! y (vector-ref *svd.w* k1))
		      (set! g (vector-ref *svd.rv1* k1))
		      (set! h (vector-ref *svd.rv1* k))
		      (set! f (/ (+ (* (- y z) (+ y z)) (* (- g h) (+ g h)))
				 (* 2.0 h y)))
		      (set! g (sqrt (+ (square f) 1.0)))
		      (set! f (/ (+ (* (- x z) (+  x z))
				    (* h
				       (- 
					(/ y (+ f (if (negative? f) (- g) g)))
					h)))
				 x))
		      (set! c 1.0)
		      (set! s 1.0)
		      (do-up l (fix:+ k1 1)
			(lambda (i1)
			  (set! i (fix:+ i1 1))
			  (set! g (vector-ref *svd.rv1* i))
			  (set! y (vector-ref *svd.w* i))
			  (set! h (* s g))
			  (set! g (* c g))
			  (set! z (sqrt (+ (square f) (square h))))
			  (vector-set! *svd.rv1* i1 z)
			  (set! c (/ f z))
			  (set! s (/ h z))
			  (set! f (+ (* x c) (* g s)))
			  (set! g (+ (* (- x) s) (* g c)))
			  (set! h (* y s))
			  (set! y (* y c))
			  (if matv
			      (do-up 0 n
				(lambda (j)
				  (set! x (array-ref *svd.v* j i1))
				  (set! z (array-ref *svd.v* j i))
				  (array-set! *svd.v* j i1 (+ (* x c) (* z s)))
				  (array-set! *svd.v* j i (+ (* (- x) s) (* z c))))))
			  (set! z (sqrt (+ (square f) (square h))))
			  (vector-set! *svd.w* i1 z)
			  (if (not (zero? z))
			      (begin (set! c (/ f z))
				     (set! s (/ h z))))
			  (set! f (+ (* c g) (* s y)))
			  (set! x (+ (* (- s) g) (* c y)))
			  (if matu
			      (do-up 0 m
				(lambda (j)
				  (set! y (array-ref *svd.u* j i1))
				  (set! z (array-ref *svd.u* j i))
				  (array-set! *svd.u* j i1 (+ (* y c) (* z s)))
				  (array-set! *svd.u* j i (+ (* (- y) s) (* z c))))))))
	  
		      (vector-set! *svd.rv1* l 0.0)
		      (vector-set! *svd.rv1* k f)
		      (vector-set! *svd.w* k x)
		      (set! convergence false)))
	       (lp))))

	;; convergence
	(if (< z 0.0)
	    (begin (vector-set! *svd.w* k (- z))
		   (if matv
		       (do-up 0 n
			      (lambda (j)
				(array-set! *svd.v* j k (- (array-ref *svd.v* j k))))))))))

    ;; Set *svd.a* to be the matrix of singular values
    
    (set! *svd.a* (generate-array n n (lambda (i j) 0)))
    (do-up 0 n
	   (lambda (i)
	     (array-set! *svd.a* i i (vector-ref *svd.w* i))))

    (continue *svd.u* *svd.a* *svd.v* *svd.w*)))

                          

          
                 
                 
                 
                 
                    

                 
                                                              
                                                               
                                                                  
                                                               
                                                              
                            
                            
                                
                                                           
                                                            
                                                               
                                                                
  
  
                                                                      
                                                

         
                   
                    
                      
                             
                          

                          
                                                              
                                                          
                                                         
                                                         
                                                         
                                                        
                                                          


                              

               
                     
                          

        
                          

       
                          

       
                          

       
                         

       
                        

        
                          

        
         



                                                                      
                                                

         
                   
                    
                      
                      
                          

                          
                                                                               
                                                                                
                                                                                
                                                                                
                                                                                
                                                                                
                                                                                
                                        

  



               

                   
            
          
                     
                         
                                          

                             
                         
                   
                        
                              
                                                       
                                 
          
                       
                                
                     
        
                    
                                                     
                                               
                   
                                     
                                     
               
                     
                                                 
                          
     
                             
                    
                                          
                               
        
                                       


                                                             

         
           
                                   
                                              
                                              
                                             
                                              
                                             
                                             
                                             
                                              
                                              
                                              
                                            
                                            

                                         

                                          
                                        
                                     
                                   
                                     
                                    
                                    
                                    
                                    
                                     
                                    
                                    
      


         
          
                                   
                                              
                                              
                                             
                                              
                                             
                                             
                                             
                                              
                                              
                                              
                                         
                                         

                                          

                                   
                                 
                                    
                                  
      


         
        
                                  
                                             
                                             
                                            
                                              
                                             
                                             
                                             
                                              
                                              
                                             
                                           
                                           
                                            

                                         

                                       
                                
                              
                                
      


         
          
                                   
                                              
                                              
                                             
                                              
                                             
                                             
                                             
                                              
                                              
                                              
                                            

                                      

                                       
                                        
                                   
                                      
                                  
                                       
      


                                         

                                                                  
                                                                    
                                                                    
                                                                     
                                                                   
                                                                     
                                                                    
                                                                     
                                                                      
                                                                      

  

