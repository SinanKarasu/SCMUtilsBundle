                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; We start with a signal sig[nsamples].
;;; We make an array A[nscales+1, nsamples] of pairwise averages
;;;  and an array B[nscales, nsamples] of pairwise differences,
;;;  which are the wavelet coefficients.
;;; We put nsamples samples of the supplied signal sig(j)
;;;  in A(0, j), where 0 <= j <= nsamples.
;;;  We then expand this signal into the Haar moving-wavelets 
;;;  transform:

(define (haar-moving-wavelets sig nscales)
  (let* ((sqrt2 (sqrt 2.0))
	 (nsamples (vector-length sig))
	 (A (make-array (fix:+ nscales 1) nsamples 0.0))
         (B (make-array nscales nsamples 0.0)))
    (define (haar-average x y)
      (/ (+ x y) sqrt2))
    (define (haar-difference x y)
      (/ (- x y) sqrt2))
    (let init ((j 0))
      (if (fix:= j nsamples)
	  'done
	  (begin
	    (vector-set! (vector-ref A 0)
			 j
			 (vector-ref sig j))
	    (init (fix:+ j 1)))))
    (let next-scale ((i 1))
      (if (fix:> i nscales)
	  'done
	  (let* ((i-1    (fix:- i 1))
		 (stride (expt 2 i-1))
		 (Ai-1   (array-row A i-1))
		 (Ai     (array-row A i))
		 (Bi-1   (array-row B i-1))
		 (maxj   (fix:- nsamples (fix:- (expt 2 i) 1))))
	    (let next-sample ((j 0))
	      (if (fix:= j maxj)
		  (next-scale (fix:+ i 1))
		  (begin
		    (vector-set! Ai j
		      (haar-average (vector-ref Ai-1 j)
				    (vector-ref Ai-1 (fix:+ j stride))))
		    (vector-set! Bi-1 j
		      (haar-difference (vector-ref Ai-1 j)
				       (vector-ref Ai-1 (fix:+ j stride))))
		    (next-sample (fix:+ j 1))))))))
    B))

(define (num-rows m) (vector-length m))
(define (num-cols m) (vector-length (vector-ref m 0)))

(define (array-row A i)
  (vector-ref A i))

(define (make-array n m filler)
  (let ((ans (make-vector n)))
    (let loop ((i 0))
      (if (fix:= i n)
	  ans
	  (begin (vector-set! ans i
                              (make-vector m filler))
		 (loop (fix:+ i 1)))))))

  
                 
                           

                                       
                                                                                
                                                                                
                                              
                                                              
                                                             
                            
                                                               
                                                              
                                            
                                                                            

                 
                      

                                       
                                                                              
                                                               
                                                                               
                                                                
                                                                          
  

;;; More generally, we can supply wavelet filter coefficients

(define moving-wavelets (lambda (smoothing-filter detail-filter) (lambda (sig nscales)
  (let* ((nsamples (vector-length sig))
	 (nstrides (fix:- (vector-length smoothing-filter) 1))
	 (A (make-array (fix:+ nscales 1) nsamples 0.0))
         (B (make-array nscales nsamples 0.0)))
    (let init ((j 0))
      (if (fix:= j nsamples)
	  'done
	  (begin
	    (vector-set! (vector-ref A 0)
			 j
			 (vector-ref sig j))
	    (init (fix:+ j 1)))))
    (let next-scale ((i 1) (nvalid (fix:- nsamples nstrides)))
      (if (fix:> i nscales)
	  'done
	  (let* ((i-1    (fix:- i 1))
		 (stride (expt 2 i-1))
		 (Ai-1   (array-row A i-1))
		 (Ai     (array-row A i))
		 (Bi-1   (array-row B i-1)))
	    (let next-sample ((j 0))
	      (if (fix:< j nvalid)
		  (begin
		    (vector-set! Ai j
		      (lincomb smoothing-filter Ai-1 j stride))
		    (vector-set! Bi-1 j
		      (lincomb detail-filter Ai-1 j stride))
		    (next-sample (fix:+ j 1)))
		  (next-scale (fix:+ i 1)
			      (fix:- nvalid
				     (fix:* nstrides
					    (expt 2 i)))))))))
    B))))

(define (lincomb coeffs data start stride)
  (let ((n (vector-length coeffs)))
    (let lp ((i 0) (ans 0.0))
      (if (fix:= i n)
	  ans
	  (lp (fix:+ i 1)
	      (+ (* (vector-ref coeffs i)
		    (vector-ref data (fix:+ start (fix:* i stride))))
		 ans))))))

;;; Some Filters:

;;; Haar
(define haar-0 (/ 1 (sqrt 2)))
(define haar-1 (/ 1 (sqrt 2)))

(define haar-smooth (vector haar-0 haar-1))
(define haar-detail (vector haar-0 (- haar-1)))

(define haar-filters (list haar-smooth haar-detail))


;;; Daubechies DAUB4
(define daub4-0 (/ (+ 1 (sqrt 3)) (* 4 (sqrt 2))))
(define daub4-1 (/ (+ 3 (sqrt 3)) (* 4 (sqrt 2))))
(define daub4-2 (/ (- 3 (sqrt 3)) (* 4 (sqrt 2))))
(define daub4-3 (/ (- 1 (sqrt 3)) (* 4 (sqrt 2))))

(define daub4-smooth (vector daub4-0 daub4-1 daub4-2 daub4-3))
(define daub4-detail (vector daub4-3 (- daub4-2) daub4-1 (- daub4-0)))

(define daub4-filters (list daub4-smooth daub4-detail))
