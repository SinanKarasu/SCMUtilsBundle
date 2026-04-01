                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; PSLQ algorithm 
;;;   for finding integer linear combinations among given numerical
;;;   constants,  discovered by mathematician and sculptor Helaman
;;;   Ferguson of Maryland's Center for Computing Sciences in 1992.

;;;   H. R. P. Ferguson and D. H. Bailey, ``A Polynomial Time,
;;;   Numerically Stable Integer Relation Algorithm,'' RNR Technical
;;;   Report RNR-91-032, NASA Ames Research Center, MS T045-1, Moffett
;;;   Field, CA 94035-1000.

;;; Algorithm obtained from "Recognizing Numerical Constants" by 
;;; David H. Bailey and Simon Plouffe.  Coded by GJS on 16 May 2006.  

(define-optionals* (pslq xs (integer-limit scmutils:default-object) (threshold scmutils:default-object) (gamma scmutils:default-object) (nint scmutils:default-object))
  (if (default-object? integer-limit) (set! integer-limit 1e10))
  (if (default-object? threshold) (set! threshold 1e-15))
  (if (default-object? gamma) (set! gamma (sqrt (/ 4 3))))
  (if (default-object? nint) (set! nint round->exact))
  (let* ((x (if (list? xs) (list->vector xs) xs))
	 (n (vector-length x))
	 (n-1 (fix:- n 1))
	 (A (generate-array n n (lambda (i j) (if (fix:= i j) 1 0))))
	 (B (generate-array n n (lambda (i j) (if (fix:= i j) 1 0))))
	 (s (v:generate n
			(lambda (k)
			  (sqrt (sigma (lambda (j)
					 (square (vector-ref x j)))
				       k
				       n-1)))))
	 (s_1 (vector-ref s 0))
	 (y (v:generate n (lambda (k) (/ (vector-ref x k) s_1))))
	 (s (v:generate n (lambda (k) (/ (vector-ref s k) s_1))))
	 (H (generate-array n n-1 (lambda (i j) 'foo)))
	 (block
	  (lambda (i)
	    (lambda (j)
	      (let ((t (nint (/ (array-ref H i j) (array-ref H j j)))))
		(vector-set! y j
			     (+ (vector-ref y j)
				(* t (vector-ref y i))))
		(for 0 (lambda (k) (fix:<= k j)) fix:1+
		     (lambda (k)
		       (array-set! H i k
				   (- (array-ref H i k)
				      (* t (array-ref H j k))))))
		(for 0 (less-than n) fix:1+
		     (lambda (k)
		       (array-set! A i k
				   (- (array-ref A i k)
				      (* t (array-ref A j k))))
		       (array-set! B k j
				   (+ (array-ref B k j)
				      (* t (array-ref B k i))))))))))
	 (cratio
	  (lambda (v)
	    (let ((lv (map magnitude (vector->list v))))
	      (/ (apply min lv) (apply max lv)))))
	 (out
	  (lambda (v)
	    (if (list? xs) (vector->list v) v))))
    (for 0 (less-than n) fix:1+
	 (lambda (i)
	   (for (fix:+ i 1) (less-than n-1) fix:1+
		(lambda (j) (array-set! H i j 0)))
	   (if (fix:< i n-1)
	       (array-set! H i i
			   (/ (vector-ref s (fix:+ i 1))
			      (vector-ref s i))))
	   (for 0 (less-than i) fix:1+
		(lambda (j)
		  (array-set! H i j
			      (- (/ (* (vector-ref y i)
				       (vector-ref y j))
				    (* (vector-ref s j)
				       (vector-ref s (fix:+ j 1))))))))))

    (for 1 (less-than n) fix:1+
	 (lambda (i)
	   (for (fix:- i 1)
		(lambda (j) (fix:>= j 0))
		(lambda (j) (fix:- j 1))
		(block i))))
    (let lp ()
      (let* ((m
	      (index-of-max 0 n-1
			    (lambda (i)
			      (* (expt gamma i)
				 (magnitude (array-ref H i i))))))
	     (m+1 (fix:+ m 1)))
	(interchange-rows! y m m+1)
	(interchange-rows! A m m+1)
	(interchange-rows! H m m+1)
	(interchange-cols! B m m+1)
	(if (fix:< m (fix:- n 2))
	    (let* ((t0
		    (sqrt (+ (square (array-ref H m m))
			     (square (array-ref H m m+1)))))
		   (t1 (/ (array-ref H m m) t0))
		   (t2 (/ (array-ref H m m+1) t0)))
	      (for m (less-than n) fix:1+
		   (lambda (i)
		     (let ((t3 (array-ref H i m))
			   (t4 (array-ref H i m+1)))
		       (array-set! H i m (+ (* t1 t3) (* t2 t4)))
		       (array-set! H i m+1 (- (* t1 t4) (* t2 t3))))))))
	(for m+1 (less-than n) fix:1+
	     (lambda (i)
	       (for (min (fix:- i 1) m+1) 
		    (lambda (j) (fix:>= j 0))
		    (lambda (j) (fix:- j 1))
		    (block i))))
	(let ((M
	       (/ 1
		  (apply max
			 (map euclidean-norm
			      (vector->list H)))))
	      (Amax
	       (apply max
		      (map (lambda (row)
			     (apply max
				    (map magnitude
					 (vector->list row))))
			   (vector->list A))))
	      (i-ymin
	       (index-of-min 0 n (lambda (i) (vector-ref y i)))))
	  (cond ((> (magnitude Amax) integer-limit)
		 `(exhausted ,M ,(cratio y) ,(out (nth-col B i-ymin))))
		((< (magnitude (vector-ref y i-ymin)) threshold)
		 `(relation ,M  ,(cratio y) ,(out (nth-col B i-ymin))))
		(else (lp))))))))

;;; The following two procedures are also in bulirsch-stoer.scm

(define (for initial test increment to-do)
  (let loop ((x initial))
    (if (test x)
	(begin (to-do x)
	       (loop (increment x))))))

(define (less-than n)
  (lambda (i)
    (fix:< i n)))


;;; The following should be in iterat.scm

(define (interchange-rows! v m n)
  (let ((t (vector-ref v m)))
    (vector-set! v m (vector-ref v n))
    (vector-set! v n t)))

(define (interchange-cols! a m n)
  (for 0 (less-than (num-rows a)) fix:1+
       (lambda (i)
	 (let ((t (array-ref a i m)))
	   (array-set! a i m (array-ref a i n))
	   (array-set! a i n t)))))

(define (index-of-max low high f)	; low <= i < high
  (let lp ((i (fix:+ low 1)) (imax low) (fmax (magnitude (f low))))
    (if (fix:= i high)
	imax
	(let ((i+1 (fix:+ i 1)) (fi (magnitude (f i))))
	  (if (> fi fmax)
	      (lp i+1 i fi)
	      (lp i+1 imax fmax))))))

(define (index-of-min low high f)	; low <= i < high
  (let lp ((i (fix:+ low 1)) (imin low) (fmin (magnitude (f low))))
    (if (fix:= i high)
	imin
	(let ((i+1 (fix:+ i 1)) (fi (magnitude (f i))))
	  (if (< fi fmin)
	      (lp i+1 i fi)
	      (lp i+1 imin fmin))))))

  
                                 
                                   
             
                       
         
  

  
               

            
                          
                                                              
                             

                  
                                                         
                                                                            
                             

                                                         
                                                                         
                         

                                                      
           
                                            

                                                         

             
                                                              


                                      

                                        
                                                     

                                         

             
                                                                        

                             


                                                                

                                         
                                                                       

                                                  
                                                                           

                                                        
                           
                                
                                            

                   
        
                
                                       
                                            
                         
  

  
                                                       

                                

                                 
                                                                       

                                            
                                                                      

                                                  
                                                                 

                                                             
                                                                  

                    
                         

          
                         
  