                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

;;;;    Discrete Fourier Transform -- GJS -- 8 April 1987

;;; Simple FFT for records whose length is a power of 2.
;;;   Data records are represented as lists of (complex) numbers.
;;;   All arithmetic is assumed to be complex generic, 
;;;   unless explicitly noted by "fix:" for indices.

  
                                    
                                
                        
                      
             
                                                 
                       
                      
             
                                                 
                          
     
                                                 
                                                   
                                                      
                                     
                                   
                          
                                             
                                      
                                        
                  
                                   
                                      
                                 
                                                        
                   
                                   
                                 
                                                         
                      
                                                                   
  

;;; FFTs like to get power-of-2 data points.

(define (power-of-2? n)
  (and (exact? n) (integer? n) (positive? n)
       (let lp ((n n))
	 (or (fix:= n 1)
	     (and (even? n)
		  (lp (quotient n 2)))))))


;;; Roots of unity are needed in FFT programs

(define (roots-of-unity n)
  (let ((n/2 (quotient n 2))
	(|2pi/n| (/ |2pi| (exact->inexact n))))
    (let loop ((k 0))
      (if (fix:= k n/2)
	  '()
	  (let ((fk (exact->inexact k)))
	    (cons (make-rectangular (cos (* |2pi/n| fk))
				    (sin (* |2pi/n| fk)))
		  (loop (fix:1+ k))))))))


;;; Useful for testing FFT programs

(define (m-cycles-cos-in-n-samples m n)
  (let ((w (/ (* |2pi| m) n)))
    (make-initialized-list
     n
     (lambda (i)
       (cos (* w i))))))

(define (m-cycles-sin-in-n-samples m n)
  (let ((w (/ (* |2pi| m) n)))
    (make-initialized-list
     n
     (lambda (i)
       (sin (* w i))))))


;;; FFTs grow as A*n*log_2(n)
;;;  We estimate A with the following code:

(define (constant-of-growth n t)
  (/ t (* n (/ (log n) (log 2)))))


(define-optionals* (make-transform-pair period (version scmutils:default-object))
  (if (default-object? version)
      (make-transform-pair-CPH period)
      (make-transform-pair-GJS period)))

(define (make-transform-pair-GJS period)
  (define (fft-internal data ws)
    (define (evens list)
      (if (null? list)
          '()
          (cons (car list) (evens (cddr list)))))
    (define (odds list)
      (if (null? list)
          '()
          (cons (cadr list) (odds (cddr list)))))
    (if (null? (cdr data))
	data
	(let ((ews (if (null? (cdr ws)) ws (evens ws))))
	  (let ((even-fft (fft-internal (evens data) ews))
		(odd-fft (map * ws (fft-internal (odds data) ews))))
	    (append (map + even-fft odd-fft)
		    (map - even-fft odd-fft))))))
  (if (power-of-2? period)
      (let* ((w-list (roots-of-unity period))
	     (w*-list (map conjugate w-list))
	     (fperiod (exact->inexact period)))
	(define (ft data)
	  (if (fix:= period (length data))
	      (map (lambda (z) (/ z fperiod))
		   (fft-internal data w-list))
	      (error "Wrong length data record -- FT" period)))
	(define (ift data)
	  (if (fix:= period (length data))
	      (fft-internal data w*-list)
	      (error "Wrong length data record -- IFT" period)))
	(list period ft ift))
      (error "Period is not a power of 2 -- MAKE-TRANSFORM-PAIR")))

(define (transform-pair->period p)
  (car p))

(define (transform-pair->fft p)
  (cadr p))

(define (transform-pair->ift p)
  (caddr p))

(define (make-transform-pair-CPH period)
  (if (power-of-2? period)
      (let* ((fperiod (exact->inexact period)))
	(define (ftkernel data direction scale)
          (fft-check-data-length data period)
          (let ((reals (flo:vector-cons period))
                (imags (flo:vector-cons period)))
	    (define (complex-result)
	      (vector-map (lambda (z) (* scale z))
			  (fft-results->complex
			   (direction reals imags))))
	    (cond ((vector? data)       ;vector of complex numbers
                   (fft-spread-complex-vector data reals imags)
                   (complex-result))
                  ((list? data)         ;list of complex numbers
                   (fft-spread-complex-list data reals imags)
                   (vector->list
		    (complex-result))))))	  
        (define (ft data)
          (ftkernel data flo:complex-fft (/ 1 fperiod)))
        (define (ift data)
          (ftkernel data flo:complex-inverse-fft fperiod))
	(list period ft ift))
      (error "Period is not a power of 2 -- MAKE-TRANSFORM-PAIR")))

(define (fft-check-data-length data period)
  (if (not
       (fix:= period 
              ((cond ((vector? data) vector-length)
                     ((list? data) length)
                     (else (error "Wrong type data -- FT" data)))
               data)))
      (error "Wrong length data record -- FFT" period)))

(define (fft-spread-complex-vector data reals imags)
  (do ((i 0 (fix:+ i 1))) ((fix:= i period))
    (flo:vector-set! reals i
                     (->flonum (real-part (vector-ref data i))))
    (flo:vector-set! imags i
                     (->flonum (imag-part (vector-ref data i))))))

(define (fft-spread-complex-list data reals imags)
  (for-each (lambda (z i)
              (flo:vector-set! reals i
                               (->flonum (real-part z)))
              (flo:vector-set! imags i
                               (->flonum (imag-part z))))
            data (iota (flo:vector-length reals))))

  
                        

                             

                                          
                                                    
                                                              

                                          
                                                    
                                                              

                                              
                                              

                                        
  
  
                  
  
                   
    
                   
  
                  
   
                  
  
                   
    
                   
  
                   
  

                                        
  
                    
    
                    
    
                     
     
                     
    
                    
    
                    
    
                     
     
                      
  

                                 
               
                                           

                                 
               
                                               

                                 
               
                                           

                                 
               
                                               




  

;;; General tests of transform.

  
                         
             
                               
               
                             
                                       
                                        
                     
               
               
                        
                           
              
               
               
                         
                            
              
               
               
           
                                        
                   
  
                                              
                                              
                                               
  
  