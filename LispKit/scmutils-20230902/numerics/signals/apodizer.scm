                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Window functions for Fourier Analysis

;; [scmutils-lispkit] stripped MIT declare form

(define (apodizer bump-function)
  (define (the-apodizer data)
    (let* ((N (length data)) (f (bump-function N)))
      (let lp ((data data) (i 0) (ans '()))
	(if (< i N)
	    (lp (cdr data)
		(+ i 1)
		(cons (* (car data) (f i))
		      ans))
	    (reverse ans)))))
  the-apodizer)

(define (Hanning-bump N)
  (let ((N-1 (- N 1)))
    (define (the-bump i)
      (square (sin (/ (* :pi i) N-1))))
    the-bump))

(define Hanning (apodizer Hanning-bump))


(define (GJS-bump N)
  (let* ((N-1 (- N 1))
	 (dx (/ 2 N-1))
	 (m (lambda (i) (- (* dx i) 1)))
	 (scale (exp 1)))
    (define (the-bump i)
      (let ((x (m i)))
	(cond ((<= x -1) 0)
	      ((<= +1 x) 0)
	      (else
	       (* scale
		  (exp (- (/ 1
			     (* (- 1 x)
				(+ 1 x))))))))))
    the-bump))

(define GJSwindow (apodizer GJS-bump))