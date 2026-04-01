                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; Chirp z-transform
;;;   from  Rabiner, Schaffer, Rader, BSTJ, May-June 1969

;;; Gives the z-transform of N samples of data (given as a list) 
;;;   at M points in the z-plane, starting at z=A.  
;;;   Subsequent points are at z=A*W^{-k}, for k=0,1,...,M-1.

;; [scmutils-lispkit] stripped MIT declare form


;;; The chirp z-transform can be used to develop a segment of the
;;;   spectrum expanded from frequencies f0 to f1 in M steps.

(define (Fourier-expanded M f0 f1 data)
  (let ((A (exp (* |2pi| +i f0)))
	(W (exp (* |2pi| -i (/ (- f1 f0) M)))))
    (chirp-z M A W data)))

;;; Coded by JW in April 2017.
;;; Minor modification by GJS to remove n^2 list references.

(define (chirp-z M A W data)
  (let ((N (length data)))
    (let ((L
	   (inexact->exact (expt 2
				 (ceiling (/ (log (+ N M -1))
					     (log 2))))))
          (data (list->vector data)))
      (let ((yn
             (generate-list L
               (lambda (n)
                 (if (< n N)
                     (* (expt A (- n))
                        (expt W (/ (* n n) 2))
                        (vector-ref data n))
                     0))))
            (vn
             (generate-list L
               (lambda (n) 
                 (cond ((< n M) 
                        (/ 1 (expt W (/ (* n n) 2))))
                       ((and (<= (+ (- L N) 1) n) (< n L))
                        (/ 1 (expt W (/ (* (- L n) (- L n)) 2))))
                       (else 
                        0))))))
        (let ((fft-transform-pair (make-transform-pair L)))
          (let ((Yr ((transform-pair->fft fft-transform-pair) yn))
                (Vr ((transform-pair->fft fft-transform-pair) vn)))
            (let ((Wr (map * Yr Vr)))
              (let ((gk
                     (list->vector
                      ((transform-pair->ift fft-transform-pair) Wr))))
                (let ((Xk
                       (generate-list M
                         (lambda (k)
                           (* (expt W (/ (* k k) 2))
                              (vector-ref gk k))))))
		  Xk)))))))))

(define (Hanning data)			;data is a list of numbers
  (let ((N (length data)))
    (let lp ((data data) (i 0) (ans '()))
      (if (< i N)
	  (lp (cdr data)
	      (+ i 1)
	      (cons (* (car data)
		       (square (sin (/ (* :pi i)
				       (- N 1)))))
		    ans))
	  (reverse ans)))))

  
                                             
                       

                                                       
                                            

                                                     
                                           

                                                     
                                                          

                                                     
                                                          

                                                      
                                                                        

               
                      
                       
                       
                       
                        

               
                      
                       
                       
                       
                        

                            
                          
                         
                                  
                  

            
                     
              
                                   
                                       

                    

                                       

                    
                                              
                                         
                                                  


             
                
                             

                      
                                                    
                                                  
                                            


             
                
                             
              
               
           

                      
                                                   
                                                 
                                         


             
                
                             
              
               
                     

                      
                                                 
                                                 
  

  
            

                            
                          
                                         
                 
                        
                   
         
                     
                  
                                  
                        
              
                    

                              
                          
                                         
                 
                        
                   
         
            
                            
                 
              
                    
  

				   
