                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;; EXACT-RATIONAL-APPROXIMATION, HEURISTIC-ROUNDER

;; [scmutils-lispkit] stripped MIT declare form

;;; 10 December 1988.  
;;;  GJS fixed this to work with rational arithmetic in place.

;;; This code is subsumed by the MIT/GNU Scheme procedures
;;; RATIONALIZE, RATIONALIZE->EXACT, SIMPLEST-RATIONAL, and
;;; SIMPLEST-EXACT-RATIONAL.

;;; This file defines EXACT-RATIONAL-APPROXIMATION and uses it to 
;;; make a heuristic number rounder.

(define rational-approximation-wallp false)

(define (exact-rational-approximation x . optionals)
  (define *default-maxden* 6e23)
  (let ((epsilon
	 (if (not (null? optionals))
	     (car optionals)
	     (* 10 *machine-epsilon*)))
	(maxden
	 (if (and (not (null? optionals))
		  (not (null? (cdr optionals))))
	     (cadr optionals)
	     *default-maxden*)))
    (define (rat1 x cont)		;cont = (lambda (num den) ...)
      (let ((ix (inexact->exact (truncate x))))
	(let loop ((num ix) (den 1) (onum 1) (oden 0) (xx x) (a ix))
	  (if rational-approximation-wallp
	      (pp `((num= ,num) (den= ,den) (xx= ,xx))))				
	  (cond ((> den maxden) false)
		((and (not (= den 0))
		      (< (abs (/ (- x (/ num den)) x))
			 epsilon))
		 (cont num den))
		(else
		 (let* ((y (/ 1 (- xx a)))
			(iy (inexact->exact (truncate y))))
		   (loop (+ (* iy num) onum)
			 (+ (* iy den) oden)
			 num
			 den
			 y
			 iy)))))))
    (cond ((exact? x) x)
	  ((< (abs x) epsilon) 0)
	  ((< x 0)
	   (rat1 (abs x)
		 (lambda (num den)
		   (/ (- num) den))))
	  (else
	   (rat1 x /)))))

;;; Some processes, such as finding the roots of a polynomial, can
;;; benefit by heuristic rounding of results (to a nearby rational).

  
                                                     

                                                       
                                            
                                                         
                                           
                              

                                
                                          
                                  
                                       
                                 

                                   
               
                              
                                                
                                 
                                             
                                       
      
                                              
                            
                                              
                                                 
       
                               
                                  
                  
                                                   
                               
                                                         
                         

                                             
                                        


                                 
                      
                                 
                 
  
             
  
