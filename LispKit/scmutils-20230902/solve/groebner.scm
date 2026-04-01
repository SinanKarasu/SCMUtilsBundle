                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; In this code we want a version of fpf:make that does not produce a
;;; numerical constant other than zero.

(define (fpf:make-unsimp terms)
  (cond ((null? terms) :zero)
        (else (cons '*fpf* terms))))



;;; Sparse divide of a numerator with multiple denominators.
;;;   Assumes that the terms are monomial ordered.

(define (fpf:divide-multiple dividend divisors)
  (let ((divisors-terms (map fpf:terms divisors)))
    (let num-lp
	((dividend-terms (fpf:terms dividend))
	 (quotients-terms (make-list (length divisors-terms) '()))
	 (remainder-terms '()))
      (if (null? dividend-terms)
	  (list (map fpf:make-unsimp quotients-terms)
		(fpf:make-unsimp remainder-terms))
	  (let div-lp
	      ((i 0)
	       (divisors-terms divisors-terms)
	       (qs-terms quotients-terms))
	    (cond ((null? divisors-terms)
		   (num-lp (cdr dividend-terms)
			   quotients-terms
			   (fpf:add-terms (list (car dividend-terms))
					  remainder-terms)))
		  ((fpf:monomial-divides? (car (car divisors-terms))
					  (car dividend-terms))
		   (let ((mq
			  (list
			   (fpf:monomial-quotient
                            (car dividend-terms)
			    (car (car divisors-terms))))))
		     (num-lp (fpf:add-terms
                              (fpf:mul-terms (fpf:negate-terms mq)
					     (car divisors-terms))
			      dividend-terms)
			     (list-with-substituted-coord
                              quotients-terms
                              i 
			      (fpf:add-terms mq (car qs-terms)))
			     remainder-terms)))
		  (else
		   (div-lp (+ i 1)
			   (cdr divisors-terms)
			   (cdr qs-terms)))))))))

(define (fpf:monomial-divides? m1 m2)
  (every <= (fpf:exponents m1) (fpf:exponents m2)))

(define (fpf:monomial-quotient m1 m2)
  (fpf:make-term (map int:- (fpf:exponents m1) (fpf:exponents m2))
		 (/ (fpf:coefficient m1) (fpf:coefficient m2))))

  
                    
                                                                     
      
                                                     
                                                               
                                         
            
                                                     

                    
                                                                     
      
                                                             
                                                       
                                         
                              
                                         

  

(define (fpf:s-poly g1 g2)
  (assert (and (not (zero? g1)) (not (zero? g2))))
  (let ((g1t (fpf:terms g1)) (g2t (fpf:terms g2)))
    (let ((m1 (car g1t)) (m2 (car g2t)))
      (let ((e1 (fpf:exponents m1)) (e2 (fpf:exponents m2)))
	(let ((d (map min e1 e2)))	;exponents of gcd(t1,t2)
	  (let ((es1 (map - e2 d)) (es2 (map - e1 d)))
	    (fpf:make-unsimp
	     (fpf:add-terms
	      (fpf:mul-terms
               (list (fpf:make-term es1
				    (fpf:coefficient m2)))
	       g1t)
	      (fpf:mul-terms
               (list (fpf:make-term es2
				    (- (fpf:coefficient m1))))
	       g2t)))))))))

  
         
                                                 
                               
     
                        

         
                                                      
                        

                                               
                                                                   
  

;;; Given a basis for an ideal makes a monic reduced basis that
;;; generates the same ideal.

;;; This algorithm is from Becker & Weispfenning, p203.

(define (fpf:reduction P)
  (let lp ((Q P))
    (let ((NQ
	   (filter (lambda (q) (not (zero? q)))
		   (map (lambda (p)
			  (cadr
                           (fpf:divide-multiple p
                                                (delete p
                                                        Q
                                                        simple:equal?))))
			Q))))
      (if (simple:equal? Q NQ)
	  (map fpf:monicize Q)
	  (lp NQ)))))

(define (fpf:monicize p)
  (if (zero? p)
      (error "Zero cannot be made monic -- fpf:monicize")
      (fpf:scale (/ 1 (fpf:coefficient (car (fpf:terms p)))) p)))


;;; F is a list of polynomials.  Returns a Grobner basis, such that
;;; the ideal generated by F is the same as the ideal generated by G.

;;; This algorithm is from Becker & Weispfenning, p214.

(define (fpf:grobner F)
  (let lp ((G F) (B (distinct-pairs F)))
    (if (null? B)
	G
	(let* ((g1g2 (car B))
	       (g1 (car g1g2))
	       (g2 (cadr g1g2))
	       (h (fpf:s-poly g1 g2))
	       (qsr (fpf:divide-multiple h G))
	       (h0 (cadr qsr)))
	  (if (zero? h0)
	      (lp G (cdr B))
	      (lp (list-union G (list h0))
		  (list-union (cdr B)
			      (map (lambda (x)
				     (list x h0))
				   G))))))))

;;; Tests a set of polynomials.  
;;;  Returns #t if it is a Grobner Basis, #f if not.

;;; This algorithm is from Becker & Weispfenning, p214.

(define (fpf:grobnertest G)
  (let lp ((B (distinct-pairs G)))
    (if (null? B)
	#t
	(let* ((g1g2 (car B))
	       (g1 (car g1g2))
	       (g2 (cadr g1g2))
	       (h (fpf:s-poly g1 g2))
	       (qsr (fpf:divide-multiple h G))
	       (h0 (cadr qsr)))
	  (if (zero? h0)
	      (lp (cdr B))
	      #f)))))

  
           
                                              
                        

          
                                                             
                        

                                                 
                              
                          
                                         
                  
          
                               


                                                 
                                              
           
        
                           
  

  
                                                 

                       
                 
             
                 
                           
                         
                    
                                    
                                        
                         
                  
           
                    
             
                                    
    
              
   

                                                 
                              
                          
                                         
                  
          
                               
  

;;; Starting from expressions...

(define-optionals* (grobner expressions (order scmutils:default-object))
  (define (several . exps) `(several ,@exps))
  (fluid-let ((fpf:>exponents?
	       (if (default-object? order)
		   fpf:graded>
		   order))
	      (fpf:operator-table
	       (cons `(several ,several)
		     fpf:operator-table))
	      (fpf:operators-known
	       (cons 'several fpf:operators-known)))
    (fpf:expression-> (cons 'several expressions)
		      (lambda (ps vs)
			(map (lambda (p) (fpf:->expression p vs))
                             (let ((result (fpf:grobner (cdr ps))))
                               (if *testing-grobner*
                                   (pp (fpf:grobnertest result)))
                               result))))))

(define *testing-grobner* #f)

  
                                             
                                                 
                          
                                         
                  
          
                               

                                             
                                               
                            
                          
                                         
                  
          
                              
                   

                                                           
                                     
                
                                        
                                   
               
                    
                               

                                                           
                                     
              
                            
                                        
                                   
               
                    
                              
                                           
  
	  
(define-optionals* (reduced-grobner expressions (order scmutils:default-object))
  (define (several . exps) `(several ,@exps))
  (fluid-let ((fpf:>exponents?
	       (if (default-object? order)
		   fpf:graded>
		   order))
	      (fpf:operator-table
	       (cons `(several ,several)
		     fpf:operator-table))
	      (fpf:operators-known
	       (cons 'several fpf:operators-known)))
    (fpf:expression-> (cons 'several expressions)
		      (lambda (ps vs)
			(map (lambda (p) (fpf:->expression p vs))
			     (let ((result
                                    (fpf:reduction
                                     (fpf:grobner (cdr ps)))))
                               (if *testing-grobner*
                                   (pp (fpf:grobnertest result)))
                               result))))))

  
                    
                                                   
                                    
             
                           
               
                        
                                        
  

  
                    
                                                       
                               
                                        
                                             
                           
      
              
              
               
              
                    
            
                             
                          
                     
           
                    
                             
                           
                    
       
              
                
                               
                            
                                
           
                              
                           
                     
                    
                             
                          
                     
                    
              
                          
                           
                            
              
                             
                           
                   
  

  
                    
                                             
                              
                           
                 
                               

                    
                                    
                                    
                           
                       

                    
                                 
                
                           
                 
                    


                    
                         
                    
                           
           
                            

            
                         
                    
                           
           
                  
               
                                  

                    
                        
                 
                   
                           
                        
                              
                        
                     
                                  
  

  
                    
                                                   
                                              
                             
               
                    
                           
  
