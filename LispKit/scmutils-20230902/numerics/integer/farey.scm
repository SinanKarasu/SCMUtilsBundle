                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;             Farey trees aka Stern-Brocot trees

;;; In a Farey tree each level is constructed by adjoining the
;;; mediants of the elements of the previous level into the previous
;;; level.  Because the mediants are always between the given
;;; fractions the levels are ordered if the first one is ordered.

(define (mediant m1/n1 m2/n2)
  (/ (+ (numerator m1/n1) (numerator m2/n2))
     (+ (denominator m1/n1) (denominator m2/n2))))

(define Farey (lambda (lo hi) (lambda (n)
  (let nlp ((n n))
    (if (int:= n 1)
	(list lo hi)
	(let llp ((in (nlp (int:- n 1)))
		  (out '()))
	  (if (null? (cdr in))
	      (reverse (cons (car in) out))
	      (llp (cdr in)
		   (cons (mediant (car in) (cadr in))
			 (cons (car in) out))))))))))

  
               
             

               
                 

               
                         

               
                                         

               
                                                                         

   


                                          

                                 
                                     

  

;;; Each Farey tree level satisfies the following by construction.

(define (Farey-check sequence)
  (let lp ((n (length sequence)) (s sequence))
    (cond ((< n 3) 'ok)
	  ((= (mediant (car s) (caddr s)) (cadr s))
	   (lp (- n 1) (cdr s)))
	  (else 'lose))))

  
                              
          
  

;;; The Farey sequence of level n is the ordered list of fractions
;;; between 0 and 1 that have no denominators greater than n.

(define (Farey-sequence n)
  (filter (lambda (p/q) (not (> (denominator p/q) n)))
	  ((Farey 0 1) n)))

  
                  
                                                 

                  
                                                         

                  
                                                                                 
  	    


;;; The full Farey sequence is useful for understanding the
;;; convergents of continued fractions.  For any irrational the
;;; convergents are the closest numbers on the full Farey sequences.

(define (full-Farey-sequence n)
  (filter (lambda (p/q) (not (> (denominator p/q) n)))
	  ((Farey (make-rational 0 1) (make-rational 1 0)) n)))


;;; Even though the Farey sequence is derived by deleting members from
;;; a Farey tree level the Farey sequence satisfies the following:

  
                                
          

                                 
          

                                     
  

;;; In the limit as n->infinity the length of the nth Farey sequence is

(define (Farey-length n)
  (* (/ 3 (square pi)) (square n)))

  
                            
             

                 
                          

            
  

;;; Of course, the computation of the nth Farey sequence by filtering
;;; the nth level of the Farey tree is horribly inefficient.  There
;;; are better ways of computing the nth Farey sequence:

(define (Farey-sequence n)
  (let ((m (+ n 1)))
    (sort (a-reduce list-union
		    (map (lambda (q)
			   (a-reduce list-union
				     (map (lambda (p)
					    (if (> p q) '() (list (/ p q))))
					  (iota m))))
			 (cdr (iota m))))
	  <)))

(define (Lamothe-simplicity m/n)
  (/ 1 (* (numerator m/n) (denominator m/n))))

  

                                                                 
                                                                  

        
                              
                                                        
         

        
                              
                                                        
         

        
                              
                                                         
         
  

;;; Given m/n to constuct its binary representation in the full Farey
;;; tree from 0 to infinity: 
;;;  ((Farey (make-rational 0 1) (make-rational 1 0)) n).


(define (Farey-encode m/n)
  (let lp ((m (numerator m/n))
	   (n (denominator m/n)))
    (cond ((int:= m n) '())
	  ((int:< m n)
	   (cons 'L (lp m (int:- n m))))
	  (else
	   (cons 'R (lp (int:- m n) n))))))

  
                  
                 

                  
                 
  

;;; For looking at the places of reals in the tree.

(define (Farey-encode-real x maxlevel)
  (cond ((or (= x 1) (int:= maxlevel 0)) '())
	((< x 1)
	 (cons 'L
	       (Farey-encode-real (/ x (- 1 x))
				  (int:- maxlevel 1))))
	(else
	 (cons 'R
	       (Farey-encode-real (- x 1)
				  (int:- maxlevel 1))))))

  
                          
                 

                         
                                                 

                           
                                                 
  

(define (Farey-decode L/R-list)
  (let lp ((lst L/R-list)
	   (low (make-rational 0 1))
	   (hi  (make-rational 1 0)))
    (let ((x (mediant low hi)))
      (cond ((null? lst)
	     x)
	    ((eq? (car lst) 'L)
	     (lp (cdr lst) low x))
	    (else 
	     (lp (cdr lst) x hi)))))

  
                                 
           

                                 
           


                                         

                                        
               
  

;;; The Farey encodings are closely related to the continued
;;; fractions.  For example, the continued fraction for pi is:
;;;  <3 7 15 1 292 ...>.          
;;; Its Farey encoding is:
;;;  (R^3 L^7 R^15 L^1 R^292 ... )