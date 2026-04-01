                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;         HashCONS
;;;  Apparently invented by Ershov 
;;;   (see CACM 1, 8, August 1958, pp. 3--6)
;;;  Re-introduced by E.Goto in 1974.

;;; Implementation by GJS and Taylor Campbell 2010,
;;;  improved by Taylor Campbell in 2011.
;;;  Further improved by Taylor Campbell(2014), 
;;;   using the new key-ephemeral type.
;;; Updated by GJS (2020).

;;; Given two arguments cons-unique returns a
;;; pair.  If exactly the same two arguments were
;;; previously combined with cons-unique it
;;; returns the same pair it returned the first
;;; time.

;; [scmutils-lispkit] stripped MIT declare form

;;; HashCONS needs a fancy key-ephemeral hash table!

(define (pair-eqv? u v)
  (and (eqv? (car u) (car v))
       (eqv? (cdr u) (cdr v))))

(define (pair-eqv-hash-mod key modulus)
  (fix:remainder
   (fix:xor (eqv-hash-mod (car key) modulus)
	    (eqv-hash-mod (cdr key) modulus))
   modulus))


;;; Now we can make the table.

(define the-cons-table
  ((hash-table-constructor
    (make-hash-table-type
     pair-eqv-hash-mod           ;hash-function
     pair-eqv?                   ;key=?
     #t                          ;rehash-after-gc?
     hash-table-entry-type:key-ephemeral ;entry-type
     ))))

(define cons-unique
  ;; MIT Scheme reuses a mutable "test pair" here via the real `cons`. In the
  ;; LispKit port, plain pairs are immutable, so that optimization leaks the
  ;; placeholder `(#f . #f)` into the hash-cons table. Allocate a fresh probe
  ;; pair instead and let the table return the pre-existing canonical pair when
  ;; one is already present.
  (lambda (x y)
    (let ((candidate (cons x y)))
      (hash-table/intern! the-cons-table
			  candidate
			  (lambda () candidate)))))

(define hash-cons cons-unique)

;;; This code copies a list structure, with all
;;;  conses uniquified.

(define (canonical-copy x)
  (define (recurse)
    (cons-unique (canonical-copy (car x))
		 (canonical-copy (cdr x))))
  (if (pair? x)
      (let ((v (hash-table/get the-cons-table
			       x
			       #f)))
	(or v (recurse)))
      x))


(define (list-unique . lst)
  (canonical-copy lst))

(define (append-unique l1 l2)
  (if (null? l1)
      l2
      (hash-cons (car l1)
		 (append-unique (cdr l1)
				l2))))

(define (map-unique p lst)
  (if (pair? lst)
      (hash-cons (p (car lst))
		 (map-unique p (cdr lst)))
      lst))

  
                  

           
                             
                  
                       
                                        
                      
                  
                                      
                                  
                                           
         
      

           
                      
                                     
                             
                       
                       
                       
                                               
                      
                             
                                           
                               
          
                  

            
                       
            

         
                          
          

            
                       
            

           
                                               
           

   
                                                


           
        
                                                        
           

   
                                                

             
          
  

;;; This code is hard to test.  The following
;;; should never return with (lose ...).
  
                      

                                                     
                                                          
                                                                           
                                                  
                          
                                                                             
                                                                             
                                                                             
                                                                             
                                                                              
                                                                              
                                                                              
                                                                              
                                                                              
                                                                              
                                                                              
                                                                              
                                                                              
                                                                              
    
  
