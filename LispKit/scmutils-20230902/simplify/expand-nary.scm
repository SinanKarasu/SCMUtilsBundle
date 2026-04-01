                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

  
                        
                   
              
                                 
         
                                       
                                 
         
                                       
                                 
         
                                       
                                 
         
                                      
     
  

;;; MIT/GNU Scheme ordering
(define expand-nary
  (rule-system
   ( (+ (? a) (? b) (? c) (?? d))
     (reduce (lambda (x y) `(+ ,x ,y))
             0
             (cons* a b c d)) )
  ( (* (? a) (? b) (? c) (?? d))
    (reduce (lambda (x y) `(* ,x ,y))
            0
            (cons* a b c d)) )
   ( (- (? a) (? b) (? c) (?? d))
     none
     (- (: a) (+ (: b) (: c) (:: d))) )
   ( (/ (? a) (? b) (? c) (?? d))
     none
     (/ (: a) (* (: b) (: c) (:: d))) )
   ))

  

    
             
                    
                               



    
             
                                                                    
        
                                                                     
                                                    
                                                     
                                                                
                                                                       
  