                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Possible expr:< bug fixed, but not the cause!

;;; So why isn't evolve simplifying sufficiently?
;;;  expr:< is the culprit?  Perhaps... 

(sort '(* -2 c1 c2 (expt x5 2) (expt (cos (+ x1 x2)) 2) (sin x1) (cos x1))
      expr:<)
  
                                                                   
  

(sort '(* -2 c1 c2 (expt x7 2) (sin x3) (cos x3) (expt (cos (+ x3 x4)) 2))
      expr:<)
  
                                                                   
  

;;; Mystery!  But note:

(expr:< '(expt (cos (+ x3 x4)) 2) '(sin x3))
        

(expr:< '(sin x3) '(expt (cos (+ x3 x4)) 2))
        

(expr:< '(expt x5 2) '(expt (cos (+ x1 x2)) 2))
        

(expr:< '(expt (cos (+ x1 x2)) 2) '(expt x5 2))
        

;;; EEP!  expr:< is certainly not a total order, as intended...

(expr:< 'x '(a b))
;Value: #f

;;; Bad bug! But of almost no consequence because
;;; expr:< is used in only one place: solve-utils.scm
;;; So this cannot be the cause of the problem, but I
;;; fixed it anyway.  GJS

;;; This was a wrong deduction.  There is no bug here!  I was confused.  GJS

;;; Apparently this bug was introcuced on May 24,2002 in the edit from
;;; express.scm.~17~ to express.scm.~18~.  I don't remember why I did this!
;;; GJS. 

  
                                                            

                               
                                
                                 
                               
                                   
                                                    
                                      
               

                               
                                
                                 
                               
                                   
                                                     
                                      

                                                                      
                                                                

                                                              
  



(stop-scmutils-print)
;Value: #[compiled-procedure 36 (scmutils/repl-write "custom-repl" #x2) #x1a #x2e038f2]

(define foo (make-x+dx 'x (make-differential-tag)))
;Value: foo

foo
;Value: (*diff* (() x) ((1) 1))

(pp (expression foo))
(make-differential-quantity (list (make-differential-term '() x) (make-differential-term '(1) 1)))
;Unspecified return value


(define bar
  (make-differential-quantity (list (make-differential-term '() x) (make-differential-term '(1) 1))))
;Unbound variable: x
;Quit!

(define bar
  (make-differential-quantity (list (make-differential-term '() 'x) (make-differential-term '(1) 1))))
;Value: bar

bar
;Value: (*diff* (() x) ((1) 1))
