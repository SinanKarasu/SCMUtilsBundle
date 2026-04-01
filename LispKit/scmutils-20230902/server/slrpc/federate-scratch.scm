                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


;; [scmutils-lispkit] stripped MIT declare form
 
;(load "slrpc")
(load "slrpc-cps")
;(load "../propagator/propagator-bleeding3/support/load.scm")
;(load-relative-compiled "slrpc")


(define *federated-id*
  (string->number (get-environment-variable "SLRPC_FEDERATED_ID")))

(define *federated-port*
  (string->number (get-environment-variable "SLRPC_FEDERATED_PORT")))
  

(define remote-eval #f)

(define (start-master)
  (define thread-targets '())
  (define server-lock (make-lock))

  (define (wait-as-thread eval-proc)
	(let ((message-target (make-message-target)))
	  (with-lock server-lock
				 (lambda () 
				   (set! thread-targets (cons message-target thread-targets))))
	  (fluid-let ((remote-eval eval-proc));(lambda args (pp `(calling ,eval-proc on ,args))
										;	   (apply eval-proc args))))
		(wait-apply message-target))
	  (with-lock server-lock
				 (lambda () 
				   (set! thread-targets (delq message-target thread-targets))))))

  (define server (create-rpc-server))
  (register-rpc-procedure server "wait-as-thread" wait-as-thread)
  (start-rpc-server server *federated-port* (host-address-loopback))
  (list server (lambda () thread-targets)))

(define (connect-to-master) 
  (define client (create-rpc-client))
  (connect-rpc-client client *federated-port* "localhost")
  (define wait-as-thread (bind-rpc-call client "wait-as-thread"))
  (wait-as-thread (lambda (expr) (eval expr user-initial-environment))))

(define (wait-apply target)
  (let* ((message (wait-message target))
		 (cmd (car message)))
	(if (eq? cmd 'apply)
		(begin
		  ((cdr message))
		  (wait-apply target))
		(if (eq? cmd 'die)
			'terminated
			(error 'unrecognized-apply-message)))))

(define (send-apply-async target thunk)
  (let ((reply-target (make-message-target)))
	(send-message
	 target 
	 (cons 'apply
		   (lambda ()
			 (call-with-current-continuation
			  (lambda (k)		
				(send-message reply-target
							  (cons 'ok
									(with-error-filter
									 (lambda (condition)
									   (send-message reply-target condition)
									   (k condition))
									 thunk))))))))
	(lambda ()
	  (let ((reply (wait-message reply-target)))
		(set! reply-target #f) ; Should be unnecessary!!
							   ; But, helps prevent cryptic memory leaks thru interpreter.
		(if (and (pair? reply) (eq? (car reply) 'ok))
			(cdr reply)
			(begin
			  (signal-condition reply)
			  (standard-error-handler reply)))))))

(define (send-apply target thunk)
  ((send-apply-async target thunk)))

(define (map-threads func . arglist)
  (let ((delayed-replies
		 (apply map
				(cons
				 (lambda (target . args)
				   (send-apply-async target (lambda () (apply func args))))
				 (cons
				  ((second master))
				  arglist)))))				 
	(map apply delayed-replies)))


(define (eval-each-thread expr)
  (map-threads
   (lambda () (remote-eval expr))))

(define master #f)

(if (= *federated-id* 0)
	(set! master (start-master))
	(with-error-filter
	 (lambda (condition)
	   (pp `(error on ,*federated-id*))
	   (pp condition)
	   (stack-trace (condition/continuation condition) console-i/o-port)
	   (%exit))
	 connect-to-master))



; this serves no purpose except to work around the REPL/GC issue:
(define (synchronous-punt thunk)
  (let ((target (make-message-target)))
	(spawn 
	 (lambda () 
	   (send-message target (thunk))))
	(wait-message target)))

  
                                                                                                                                                                                                                                                   
              
              
              
              
              
              
              
              
              
              
              
              
                         

                                                                                                                                                                                                                                  
              
               
              
               
               
               
               
               
               
               
               
               
                         

  



             


  
                                                  
                                    
                           
                                                      
                                              
  

            
                   
                 
                                                                   
         
            

                                                                        
                                             

  

; this cross-thread nonsense is really obnoxious, as is having to eval everything
; and string it together. what can be done better?
; can lambdas check what thread they're running on and proxy to the correct one if
; incorrect? can all session operations proxy themselves in such a manner?
; (maybe this requires a threading model where the session threads behave
; like workers? or maybe the messages to run the lambdas and such can be queued
; to the ordinary blocking read alert target?) that kind of prevents parallel
; invocation, though.




  

                                                         

                                                                                                                                                                   
               

                                                               
                            

                                                                  
                                                                   
                                                                      
                                                                     
           

                                                                 
                                                                     
                                                                 
      
                                                             


                                                                
                                   

            
                                 
                                             
                                 
                                
                  
                           



                                      
                                                                               
                                                                               
                                                                               
                                                                               
                                                                       
                                                        
                                                                               
                                                                               
                                                                  
                                                                               
                                                                        
                                                                               
                                                                               
                                                                               
                                                                               
                                                                               

  


; todo add rpc-proto-wallp to slrpc
