                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  


(define *scmserver* (create-rpc-server))

; id symbol, salt, password hash, procedure

(define mechanics-port 9807)
(define mechanics-salt "NaCl")
(define mechanics-salted-key "\\d�y{;\211Ҵ\214[\030�\222u\v")

(define *scmserver-service-table*
  `(
    (new-env   ,mechanics-salt ,mechanics-salted-key
	       ,(lambda ()
		  (extend-top-level-environment
			  (access generic-environment
				  scmutils-base-environment))))
    (eval      ,mechanics-salt ,mechanics-salted-key
	       ,eval)
    ))


(define (scmserver-accessor requested-thing-id password)
  (let ((thing-record (assoc requested-thing-id *scmserver-service-table*)))
    (if (not thing-record)
	(error 'unknown-service-id requested-thing-id)
	(let* ((salt (cadr thing-record))
	       (salted-pw (string-append mechanics-salt password))
	       (salted-hash (md5-string salted-pw)))
	  (if (string=? salted-hash (caddr thing-record))
	      (cadddr thing-record)
	      (begin
		(sleep-current-thread 1000)
		(error 'unauthorized)))))))

(register-rpc-procedure *scmserver* "access-thing" scmserver-accessor)


(define-optionals* (server-start (address scmutils:default-object) (port scmutils:default-object))
  (let ((port (if (default-object? port) mechanics-port port))
	(address (if (default-object? address) (host-address-any) address)))
    (cd "/usr/local/scmutils/null")
    (write-line "About to start rpc server")
    (start-rpc-server *scmserver* port address)
    (write-line "Started rpc server")
    (block-indefinitely)
    (write-line "Unblocked")))

(define (server-stop)
  (stop-rpc-server *scmserver*))


  
          
                                      

                                                           
              

             
                                             
             

           
                                                  
           

                 
                                                                         

                           
           

                
         

            
                                                  
            

                
         

                 
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
      

                            
           

                
         

                 
         

                                                    
                               
  