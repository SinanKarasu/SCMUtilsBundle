                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;; Client:

(define mechanics-port 9807)

(define-optionals* (client-connect (host scmutils:default-object) (port scmutils:default-object))
  (let ((client (create-rpc-client))
	(port (if (default-object? port) mechanics-port port))
	(address (if (default-object? host) (host-address-any) host)))
    (connect-rpc-client client port address)
    client))

(define (client-disconnect client)
  (disconnect-rpc-client client))

(define (client-access-service client service-id password)
  ((bind-rpc-call client "access-thing")
   service-id password))


  
          
                                      

                                                           
              

             
                                             
             

           
                                                  
           

                 
                                                                         

                           
           

                
         

            
                                                  
            

                
         

                 
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
      

                            
           

                
         

                 
         

                                                    
                               

                          
  