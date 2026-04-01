                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;; [scmutils-lispkit] stripped MIT declare form

;;; Parse tokens of algebraic expressions.
;;;   Lambda and if-then-else and separators are 
;;;   treated like arithmetic operations.

(define (shunting-yard tokens)
  (define (token-case-1? op)
    (or (token-binop? op)
	(token-unop? op)))
	;(token-lambda? op)))
  (let shunt ((tokens tokens) (out-stack '()) (op-stack '()))
    (if (not (null? tokens))
        (let ((token (car tokens)))
          (cond ((or (token-number? token)
                     (token-var? token))		     
                 (shunt (cdr tokens)
                        (cons token out-stack)
                        op-stack))
		((token-expr? token)
		 (let ((new-body (shunting-yard (cdr token))))
		   (shunt (cdr tokens)
			(cons (make-expr-token new-body) out-stack)
			op-stack)))
                ((token-rparen? token)
                 (shunt (cdr tokens) out-stack (cons token op-stack)))
                ((token-case-1? token)
                 (do ((out-stack out-stack
                                 (cons (car op-stack) out-stack))
                      (op-stack op-stack (cdr op-stack)))
                     ((or (null? op-stack)
                          (not (token-case-1? (car op-stack)))
                          (>= (token-op-precedence token)
                              (token-op-precedence (car op-stack))))
                      (shunt (cdr tokens)
                             out-stack
                             (cons token op-stack)))))
                ;; Match parentheses
                ((token-lparen? token)
                 (do ((out-stack out-stack
                                 (cons (car op-stack) out-stack))
                      (op-stack op-stack (cdr op-stack)))
                     ((or (null? op-stack)
                          (token-rparen? (car op-stack)))
                      (shunt (cdr tokens)
                             out-stack
			     (cdr op-stack)))))
                (else (error "Unknown token type" token))))
        ;; Read all tokens, so empty the op-stack and interpret
        (append (reverse op-stack) out-stack))))
