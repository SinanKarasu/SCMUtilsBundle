                 

                                                             
                                                             
                                                             
                                                
                                                 

                                  

                                                                    
                                                                    
                                                                     
                               

                                                                   
                                                          
                                                                 
                                        

                                                                 
                                                           
                                                                     
    

  

;;;;           Most General Generic-Operator Dispatch

;; [scmutils-lispkit] stripped MIT declare form

;;; Generic-operator dispatch is implemented here by a discrimination
;;; list, where the arguments passed to the operator are examined by
;;; predicates that are supplied at the point of attachment of a
;;; handler (by ASSIGN-OPERATION alias DEFHANDLER).

;;; To be the correct branch all arguments must be accepted by the
;;; branch predicates, so this makes it necessary to backtrack to find
;;; another branch where the first argument is accepted if the second
;;; argument is rejected.  Here backtracking is implemented using #f
;;; as a failure return, requiring further search.  A success is
;;; consummated by calling the WIN procedure.

;;; The discrimination list has the following structure: it is a
;;; possibly improper alist whose "keys" are the predicates that are
;;; applicable to the first argument.  If a predicate matches the
;;; first argument, the cdr of that alist entry is a discrimination
;;; list for handling the rest of the arguments.  If a discrimination
;;; list is improper, then the cdr at the end of the backbone of the
;;; alist is the default handler to apply (all remaining arguments are
;;; implicitly accepted).

(define-optionals* (make-generic-operator arity (name scmutils:default-object) (default-operation scmutils:default-object))
  (let ((record (make-operator-record arity)))
    (define (find-branch tree arg win)
      (cond ((discrimination-tree? tree)
             (let loop ((entries (tree-entries tree)))
               (cond ((pair? entries)
                      (or (and ((caar entries) arg)
                               (win (cdar entries)))
                          (loop (cdr entries))))
                     ((tree-default tree) (tree-default tree))
                     (else #f))))
            ((null? tree) #f)
            (else tree)))
    (define (identity x) x)
    (define (dispatch-target branch)
      (if (discrimination-tree? branch)
          (tree-default branch)
          branch))
    (define (find-handler arguments)
      (let loop ((tree (operator-record-tree record))
                 (args arguments))
        (find-branch tree (car args)
          (if (pair? (cdr args))
              (lambda (branch) (loop branch (cdr args)))
              dispatch-target))))
    (define (operator . arguments)
      (if (not (acceptable-arglist? arguments arity))
          (error:wrong-number-of-arguments
           (if (default-object? name) operator name) arity arguments))
      (apply (find-handler arguments) arguments))

    (set-operator-record! operator record)
    (if (not (default-object? name))
        (set-operator-record! name record))

    (set! default-operation
      (if (default-object? default-operation)
          (named-lambda (no-handler . arguments)
            (error "Generic operator inapplicable:"
                   (if (default-object? name) operator name)
                   arguments))
          default-operation))
    (assign-operation operator default-operation)

    operator))

(define *generic-operator-table*
  (make-eq-hash-table))

(define (get-operator-record operator)
  (hash-table/get *generic-operator-table* operator #f))

(define (set-operator-record! operator record)
  (hash-table/put! *generic-operator-table* operator record))

(define (make-discrimination-tree entries default)
  (vector entries default))

(define (discrimination-tree? tree)
  (vector? tree))

(define (tree-entries tree)
  (vector-ref tree 0))

(define (tree-default tree)
  (vector-ref tree 1))

(define (normalize-tree tree)
  (cond ((discrimination-tree? tree) tree)
        ((null? tree) (make-discrimination-tree '() #f))
        (else (make-discrimination-tree '() tree))))

(define (tree-with-entries tree entries)
  (make-discrimination-tree entries (tree-default tree)))

(define (tree-with-default tree default)
  (make-discrimination-tree (tree-entries tree) default))

(define (replace-tree-entry entries key new-branch)
  (let loop ((rest entries))
    (cond ((null? rest)
           (list (cons key new-branch)))
          ((eq? (caar rest) key)
           (cons (cons key new-branch) (cdr rest)))
          (else
           (cons (car rest) (loop (cdr rest)))))))

(define (make-operator-record arity)
  (vector arity (make-discrimination-tree '() #f)))

(define (operator-record-arity record) (vector-ref record 0))
(define (operator-record-tree record) (vector-ref record 1))
(define (set-operator-record-tree! record tree) (vector-set! record 1 tree))

(define (acceptable-arglist? lst arity)
  (let ((len (length lst)))
    (and (fix:<= (procedure-arity-min arity) len)
         (or (not (procedure-arity-max arity))
             (fix:>= (procedure-arity-max arity) len)))))

(define (assign-operation operator handler . argument-predicates)
  (let ((record (get-operator-record operator))
        (arity (length argument-predicates)))
    (if record
        (begin
          (if (not (<= arity (procedure-arity-min
                              (operator-record-arity record))))
              (error "Incorrect operator arity:" operator))
          (set-operator-record-tree!
           record
           (bind-in-tree
            argument-predicates
            handler
            (operator-record-tree record))))
        (error "Assigning a handler to an undefined generic operator"
               operator)))
  operator)

(define defhandler assign-operation)

(define (bind-in-tree keys handler tree)
  (let ((node (normalize-tree tree)))
    (if (pair? keys)
        ;; There are argument predicates left.
        (let* ((key (car keys))
               (entries (tree-entries node))
               (entry (assq key entries))
               (branch (if entry (cdr entry) '()))
               (new-branch (bind-in-tree (cdr keys) handler branch)))
          (tree-with-entries
           node
           (replace-tree-entry entries key new-branch)))
        ;; Ran out of argument predicates.
        (begin
          (if (tree-default node)
              (warn "Replacing a default handler:" (tree-default node) handler))
          (tree-with-default node handler)))))

  
                                            
                                                 

                                                        

                              
                 

                                   
                              
                                       

                                   
                              
                                                         

                                   
                              
                        
                                          
                 

                              
                              
                                    
                                          
                 

                              
                              
                                    
                                                      
    
               

                                    
                                                                

                                         
                                                            

                                          
                              
                                
                                    
                                                                  
    
               
  
