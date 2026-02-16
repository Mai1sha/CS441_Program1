#lang racket
(require racket/match)

(displayln "Welcome to my Program 1")
;;constant folding
(define (fold-constants expr) ;;a function named fold-constants with variable/parameter expr
  (cond ;;condition 
    [(number? expr) expr] ;;if a number, return it    
    [(symbol? expr) expr] ;;if a symbol, return it
    [(and (list? expr) (= (length expr) 3)) ;;check if a list with 3 things
     (match expr
       [(list operator a b)
        
        (define fa (fold-constants a))
        (define fb (fold-constants b))
        ;;if a b are numbers, compute it
        (if (and (number? fa) (number? fb))
            (match operator ;;match operator matches the operators so compute
              ['+ (+ fa fb)]
              ['- (- fa fb)]
              ['* (* fa fb)]
              ['/ (if (= fb 0) (list operator fa fb) (/ fa fb))])
            
            (list operator fa fb))])]
     ;;if does not match, return expr
    [else expr]))

;;algebraic identities
(define (reduce-identities expr) ;;define a function named reduce-identities with variab;e/parameter expr
  (cond
    ;;same as func. 1
    [(number? expr) expr]   
    [(symbol? expr) expr]  
    
    [(and (list? expr) (= (length expr) 3)) ;;see if it's a list with length 3
     (match expr 
       [(list op a b)
        (define ra (reduce-identities a))
        (define rb (reduce-identities b))
        ;;algebraic identities operation
        (match (list op ra rb)
          [(list '+ x 0) x]      
          [(list '+ 0 x) x]      

          [(list '* x 1) x]     
          [(list '* 1 x) x]      

          [(list '* _ 0) 0]      
          [(list '* 0 _) 0]              
          [else (list op ra rb)])])] ;;if not, keep as it is
    [else expr]))

;;final simplification
;;this one just calls previous functions to simplify till last
(define (simplify expr)
  (define next
    (reduce-identities (fold-constants expr)))  

  (if (equal? next expr)
      next                 
      (simplify next)))   

;;(fold-constants '(+ 2 3))            ; 5
;;(fold-constants '(+ x (* 2 3)))      ; '(+ x 6)
;;(fold-constants '(/ 10 0))
;;(fold-constants '(+ 2 3))              ; 5
;;(fold-constants '(+ x (* 2 3)))        ; '(+ x 6)
;;(fold-constants '(* (+ 2 2) (+ 3 1)))  ; '16
;;(*(+ 5 5) 0) 
    
