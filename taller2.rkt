#lang racket

; ejercicio 1
(define (contar-enteros lista)
(length (filter (lambda (x) (> x 0)) lista) ))
(display "ejercicio 1: ")
(displayln(contar-enteros '(3 -2 7 0 -5 9)))

;ejercicio 2
(define (cuadradosp lista)
(map (lambda (x) (* x x)) (filter even? lista) ))
(display "ejercicio 2: ")
(displayln(cuadradosp '(1 2 3 4 5 6 7 8)))

;ejercicio 3
(define (factorial n)
(if (= n 0) 1 
(* n (factorial (- n 1)))))
(display "ejercicio 3: ")
(displayln(factorial 5))

;ejercicio 4
(define (alcubo lista)
(map (lambda (x) (* (* x x) x)) lista))
(display "ejercicio 4: ")
(displayln(alcubo '(2 3 4)))


;ejercicio 5
(define (sumar-impares lista)
(foldl + 0 (filter odd? lista )))
(display "ejercicio 5: ")
(displayln(sumar-impares '(1 2 3 4 5 6 7)))

;ejercicio 6
(define (tieneneg lista)
(ormap (lambda (x) (< x 0)) lista))
(display "ejercicio 6: ")
(displayln(tieneneg  '(5 9 -3 2)))


;ejercicio 7
(define (sumas lista)
  (reverse
    (foldl (lambda (x acc)
             (cons (+ x (if (null? acc) 0 (first acc))) acc))
           '()    
           lista)))
(display "ejercicio 7: ")
(displayln (sumas '(1 2 3 4)))

;ejercicio 8
(define (cadenas listastr)
(foldl string-append " " (reverse listastr) ))
(display "ejercicio 8: ")
(displayln (cadenas '("Hola" " " "Mundo")))

;ejercicio 9
(define (doble lista)
(map (lambda (x) (* x 2)) (filter (lambda (x) (> x 5)) lista)))
(display "ejercicio 9: ")
(displayln(doble '(3 6 8 2 10)))

;ejercicio 10
(define (rever lista)
(foldl (lambda (x acc)
           (cons x acc))
         '()
         lista))
(display "ejercicio 10: ")
(displayln(rever '(1 2 3 4)))

;ejercicio 11
(define (recibo f lista)
(map f lista))
(display "ejercicio 11: ")
(displayln(recibo (lambda (x) (* x x)) '(1 2 3 4)))

;ejercicio 12
(define (promedio-mayorque lista)
(exact->inexact ( / (foldl + 0 (filter (lambda (x) (> x 5) ) lista)) (length (filter (lambda (x) (> x 5) ) lista)))))
(display "ejercicio 12: ")
(displayln(promedio-mayorque '(3 8 10 4 9 2 7)))