#lang racket
;Ejercicio 1
;Contar elementos de una lista

(define (contar-positivos lst)
  (length (filter (lambda (x) (> x 0)) lst)))

(displayln (contar-positivos '(3 -2 7 0 -5 9))) 

;Ejercicio 2
;Generar lista de cuadrados pares
(define (cuadrados-pares lst)
  (filter even? (map (lambda (x) (* x x)) lst)))

(displayln (cuadrados-pares '(1 2 3 4 5 6 7 8))) 

;Ejercicio 3
;Calcular el factorial de un número
(define (factorial n)
  (if (= n 0)
      1
      (* n (factorial (- n 1)))))

(displayln (factorial 5)) 

;Ejercicio 4
;Calcular el cubo de una lista de números

(define (cubos-lista lst)
  (map (lambda (x) (* x x x)) lst))

(displayln (cubos-lista '(2 3 4))) 

;Ejercicio 5
;Sumar todos los elementos impares de una lista

(define (suma-impares lst)
  (foldl + 0 (filter odd? lst)))

(displayln (suma-impares '(1 2 3 4 5 6 7))) 

;Ejercicio 6
;Determinar si una lista contiene números negativos

(define (contiene-negativos? lst)
  (ormap (lambda (x) (< x 0)) lst))

(displayln (contiene-negativos? '(5 9 -3 2))) 

;Ejercicio 7
;Suma acumulada de una lista usando foldl

(define (suma-acumulada lst)
  (reverse
   (foldl (lambda (x acc)
            (cons (+ x (if (null? acc) 0 (car acc))) acc))
          '()
          lst)))

(displayln (suma-acumulada '(1 2 3 4))) 

;Ejercicio 8
;Concatenar cadenas de texto en una lista usando foldr

(define (concatenar-cadenas lst)
  (foldr string-append "" lst))

(displayln (concatenar-cadenas '("Hola" " " "Mundo"))) 

;Ejercicio 9
;Generar el doble de los números mayores a 5 usando map y filter

(define (doble-mayores-a-cinco lst)
  (map (lambda (x) (* 2 x))
       (filter (lambda (x) (> x 5)) lst)))

(displayln (doble-mayores-a-cinco '(3 6 8 2 10))) 

;Ejercicio 10
;Invertir el orden de una lista usando foldl

(define (invertir-lista lst)
  (foldl (lambda (x acc) (cons x acc)) '() lst))

(displayln (invertir-lista '(1 2 3 4))) 

;Ejercicio 11
;Aplicar una función a cada elemento de una lista (función como parámetro)
(define (aplicar-funcion f lst)
  (map f lst))

; Definimos la función cuadrado
(define (cuadrado x)
  (* x x))

(displayln (aplicar-funcion cuadrado '(1 2 3 4))) 

;Ejercicio 12
;Calcular el promedio de los números mayores a 5 usando map, filter y foldl

(define (promedio-mayores-a-cinco lst)
  (let* ([mayores (filter (lambda (x) (> x 5)) lst)]
         [suma (foldl + 0 mayores)]
         [cantidad (length mayores)])
    (if (> cantidad 0)
        (exact->inexact (/ suma cantidad))
        0)))

(displayln (promedio-mayores-a-cinco '(3 8 10 4 9 2 7)))