#lang racket
;; check.rkt — looks for mistakes in the world before the game starts,
;; like an exit that goes to a room that doesn't exist.

(require "game.rkt")
(provide check-world)

;; Gives back a list of problems. An empty list means everything is fine.
(define (check-world w)
  (define rooms (world-rooms w)) ;; creates local variable binding for the hash table of world rooms

  (define (missing? name)
    (not (hash-has-key? rooms name))) ;; Hash key checker

  ;; go through every exit of every room and keep the broken ones
  (define bad-exits
    (for*/list ([r (hash-values rooms)] ;; 'r' is a room struct that gets parsed one at a time 
                [to (hash-values (room-exits r))];; `to` is one destination room name from `r`'s exits
                #:when (missing? to)) ;;Is this specific value "room name aka key" missing in the room to go, does the exit exist without the room
                ;;if not keep the exit that exists without a lookup key
      (format "~a has an exit to ~a, which doesn't exist." (room-name r) to))) ;; example "cave exits to forest does forest" does forest key exist in the hashes
  ;; for*/list nests all keys so each value can be checked properly
  (append (if (missing? (world-start w)) (list "The start room doesn't exist.") '())
          (if (missing? (world-goal w))  (list "The goal room doesn't exist.")  '())
          bad-exits)) ;; Appends the error messages onto the running error message creating a long line of all errors within world file
