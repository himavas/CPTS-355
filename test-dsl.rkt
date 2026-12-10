#lang racket
(require "dsl.rkt" (except-in "game.rkt" room))

(define fake-room-1 (new-room "Cave" "dark" (hash) '() )) 
(define fake-room-2 (new-room "Forest" "trees" (hash) '() )) 

(define w (make-world "Cave" "Forest" (list fake-room-1 fake-room-2) '() ))

;; testing whether the rooms table of w has count of 2
(define room-table (world-rooms w))
(displayln (hash-count room-table))

;; testing whether the "Cave" room is in room-table
(define looked-up-room (hash-ref room-table "Cave"))
(displayln (room-name looked-up-room))

;; testing when-use macro, should return list
(define test-action (when-use rusty-key door "function"))
(displayln test-action)

;; testing the room macro uses new-room function correctly
(define macro-room
    (room "Cave" "dark" (exits [east "Forest"] [north "Hallway"]) (items lantern key)))
(displayln (room-name macro-room))
(displayln (room-exits macro-room))
(displayln (room-items macro-room))