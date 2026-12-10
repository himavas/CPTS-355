#lang racket

(provide (struct-out cmd)
         (struct-out room)
         (struct-out world)
         (struct-out state)
         unlock)

;; a command the player typed.
;; example- (cmd 'take 'lantern #f)  or  (cmd 'use 'rusty-key 'door)
(struct cmd (verb object target) #:transparent)

;; one room.
;; exits = a table like  north -> "Forest"
;; items = a list like   '(lantern)
;; (#:prefab just means Racket can save it to a file and read it back.)
(struct room (name desc exits items) #:prefab #:constructor-name new-room)

;; the whole game.
;; rooms   = a table like  "Cave" -> the Cave room
;; actions = a list of (item target function), e.g. what happens when you use the rusty key on the door
(struct world (rooms start goal actions) #:transparent)

;; everything that changes while you play. we never change it. each turn makes a brand new state.
(struct state (room inventory rooms) #:prefab)

;; make a new state where a room has one more exit (used to open doors).
(define (unlock st which-room dir to)
  (define r (hash-ref (state-rooms st) which-room))
  (define opened (new-room (room-name r)
                           (room-desc r)
                           (hash-set (room-exits r) dir to)   ; add the exit
                           (room-items r)))
  (state (state-room st)
         (state-inventory st)
         (hash-set (state-rooms st) which-room opened)))
