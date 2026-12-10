#lang racket
;; dsl.rkt uses macros to define rooms/game world in clearer syntax
;; essentially, helping world.rkt be defined in a more readable way

;; will need game.rkt definitions of new-room constructor, world struct and room-name for list
(require (only-in "game.rkt" new-room world room-name))
(provide make-world when-use room)

;; constructs world struct - converts list of rooms into a hash table keyed by room names
(define (make-world start goal rooms actions)
  (define room-table
    (for/hash ([r rooms])
      (values (room-name r) r)))    ;; for each room r in rooms, return the room-name for key (string) and the actual struct itself for value (r)
  (world room-table start goal actions)
)

;; macro "when-use" for defining actions
(define-syntax-rule  (when-use item target function)
  (list 'item 'target function)   ;; item and target become names/symbols, Racket won't look for objects
)

;; macro "room" for defining rooms with exits and items
;; format example: (room "Cave" "dark" (exits [east "Forest"]) (items lantern))
(define-syntax-rule (room name description 
  (exits [dir to] ...)
  (items thing ...)
  )
  
  (new-room name description
    (make-immutable-hash (list (cons 'dir to) ...))   ;; makes hash table from list of direction and location it goes to
    (list 'thing ...)   ;; makes item list
    )
)

