#lang racket
;; uses dsl.rkt macros for clearer readability on game-world build

(require "dsl.rkt"
         (only-in "game.rkt" state-room unlock))
(provide game-world)

(define game-world
  (make-world
   "Cave"            ; start
   "Treasure Room"   ; goal

   ;; rooms
   (list
    (room "Cave" "A damp, dark cave. Light comes in from the east."
          (exits [east "Forest"])
          (items lantern))

    (room "Forest" "Tall pine trees. The cave is west, a strange hallway is north."
          (exits [west "Cave"] [north "Hallway"])
          (items rusty-key))

    (room "Hallway" "A dusty hallway. There's a locked door to the north."
          (exits [south "Forest"])
          (items))

    (room "Treasure Room" "Gold coins piled to the ceiling!"
          (exits [south "Hallway"])
          (items gold)))

   ;; actions and their functions
   ;; returns new state and message
   ;; ;; runs at start of compile and store in game-world-actions -> parser will read "rusty key" and "door" from user -> engine will lookup world-actions
   (list
    (when-use rusty-key door
      (λ (st)
        (if (equal? (state-room st) "Hallway")
            (values (unlock st "Hallway" 'north "Treasure Room")
                    "The door creaks open. You can go north now.")
            (values st "There's no door here.")))))))