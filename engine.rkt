#lang racket
;; engine.rkt — the game rules.
;; step takes a world, a state and a cmd, and returns TWO things:
;;   a brand new state, and a message to print.
;; Nothing is ever changed in place. Every turn builds new structs.

(require "game.rkt")
(provide new-game won? describe current-room step)

;; ---------- small helpers ----------

;; start a new game: player starts in the world's start room with nothing.
(define (new-game w)
  (state (world-start w) '() (world-rooms w)))

;; the room the player is standing in (rooms live in the STATE, not the world,
;; because doors can open and items can move).
(define (current-room st)
  (hash-ref (state-rooms st) (state-room st)))

;; did the player reach the goal room?
(define (won? w st)
  (equal? (state-room st) (world-goal w)))

;; 'rusty-key -> "rusty key" (for printing)
(define (pretty item)
  (string-replace (symbol->string item) "-" " "))

;; '(lantern rusty-key) -> "lantern, rusty key"
(define (pretty-list items)
  (string-join (map pretty items) ", "))

;; the text shown when you enter a room or type "look".
(define (describe st)
  (define r (current-room st))
  (define exits (sort (map symbol->string (hash-keys (room-exits r))) string<?))
  (string-append
   (room-name r) "\n"
   (room-desc r) "\n"
   "Exits: " (if (null? exits) "none" (string-join exits ", ")) "\n"
   (if (null? (room-items r))
       "You see nothing useful here."
       (string-append "You see: " (pretty-list (room-items r))))))

;; ---------- building new states ----------

;; a copy of room r with new items (the old room is untouched).
(define (room-with-items r items)
  (new-room (room-name r) (room-desc r) (room-exits r) items))

;; a copy of the state with one room swapped out.
(define (state-with-room st r)
  (state (state-room st)
         (state-inventory st)
         (hash-set (state-rooms st) (room-name r) r)))

;; take or drop an item: builds a new room AND a new inventory.
;; which = 'take (room -> inventory)   or   'drop (inventory -> room)
(define (move-items st item which)
  (define r (current-room st))
  (define inv (state-inventory st))
  (case which
    [(take)
     (state (state-room st)
            (cons item inv)
            (hash-set (state-rooms st)
                      (room-name r)
                      (room-with-items r (remove item (room-items r)))))]
    [(drop)
     (state (state-room st)
            (remove item inv)
            (hash-set (state-rooms st)
                      (room-name r)
                      (room-with-items r (cons item (room-items r)))))]))

;; ---------- actions stored in the world ----------

;; actions look like (item target function), made by the when-use macro.
;; returns the function, or #f if there's no action for that item + target.
(define (find-action w item target)
  (for/first ([a (world-actions w)]
              #:when (and (eq? (first a) item)
                          (eq? (second a) target)))
    (third a)))

;; ---------- the rules ----------

(define help-text
  (string-append "Commands: go <dir> (or n/s/e/w), look, inventory, take <item>,\n"
                 "drop <item>, use <item> on <thing>, save, load, quit, help"))

;; (step world state cmd) -> (values new-state message)
(define (step w st c)
  (match c
    [(cmd 'go dir _)
     (define dest (hash-ref (room-exits (current-room st)) dir #f))
     (cond
       [(not dest)
        (values st "You can't go that way.")]
       [(not (hash-has-key? (state-rooms st) dest))
        (values st "That way leads nowhere.")]
       [else
        (define moved (state dest (state-inventory st) (state-rooms st)))
        (values moved (describe moved))])]

    [(cmd 'look _ _)
     (values st (describe st))]

    [(cmd 'inventory _ _)
     (values st
             (if (null? (state-inventory st))
                 "You aren't carrying anything."
                 (string-append "You are carrying: "
                                (pretty-list (state-inventory st)))))]

    [(cmd 'help _ _)
     (values st help-text)]

    [(cmd 'take item _)
     (if (member item (room-items (current-room st)))
         (values (move-items st item 'take)
                 (format "You take the ~a." (pretty item)))
         (values st (format "There's no ~a here." (pretty item))))]

    [(cmd 'drop item _)
     (if (member item (state-inventory st))
         (values (move-items st item 'drop)
                 (format "You drop the ~a." (pretty item)))
         (values st (format "You don't have a ~a." (pretty item))))]

    [(cmd 'use item target)
     (cond
       [(not (member item (state-inventory st)))
        (values st (format "You don't have a ~a." (pretty item)))]
       [(find-action w item target)
        ;; call the closure the world stored. it returns (values new-state message),
        ;; so we just pass both of those results straight back.
        => (λ (action) (action st))]
       [else
        (values st "Nothing happens.")])]

    ;; save / load / quit touch files or end the program, so main.rkt handles them.
    [(cmd verb _ _)
     (values st (format "I can't do '~a' right now." verb))]))