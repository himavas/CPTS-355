#lang racket
;; ============================================================================
;; engine.rkt — the game rules (Person 3)          ** QUICK SUMMARY **
;; ============================================================================
;; JOB:   (step world state cmd) -> (values new-state message)
;;        takes the current game + a command, returns the NEXT game + text to print.
;;        No printing, no input, no set!. Nothing is changed, only rebuilt.
;;
;; STATE (from game.rkt) = everything that changes while playing:
;;        room       the NAME of the room you're in      "Cave"
;;        inventory  list of items you carry             '(rusty-key)
;;        rooms      table of ALL rooms (name -> room)   changes when items move / doors open
;;   WORLD = the fixed game: start room, goal room, starting rooms, actions. Never changes.
;;
;; RULES (one per command):
;;   go    -> follow the exit if it exists, else "can't go that way"
;;   look  -> describe the room again
;;   inventory -> list what you carry
;;   take  -> item must be in THIS room; move it to inventory
;;   drop  -> item must be in inventory; move it to the room
;;   use X on Y -> must carry X; find the world's action for (X, Y) and call it
;;   save/load/quit -> not here, main.rkt handles those
;;   bad / impossible command -> same state back + a message (never crashes)
;;   WIN -> you are in the goal room (won?)
;;
;; CLASS IDEAS: immutability, pure functions, match, values (2 return values),
;;              closures (use calls a function stored in the world)
;; ============================================================================

(require "game.rkt")   ; gives structs: cmd, room, world, state (and new-room)

;; what other files can call
(provide new-game won? describe current-room step)

;; ---------------------------------------------------------------------------
;; small helpers
;; ---------------------------------------------------------------------------

;; new-game: starting state = in the start room, empty inventory, world's rooms.
(define (new-game w)
  (state (world-start w) '() (world-rooms w)))

;; current-room: the room struct you're in (looked up in the STATE's rooms,
;; so it includes changes like taken items).
(define (current-room st)
  (hash-ref (state-rooms st) (state-room st)))

;; won?: true if you're standing in the goal room (strings -> equal?).
(define (won? w st)
  (equal? (state-room st) (world-goal w)))

;; pretty: 'rusty-key -> "rusty key" (for printing only)
(define (pretty item)
  (string-replace (symbol->string item) "-" " "))

;; pretty-list: '(lantern rusty-key) -> "lantern, rusty key"
(define (pretty-list items)
  (string-join (map pretty items) ", "))

;; describe: text for a room = name, description, exits, items.
;; Exits are sorted because hash tables have no fixed order.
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

;; ---------------------------------------------------------------------------
;; building new states (we COPY, we never change)
;; ---------------------------------------------------------------------------

;; room-with-items: copy of a room with a different item list.
(define (room-with-items r items)
  (new-room (room-name r) (room-desc r) (room-exits r) items))

;; state-with-room: copy of a state with one room swapped out.
;; (UNUSED leftover. move-items does this inline. Safe to delete.)
(define (state-with-room st r)
  (state (state-room st)
         (state-inventory st)
         (hash-set (state-rooms st) (room-name r) r)))

;; move-items: new state after a take or a drop.
;;   'take = room -> inventory      'drop = inventory -> room
;; cons = new list with item added, remove = new list without it,
;; hash-set = new table with the changed room. Old state is untouched.
(define (move-items st item which)
  (define r (current-room st))
  (define inv (state-inventory st))
  (case which
    [(take)
     (state (state-room st)
            (cons item inv)                                   ; item into inventory
            (hash-set (state-rooms st)
                      (room-name r)
                      (room-with-items r (remove item (room-items r)))))] ; room loses it
    [(drop)
     (state (state-room st)
            (remove item inv)                                 ; item out of inventory
            (hash-set (state-rooms st)
                      (room-name r)
                      (room-with-items r (cons item (room-items r)))))])) ; room gains it

;; ---------------------------------------------------------------------------
;; actions stored in the world
;; ---------------------------------------------------------------------------

;; find-action: the world's actions are (item target function) entries made by
;; the when-use macro. Return the function for "use ITEM on TARGET", or #f.
(define (find-action w item target)
  (for/first ([a (world-actions w)]
              #:when (and (eq? (first a) item)
                          (eq? (second a) target)))
    (third a)))

;; ---------------------------------------------------------------------------
;; the rules
;; ---------------------------------------------------------------------------

(define help-text
  (string-append "Commands: go <dir> (or n/s/e/w), look, inventory, take <item>,\n"
                 "drop <item>, use <item> on <thing>, save, load, quit, help"))

;; step: runs ONE turn. match picks the clause for the command's verb.
;; Every clause returns 2 values: (new-state message). When nothing can
;; happen, we return the SAME state with an error message.
(define (step w st c)
  (match c

    ;; GO: exits table maps direction -> room name
    [(cmd 'go dir _)
     (define dest (hash-ref (room-exits (current-room st)) dir #f))  ; #f = no exit
     (cond
       [(not dest)                                      ; no exit that way
        (values st "You can't go that way.")]
       [(not (hash-has-key? (state-rooms st) dest))     ; exit to a missing room
        (values st "That way leads nowhere.")]
       [else                                            ; new state in the new room
        (define moved (state dest (state-inventory st) (state-rooms st)))
        (values moved (describe moved))])]

    ;; LOOK: show the room again, no change
    [(cmd 'look _ _)
     (values st (describe st))]

    ;; INVENTORY: list carried items, no change
    [(cmd 'inventory _ _)
     (values st
             (if (null? (state-inventory st))
                 "You aren't carrying anything."
                 (string-append "You are carrying: "
                                (pretty-list (state-inventory st)))))]

    ;; HELP: list commands, no change
    [(cmd 'help _ _)
     (values st help-text)]

    ;; TAKE: item must be in this room -> move it to inventory
    [(cmd 'take item _)
     (if (member item (room-items (current-room st)))
         (values (move-items st item 'take)
                 (format "You take the ~a." (pretty item)))
         (values st (format "There's no ~a here." (pretty item))))]

    ;; DROP: item must be in inventory -> move it to the room
    [(cmd 'drop item _)
     (if (member item (state-inventory st))
         (values (move-items st item 'drop)
                 (format "You drop the ~a." (pretty item)))
         (values st (format "You don't have a ~a." (pretty item))))]

    ;; USE X ON Y: must carry X, then call the world's stored function for (X, Y).
    ;; That function is the closure from world.rkt. It returns (values new-state msg).
    ;; `=>` hands cond's truthy result (the function) to the λ, and since
    ;; (action st) is the last call, both of its results pass straight out of step.
    [(cmd 'use item target)
     (cond
       [(not (member item (state-inventory st)))
        (values st (format "You don't have a ~a." (pretty item)))]
       [(find-action w item target)
        => (λ (action) (action st))]
       [else
        (values st "Nothing happens.")])]

    ;; EVERYTHING ELSE (save/load/quit): main.rkt handles those, not the engine
    [(cmd verb _ _)
     (values st (format "I can't do '~a' right now." verb))]))