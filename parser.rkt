#lang racket
;; parser.rkt — turns what the player types into a cmd.
;;   "take the lantern"  ->  (cmd 'take 'lantern #f)
;;   "use key on door"   ->  (cmd 'use 'key 'door)
;;   "dance"             ->  (parse-error "I don't know how to dance.")

(require "game.rkt")
(provide parse-command (struct-out parse-error))

;; when the input doesn't make sense, we return this instead of crashing.
(struct parse-error (message) #:transparent)

;; other words that mean the same thing.
(define synonyms
  (hash "get" "take"  "grab" "take"
        "walk" "go"
        "l" "look"
        "i" "inventory"
        "q" "quit"))

;; direction shortcuts.
(define directions
  (hash "n" 'north "north" 'north
        "s" 'south "south" 'south
        "e" 'east  "east"  'east
        "w" 'west  "west"  'west))

(define (direction? word)
  (hash-has-key? directions word))

;; "take THE Lantern" -> '("take" "lantern")
(define (clean input)
  (define words (string-split (string-downcase input)))      ; lowercase + split on spaces
  (define useful (filter (λ (w) (not (member w '("the" "a" "an")))) words))
  (if (null? useful)
      '()
      (cons (hash-ref synonyms (first useful) (first useful))  ; swap in the synonym
            (rest useful))))

;; '("rusty" "key") -> 'rusty-key
(define (join-words words)
  (string->symbol (string-join words "-")))

;; the grammar: each line is one shape a command can have. match goes top to bottom and uses the FIRST shape that fits.
(define (parse-command input)
  (match (clean input)
    ['()                          (parse-error "Say something!")]

    [(list (? direction? d))      (cmd 'go (hash-ref directions d) #f)]   ; "n"
    [(list "go" (? direction? d)) (cmd 'go (hash-ref directions d) #f)]   ; "go north"
    [(list "go" _ ...)            (parse-error "Go where?")]

    [(list "look")                (cmd 'look #f #f)]
    [(list "inventory")           (cmd 'inventory #f #f)]
    [(list "help")                (cmd 'help #f #f)]
    [(list "save")                (cmd 'save #f #f)]
    [(list "load")                (cmd 'load #f #f)]
    [(list "quit")                (cmd 'quit #f #f)]

    [(list "take" thing ..1)      (cmd 'take (join-words thing) #f)]      ; "take rusty key"
    [(list "drop" thing ..1)      (cmd 'drop (join-words thing) #f)]

    [(list "use" thing ..1 "on" target ..1)                               ; "use key on door"
     (cmd 'use (join-words thing) (join-words target))]

    [(list verb _ ...)            (parse-error (format "I don't know how to ~a." verb))]))
