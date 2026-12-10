#lang racket
;; main.rkt — runs the game.   Start it with:  racket main.rkt

(require "game.rkt" "world.rkt" "parser.rkt" "engine.rkt" "check.rkt")

;; Save: the state is just data, so we write it to a file.
(define (save-game st)
  (with-output-to-file "save.txt" (λ () (write st)) #:exists 'replace))

;; Load: read the data back in. Gives #f if there's no save file.
(define (load-game)
  (if (file-exists? "save.txt")
      (with-input-from-file "save.txt" read)
      #f))

;; One turn. Then call play again with the NEW state.
(define (play st)
  (cond
    [(won? game-world st) ;; each play checks if you've reached the winstate room
     (displayln "You found the treasure. You win!")]
    [else
     (display "\n> ")
     (define input (read-line))
     (define c (if (eof-object? input) (cmd 'quit #f #f) (parse-command input))) ;;makes sure that whole input line is entered through parser
     ;; parser cleans the input string into commands that the engine knows
     (match c  ;; for each parsed input match c command to the parsed command
       [(parse-error msg)  (displayln msg)
                           (play st)]
       [(cmd 'quit _ _)    (displayln "Bye!")]
       [(cmd 'save _ _)    (save-game st)
                           (displayln "Saved.")
                           (play st)]
       [(cmd 'load _ _)    (define saved (load-game))
                           (cond
                             [saved (displayln (describe saved))
                                    (play saved)]
                             [else  (displayln "No save file yet.")
                                    (play st)])]
       [_                  (define-values (new-st msg) (step game-world st c)) ;; this is the base case which runs next game state
                           (displayln msg) ;; using the new inputs parsed in parser, given no errors, and not quitting, saving, or loading.
                           (play new-st)])])) ;; define-values binds all these variables at once running the game engine to get and complete next world step

;; Start: checks the world for mistakes, then play.
(define problems (check-world game-world))
(cond
  [(null? problems) ;; given no error begin game grab value of start room from
   (displayln "Welcome! Type help to see the commands.\n")
   (define start (new-game game-world)) ;; grab world struct from world, and pass to engine to create start state
   (displayln (describe start))
   (play start)]
  [else ;; given error display the whole error
   (displayln "Problems with the world:")
   (for-each displayln problems)])
