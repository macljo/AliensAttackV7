;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname AliensBlockadePlayer1) (read-case-sensitive #t) (teachpacks ((lib "universe.rkt" "teachpack" "2htdp") (lib "image.rkt" "teachpack" "2htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "universe.rkt" "teachpack" "2htdp") (lib "image.rkt" "teachpack" "2htdp")) #f)))
(require APS-Aliens-Attack)
(require 2htdp/image)
(require 2htdp/universe)
(require 2htdp/abstraction)

;; A rocket is an image-x
;; An alien is a posn: (make-posn image-x image-y)
;; A (listof alien), loa, is either:
;;    1. empty
;;    2. (cons alien loa)
;; An alien-direction is either:
;;    1. 'right
;;    2. 'left
;; A shot is either:
;;    1. NO-SHOT
;;    2. A posn: (make-posn image-x image-y)
;; A (listof shot), los, is either:
;;    1. empty
;;    2. (cons shot los)
;; A key is either:
;;    1. "right"
;;    2. "left"
;;    3. " "
;;    4. Not "right", "left", or " "
;; An ally is a structure (define struct ally (rocket name))
;; A lor is a (listof ally)
;; A world is either:
;;    1. 'uninitialized
;;    2. (make-world lor loa dir los)
;; A marshalled ally (mr) is a (list image-x string)
;; A marshalled alien (ma) is a (list image-x image-y)
;; A marshaled shot (ms) is either:
;;    1. (list image-x image-y)
;;    2. 'no-shot
;; A marshaled world (mw) is a (list (listof mr) (listof ma) direction (listof ms)
;; A to-player message (tpm) is either:
;;    1. (list 'rckt-move ma)
;;    2. (list 'new-shot ms)
;;    3. (list 'new-ally ma)
;;    4. (list 'rm-ally string)
;;    5. (list 'send-world string)
;;    6. (cons 'start mw)
;; A to-server message (tsm) is either
;;    1. (list 'rckt-move ma)
;;    2. (list 'new-shot ms)
;;    3. (cons 'world-back (cons string mw))

;; string -> world
;; Purpose: To run the game
(define (run a-name)
  (big-bang INIT-WORLD
            [on-draw draw-world]
            [name MY-NAME]
            [on-key process-key]
            [on-receive process-message]
            [on-tick process-tick TICK-RATE]
            [register LOCALHOST]
            [close-on-stop #false]
            [stop-when game-over? draw-last-world]))

;; Sample Values
(define MY-NAME "Player1")
(define NUM-ALIEN-LINES 6)
(define ALIENS-PER-LINE 12)
(define ALIEN-LINE-XLOW
  (- (floor (/ MAX-CHARS-HORIZONTAL 2))
     (floor (/ ALIENS-PER-LINE 2))))
(define ALIEN-LINE-XHIGH
  (sub1 (+ (floor (/ MAX-CHARS-HORIZONTAL 2))
           (floor (/ ALIENS-PER-LINE 2)))))
(define ROCKET-SPRITE (bitmap "RocketSprite.png"))
(define ROCKET-SPRITE2 (bitmap "RocketSprite2.png"))
(define ALIEN-SPRITE (bitmap "AlienSprite.png"))

;; natnum -> loa
;; Purpose: Create initial alien army
(define (create-alien-army num-lines)
  (local [;; image-y [image-x..image-x] -> loa
          ;; Purpose: Create a loa with an alien for each value in the given interval using the given image-y
          (define (make-alien-line an-image-y low high)
            (if (> low high)
            '()
            (cons (make-posn low an-image-y)
                  (make-alien-line an-image-y (add1 low) high))))]
    (if (= num-lines 0)
        '()
        (append
         (make-alien-line (* (sub1 num-lines) 2)
                          ALIEN-LINE-XLOW
                          ALIEN-LINE-XHIGH) 
         (create-alien-army (sub1 num-lines))))))


;; Sample expressions for create-alien-army
(define SAMPLE-ARMY-2
  (append
   (build-list ALIENS-PER-LINE
               (λ (i) (make-posn (* (+ ALIEN-LINE-XLOW i) 1) 2)))
   (build-list ALIENS-PER-LINE
               (λ (i) (make-posn (+ ALIEN-LINE-XLOW i) 0)))))

;; Tests using sample computations for create-alien-army
(check-expect (create-alien-army 0) '())
(check-expect (length (create-alien-army 1)) ALIENS-PER-LINE)

;; Tests using sample values for create-alien-army
(check-expect (create-alien-army 2) SAMPLE-ARMY-2)

;; Sample values continued
(define INIT-ROCKET (/ MAX-CHARS-HORIZONTAL 2))
(define INIT-LOA (create-alien-army NUM-ALIEN-LINES))
(define INIT-DIR 'left)
(define INIT-LOS '())
(define-struct ally (rocket name y))
(define INIT-ALLY (make-ally INIT-ROCKET MY-NAME (sub1 (image-height E-SCENE))))
(define INIT-LOR (list INIT-ALLY))
(define-struct world (allies aliens dir shots))
(define INIT-WORLD (make-world INIT-LOR INIT-LOA INIT-DIR INIT-LOS))
(define SCREEN-WIDTH (image-width E-SCENE))
(define SCREEN-HEIGHT (image-height E-SCENE))

;; ally -> mr
;; Purpose: Marshal the given ally
(define (marshal-ally an-ally)
  (list (ally-rocket an-ally) (ally-name an-ally) (ally-y an-ally)))

;; Sample expressions for marshal-ally
(define SAMPLE-ALLY-1 (make-ally 10 "Player1" 400))
(define SAMPLE-ALLY-2 (make-ally 0 "Player2" 0))

;; Tests using sample computations for marshal-ally
(check-expect (marshal-ally (make-ally 6 "Player3" 250))
              (list 6 "Player3" 250))

;; Tests using sample values for marshal-ally
(check-expect (marshal-ally SAMPLE-ALLY-1)
              (list 10 "Player1" 400))
(check-expect (marshal-ally SAMPLE-ALLY-2)
              (list 0 "Player2" 0))

;; mr -> ally
;; Purpose: Unmarshal the given marshaled ally
(define (unmarshal-ally ma)
  (local [(define rocket (first ma))
          (define name (second ma))
          (define y (third ma))]
    (make-ally rocket name y)))

;; Sample expressions for unmarshal-ally
(define SAMPLE-MR-1 (list 10 "Player1" 400))
(define SAMPLE-MR-2 (list 0 "Player2" 0))

;; Tests using sample computations for unmarshal-ally
(check-expect (unmarshal-ally (list 6 "Player3" 250))
              (make-ally 6 "Player3" 250))

;; Tests using sample values for unmarhsal-ally
(check-expect (unmarshal-ally SAMPLE-MR-1)
              (make-ally 10 "Player1" 400))
(check-expect (unmarshal-ally SAMPLE-MR-2)
              (make-ally 0 "Player2" 0))

;; alien -> ma
;; Purpose Marshal the given alien
(define (marshal-alien an-alien)
  (list (posn-x an-alien) (posn-y an-alien)))

;; Sample expressions for marshal-alien
(define SAMPLE-ALIEN-1 (make-posn 5 3))
(define SAMPLE-ALIEN-2 (make-posn 0 0))

;; Tests using sample compuations for marshal-alien
(check-expect (marshal-alien (make-posn 7 2))
              (list 7 2))

;; Tests using sample values for marshal-alien
(check-expect (marshal-alien SAMPLE-ALIEN-1)
              (list 5 3))
(check-expect (marshal-alien SAMPLE-ALIEN-2)
              (list 0 0))

;; ma -> alien
;; Purpose: Unmarshal given marshal alien
(define (unmarshal-alien a-ma)
  (make-posn (first a-ma) (second a-ma)))

;; Sample expressions for unmarshal-alien
(define SAMPLE-MA-1 (list 5 3))
(define SAMPLE-MA-2 (list 0 0))

;; Tests using sample computations for unmarshal-alien
(check-expect (unmarshal-alien (list 7 2))
              (make-posn 7 2))

;; Tests using sample values for unmarshal-alien
(check-expect (unmarshal-alien SAMPLE-MA-1)
              (make-posn 5 3))
(check-expect (unmarshal-alien SAMPLE-MA-2)
              (make-posn 0 0))

;; shot -> ms
;; Purpose: Marshal the given shot
(define (marshal-shot a-shot)
  (if (eq? a-shot NO-SHOT)
      NO-SHOT
      (list (posn-x a-shot) (posn-y a-shot))))

;; Sample expressions for marshal-shot
(define SAMPLE-SHOT-POS (make-posn 8 12))

;; Tests using sample computations for marshal-shot
(check-expect (marshal-shot NO-SHOT) NO-SHOT)
(check-expect (marshal-shot (make-posn 3 9))
              (list 3 9))

;; Tests using sample values for marshal-shot
(check-expect (marshal-shot SAMPLE-SHOT-POS)
              (list 8 12))

;; ms -> shot
;; Purpose: Unmarshal the given marshaled shot
(define (unmarshal-shot ms)
  (if (list? ms)
      (local [(define img-x (first ms))
              (define img-y (second ms))]
        (make-posn img-x img-y))
      ms))

;; Sample expressions for unmarshal-shot
(define SAMPLE-MS-POS (list 8 12))

;; Tests using sample computations for unmarshal-shot
(check-expect (unmarshal-shot NO-SHOT) NO-SHOT)
(check-expect (unmarshal-shot 'no-shot) 'no-shot)
(check-expect (unmarshal-shot (list 3 9)) (make-posn 3 9))

;; Tests using sample values for unmarshal-shot
(check-expect (unmarshal-shot SAMPLE-MS-POS) (make-posn 8 12))

;; world -> mw
;; Purpose: Marshal the given world
;; ASSUMPTION: The given world is a structure
(define (marshal-world a-world)
  (list (map marshal-ally (world-allies a-world))
        (map marshal-alien (world-aliens a-world))
        (world-dir a-world)
        (map marshal-shot (world-shots a-world))))

;; Sample expressions for marshal-world
(define SAMPLE-WORLD-1
  (make-world (list (make-ally 5 "Player1" 100))
              (list (make-posn 2 3))
              'left
              (list (make-posn 5 9) NO-SHOT)))

;; Tests using sample computations for marshal-world
(check-expect (marshal-world (make-world '() '() 'left '()))
              (list '() '() 'left '()))

;; Tests using sample values for marshal-world
(check-expect (marshal-world SAMPLE-WORLD-1)
              (list (list (list 5 "Player1" 100))
                    (list (list 2 3))
                    'left
                    (list (list 5 9) NO-SHOT)))
;; mw -> world
;; Purpose: Unmarshal the given world
(define (unmarshal-world mw)
  (local [(define lomr (first mw))
          (define loma (second mw))
          (define dir (third mw))
          (define loms (fourth mw))]
    (make-world (map unmarshal-ally lomr)
                (map unmarshal-alien loma)
                dir
                (map unmarshal-shot loms))))

;; Sample expressions for unmarshal-world
(define SAMPLE-MW-1
  (list (list (list 5 "Player1" 100))
        (list (list 2 3))
        'left
        (list (list 5 9) NO-SHOT)))

;; Tests using sample computations for unmarshal-world
(check-expect (unmarshal-world (marshal-world INIT-WORLD))
              INIT-WORLD)

;; Tests using sample values for unmarshal-world
(check-expect (unmarshal-world SAMPLE-MW-1)
              SAMPLE-WORLD-1)

;; the teachpack doesn't use pixels, so I wrote unit conversion functions to get around that
;; int -> int
;; Purpose: Convert the height from CIs to pixels
(define (heightToPix x)
  (round (* x (/ SCREEN-HEIGHT MAX-CHARS-VERTICAL))))

;; Sample expressions for heightToPix
(define SAMPLE-HEIGHT-5 (round (* 5 (/ SCREEN-HEIGHT MAX-CHARS-VERTICAL))))

;; Tests using sample computations for heightToPix
(check-expect (heightToPix 0) 0)

;; Tests using sample values for heightToPix
(check-expect (heightToPix 5) SAMPLE-HEIGHT-5)

;; int -> int
;; Purpose: Convert the width from CIs to pixels
(define (widthToPix x)
  (round (* x (/ SCREEN-WIDTH MAX-CHARS-HORIZONTAL))))

;; Sample expressions for widthToPix
(define SAMPLE-WIDTH-5 (round (* 5 (/ SCREEN-WIDTH MAX-CHARS-HORIZONTAL))))

;; Tests using sample computations for widthToPix
(check-expect (widthToPix 0) 0)

;; Tests using sample values for widthToPix
(check-expect (widthToPix 5) SAMPLE-WIDTH-5)

;; int -> int
;; Purpose: Convert the height from pixels to CIs
(define (pixToHeight x)
  (floor (* x (/ MAX-CHARS-VERTICAL SCREEN-HEIGHT))))

;; Sample expressions for pixToHeight
(define SAMPLE-PIX-HEIGHT-100 (floor (* 100 (/ MAX-CHARS-VERTICAL SCREEN-HEIGHT))))

;; Tests using sample computations for pixToHeight
(check-expect (pixToHeight 0) 0)

;; Tests using sample values for pixToHeight
(check-expect (pixToHeight 100) SAMPLE-PIX-HEIGHT-100)

;; int -> int
;; Purpose: Convert the width from pixels to CIs
(define (pixToWidth x)
  (round (* x (/ MAX-CHARS-HORIZONTAL SCREEN-WIDTH))))

;; Sample expressions for pixToWidth
(define SAMPLE-PIX-WIDTH-100 (round (* 100 (/ MAX-CHARS-HORIZONTAL SCREEN-WIDTH))))

;; Tests using sample computations for pixToWidth
(check-expect (pixToWidth 0) 0)

;; Tests using sample values for pixToWidth
(check-expect (pixToWidth 100) SAMPLE-PIX-WIDTH-100)

;; image ally scene -> scene
;; Purpose: Place a rocket at the given position
(define (placeRocket img x y s)
  (place-image img (widthToPix x) y s))

;; Sample expressions for placeRocket
(define SAMPLE-ROCKET-SCENE-1 (place-image ROCKET-SPRITE (widthToPix 4) 200 E-SCENE))
(define SAMPLE-ROCKET-SCENE-2 (place-image ROCKET-SPRITE2 (widthToPix 10) 150 E-SCENE))

;; Tests using sample computations for placeRocket
(check-expect (placeRocket ROCKET-SPRITE 0 100 E-SCENE)
              (place-image ROCKET-SPRITE (widthToPix 0) 100 E-SCENE))

;; Tests using sample values for placeRocket
(check-expect (placeRocket ROCKET-SPRITE 4 200 E-SCENE) SAMPLE-ROCKET-SCENE-1)
(check-expect (placeRocket ROCKET-SPRITE2 10 150 E-SCENE) SAMPLE-ROCKET-SCENE-2)
 
 
;; world -> image
;; Purpose: Draw the given world in the empty scene
(define (draw-world w)
  (local [;; lor scene -> image
          ;; Purpose: Draw the given allies in the given scene
          (define (draw-allies a-lor a-scene)
            (local [;; ally scene -> scene
                    ;; Purpose: Draw rhe given ally in the given scene
                    (define (draw-ally an-ally a-scene)
                      (placeRocket (if (string=? (ally-name an-ally) MY-NAME)
                                           ROCKET-SPRITE
                                           ROCKET-SPRITE2)
                                       (ally-rocket an-ally)
                                       (ally-y an-ally)
                                       a-scene))]
              (if (empty? a-lor)
                  a-scene
                  (draw-ally (first a-lor)
                             (draw-allies (rest a-lor) a-scene)))))]
    (draw-los (world-shots w)
              (draw-loa-img ALIEN-SPRITE
                            (world-aliens w)
                            (draw-allies (world-allies w) E-SCENE)))))

;; Sample expressions for draw-world
(define SAMPLE-MULTI-WORLD
  (make-world (list (make-ally 4 "Player1" 200)
                    (make-ally 8 "Player2" 200))
              (list (make-posn 3 2))
              'left
              (list (make-posn 4 10))))

;; Tests using sample computations for draw-world
(check-expect (draw-world (make-world '() '() 'left '()))
              E-SCENE)

;; loa -> posn
;; Purpose: Creates a shot at the given rockets position
(define (createShot allies)
  (make-posn  (ally-rocket (findMe allies)) (pixToHeight (ally-y (findMe allies)))))

;; Sample expressions for createShot
(define SAMPLE-ALLIES-WITH-OTHER
  (list (make-ally 3 "Other" 300)
        (make-ally 9 MY-NAME 180)))

;; Tests using sample computations for createShot
(check-expect (createShot (list (make-ally 7 MY-NAME 240)))
              (make-posn 7 (pixToHeight 240)))

;; Tests using sample values for createShot
(check-expect (createShot SAMPLE-ALLIES-WITH-OTHER)
              (make-posn 9 (pixToHeight 180)))

;; lor -> rocket
;; Purpose: Filter a given listof rockets to the player's rocket
(define (findMe a-lor)
            (first (filter (λ (an-ally) (string=? (ally-name an-ally)
                                                  MY-NAME))
                           a-lor)))

;; Sample expressions for findMe
(define SAMPLE-FIND-ME-LIST
  (list (make-ally 2 "Other" 200)
        (make-ally 6 MY-NAME 220)))

;; Tests using sample computations for findMe
(check-expect (findMe (list (make-ally 7 MY-NAME 240)))
              (make-ally 7 MY-NAME 240))

;; Tests using sample values for findMe
(check-expect (findMe SAMPLE-FIND-ME-LIST)
              (make-ally 6 MY-NAME 220))


;; world key -> world
;; Purpose: Process given key to return the next world
(define (process-key w k)
  (local [(define a-lor (world-allies w)) 
          (define (get-my-ally a-lor)
            (first (filter (λ (an-ally) (string=? (ally-name an-ally)
                                                  MY-NAME))
                           a-lor)))
          (define my-ally (get-my-ally a-lor))
          (define my-r (ally-rocket my-ally))
          (define my-y (ally-y my-ally))]
    (cond [(key=? k "right")
           (local [(define new-ally (make-ally (move-rckt-right my-r)
                                               (ally-name my-ally)
                                               my-y))
                   (define new-world
                     (make-world (map (λ (an-ally)
                                        (if (eq? an-ally my-ally)
                                            new-ally
                                            an-ally))
                                      a-lor)
                                 (world-aliens w)
                                 (world-dir w)
                                 (world-shots w)))]
             (make-package new-world
                           (list 'rckt-move (marshal-ally new-ally))))]
          [(key=? k "left")
           (local [(define new-ally (make-ally (move-rckt-left my-r)
                                               (ally-name my-ally)
                                               my-y))
                   (define new-world
                     (make-world (map (λ (an-ally)
                                        (if (eq? an-ally my-ally)
                                            new-ally
                                            an-ally))
                                      a-lor)
                                 (world-aliens w)
                                 (world-dir w)
                                 (world-shots w)))]
             (make-package new-world
                           (list 'rckt-move (marshal-ally new-ally))))]
          [(key=? k " ")
           (local [(define new-shot (createShot (world-allies w)))
                   (define new-world
                     (make-world (world-allies w)
                                 (world-aliens w)
                                 (world-dir w)
                                 (cons new-shot (world-shots w))))]
             (make-package new-world
                           (list 'new-shot (marshal-shot new-shot))))]
          [else w])))

;; Sample expressions for process-key
(define RIGHT-ALLY (make-ally (move-rckt-right INIT-ROCKET)
                              MY-NAME
                              (ally-y INIT-ALLY)))
(define LEFT-ALLY (make-ally (move-rckt-left INIT-ROCKET)
                             MY-NAME
                             (ally-y INIT-ALLY)))
(define SHOT-POS (createShot (world-allies INIT-WORLD)))

;; Tests using sample computations for process-key
(check-expect (process-key INIT-WORLD "m")
              INIT-WORLD)

;; Tests using sample values for process-key
(check-expect (process-key INIT-WORLD "right")
              (make-package (make-world (list RIGHT-ALLY)
                                        INIT-LOA
                                        INIT-DIR
                                        INIT-LOS)
                            (list 'rckt-move (marshal-ally RIGHT-ALLY))))

(check-expect (process-key INIT-WORLD "left")
              (make-package (make-world (list LEFT-ALLY)
                                        INIT-LOA
                                        INIT-DIR
                                        INIT-LOS)
                            (list 'rckt-move (marshal-ally LEFT-ALLY))))
(check-expect (process-key INIT-WORLD " ")
              (make-package (make-world (world-allies INIT-WORLD)
                                        INIT-LOA
                                        INIT-DIR
                                        (cons SHOT-POS INIT-LOS))
                            (list 'new-shot (marshal-shot SHOT-POS))))

;; ally -> ally
;; Purpose: Move the given ally upwards
(define (moveRocketUp ally)
  (make-ally (ally-rocket ally) (ally-name ally) (- (ally-y ally) 5)))

;; Sample expressions for moveRocketUp
(define SAMPLE-UP-ALLY-1 (make-ally 5 "Player1" 100))
(define SAMPLE-UP-ALLY-2 (make-ally 5 "Player1" 3))

;; Tests using sample computations for moveRocketUp
(check-expect (moveRocketUp (make-ally 8 "Player2" 50))
              (make-ally 8 "Player2" 45))

;; Tests using sample values for moveRocketUp
(check-expect (moveRocketUp SAMPLE-UP-ALLY-1)
              (make-ally 5 "Player1" 95))
(check-expect (moveRocketUp SAMPLE-UP-ALLY-2)
              (make-ally 5 "Player1" -2))

;; lor -> lor
;; Purpose: Move each rocket in the given list upwards
(define (moveRocketListUp L)
  (map moveRocketUp L))

;; Sample expressions for moveRocketListUp
(define SAMPLE-ALLY-LIST-UP
  (list (make-ally 5 "Player1" 100)
        (make-ally 8 "Player2" 50)))

;; Tests using sample computations for moveRocketListUp
(check-expect (moveRocketListUp '()) '())

;; Tests using sample values for moveRocketListUp
(check-expect (moveRocketListUp SAMPLE-ALLY-LIST-UP)
              (list (make-ally 5 "Player1" 95)
                    (make-ally 8 "Player2" 45)))

;; loa -> boolean
;; Purpose: Determine if any alien in loa is at or past the left edge
(define (hit-left-edge? a-loa)
  (ormap (λ (an-alien) (<= (posn-x an-alien) 0)) a-loa))

;; Sample expressions for hit-left-edge?
(define SAMPLE-LEFT-EDGE-LOA
  (list (make-posn 3 2) (make-posn 0 4)))

;; Tests using sample computations for hit-left-edge?
(check-expect (hit-left-edge? '()) #false)
(check-expect (hit-left-edge? (list (make-posn 3 2) (make-posn 1 4))) #false)

;; Tests using sample values for hit-left-edge?
(check-expect (hit-left-edge? SAMPLE-LEFT-EDGE-LOA) #true)

;; loa -> boolean
;; Purpose: Determine if any alien in loa is at or past the right edge
(define (hit-right-edge? a-loa)
  (ormap (λ (an-alien) (>= (posn-x an-alien) (sub1 MAX-CHARS-HORIZONTAL))) a-loa))

;; Sample expressions for hit-right-edge?
(define SAMPLE-RIGHT-EDGE-LOA
  (list (make-posn (sub1 MAX-CHARS-HORIZONTAL) 4)))

;; Tests using sample computations for hit-right-edge?
(check-expect (hit-right-edge? '()) #false)
(check-expect (hit-right-edge? (list (make-posn 3 2) (make-posn 5 4))) #false)

;; Tests using sample values for hit-right-edge?
(check-expect (hit-right-edge? SAMPLE-RIGHT-EDGE-LOA) #true)

;; world -> world
;; Purpose: Return world after a clock tick by moving
;;      the given world's alien and updating the given
;;      world's alien-direction for the mover alien
(define (process-tick w)
  (local [(define moved-aliens (move-loa (world-aliens w) (world-dir w)))
          (define moved-shots (move-los (world-shots w)))
          (define next-dir
            (cond [(and (eq? (world-dir w) 'left) (hit-left-edge? moved-aliens))
                   'right]
                  [(and (eq? (world-dir w) 'right) (hit-right-edge? moved-aliens))
                   'left]
                  [else
                   (if (or (eq? (world-dir w) 'left) (eq? (world-dir w) 'right))
                       (world-dir w)
                       'left)]))
          (define new-world
            (make-world (moveRocketListUp (world-allies w))
                        (remove-hit-aliens moved-aliens moved-shots)
                        next-dir
                        (remove-shots moved-shots moved-aliens)))]
    (reset-ally new-world)))

;; Sample expressions for process-tick
(define SAMPLE-TICK-W
  (make-world (list (make-ally 4 "Player1" 200))
              (list (make-posn 5 3))
              'left
              (list (make-posn 5 8))))
(define MOVED-TICK-A (move-loa (world-aliens SAMPLE-TICK-W) (world-dir SAMPLE-TICK-W)))
(define MOVED-TICK-S (move-los (world-shots SAMPLE-TICK-W)))
(define EXPECTED-TICK-DIR
  (cond [(and (eq? (world-dir SAMPLE-TICK-W) 'left) (hit-left-edge? MOVED-TICK-A)) 'right]
        [(and (eq? (world-dir SAMPLE-TICK-W) 'right) (hit-right-edge? MOVED-TICK-A)) 'left]
        [else (world-dir SAMPLE-TICK-W)]))

;; Tests using sample computations for process-tick
(check-expect (process-tick (make-world '() '() 'left '()))
              (make-world '() '() 'left '()))

;; Tests using sample values for process-tick
(check-expect (process-tick SAMPLE-TICK-W)
              (reset-ally
               (make-world (moveRocketListUp (world-allies SAMPLE-TICK-W))
                           (remove-hit-aliens MOVED-TICK-A MOVED-TICK-S)
                           EXPECTED-TICK-DIR
                           (remove-shots MOVED-TICK-S MOVED-TICK-A))))

;; ally -> boolean
;; Purpose: Determine if a given ally has reached the top of the screen
(define (reachedEnd ally)
  (< (ally-y ally) 0))

;; Sample expressions for reachedEnd
(define SAMPLE-WON-ALLY (make-ally 5 "Player1" -1))
(define SAMPLE-ACTIVE-ALLY (make-ally 5 "Player1" 10))

;; Tests using sample computations for reachedEnd
(check-expect (reachedEnd (make-ally 5 "Player1" 0)) #false)

;; Tests using sample values for reachedEnd
(check-expect (reachedEnd SAMPLE-WON-ALLY) #true)
(check-expect (reachedEnd SAMPLE-ACTIVE-ALLY) #false)

;; lor -> boolean
;; Purpose: Determine if all rockets in the game have reached the top of the screen
(define (allRocketsWon L)
  (andmap reachedEnd L))

;; Sample expressions for allRocketsWon
(define SAMPLE-ALL-WON (list (make-ally 5 "Player1" -1)
                             (make-ally 8 "Player2" -5)))
(define SAMPLE-PARTIAL-WON (list (make-ally 5 "Player1" -1)
                                 (make-ally 8 "Player2" 10)))

;; Tests using sample computations for allRocketsWon
(check-expect (allRocketsWon '()) #true)

;; Tests using sample values for allRocketsWon
(check-expect (allRocketsWon SAMPLE-ALL-WON) #true)
(check-expect (allRocketsWon SAMPLE-PARTIAL-WON) #false)

;; world -> Boolean
;; Purpose: Determine if the game is over
(define (game-over? w)
  (allRocketsWon (world-allies w))
  )

;; Sample expressions for game-over?
(define SAMPLE-OVER-WORLD
  (make-world (list (make-ally 5 "Player1" -1))
              '()
              'left
              '()))

;; Tests using sample computations for game-over?
(check-expect (game-over? INIT-WORLD) #false)

;; Tests using sample values for game-over?
(check-expect (game-over? SAMPLE-OVER-WORLD) #true)

;; ally loa -> boolean
;; Purpose: Determine if given ally has hit an alien
(define (ally-hit-alien? an-ally a-loa)
  (local [(define ally-px-x (widthToPix (ally-rocket an-ally)))
          (define ally-px-y (ally-y an-ally))
          (define max-dx 20) ;; hitbox x is 20 pixels
          (define max-dy 20)] ;; hitbox y is 20 pixels
  (for/or ([an-alien a-loa])
    (local [(define alien-px-x (widthToPix (posn-x an-alien)))
            (define alien-px-y (heightToPix (posn-y an-alien)))]
      (and (<= (abs (- ally-px-x alien-px-x)) max-dx)
           (<= (abs (- ally-px-y alien-px-y)) max-dy))))))

;; Sample expressions for ally-hit-alien?
(define SAMPLE-HIT-ALIENS (list (make-posn 5 3)))

;; Tests using sample computations for ally-hit-alien?
(check-expect (ally-hit-alien? (make-ally 5 "Player1" (heightToPix 3)) '())
              #false)

;; Tests using sample values for ally-hit-alien?
(check-expect (ally-hit-alien? (make-ally 5 "Player1" (heightToPix 3))
                               SAMPLE-HIT-ALIENS)
              #true)
(check-expect (ally-hit-alien? (make-ally 5 "Player1" (+ (heightToPix 3) 18))
                               SAMPLE-HIT-ALIENS)
              #true)
(check-expect (ally-hit-alien? (make-ally 5 "Player1" (+ (heightToPix 3) 40))
                               SAMPLE-HIT-ALIENS)
              #false)

;; ally lor -> boolean
;; Purpose: Determine if given ally has hit another ally
(define (ally-hit-ally? an-ally a-lor)
  (local [(define ally-px-x (widthToPix (ally-rocket an-ally)))
          (define ally-px-y (ally-y an-ally))
          (define max-dx 20) ;; hitbox x is 20 pixels
          (define max-dy 20)] ;; hitbox y is 20 pixels
    (for/or ([other-ally a-lor])
      (and (not (string=? (ally-name other-ally) (ally-name an-ally)))
           (local [(define other-px-x (widthToPix (ally-rocket other-ally)))
                   (define other-px-y (ally-y other-ally))]
             (and (<= (abs (- ally-px-x other-px-x)) max-dx)
                  (<= (abs (- ally-px-y other-px-y)) max-dy)))))))

;; Sample expressions for ally-hit-ally?
(define SAMPLE-ALLY-A (make-ally 5 "Player1" 200))
(define SAMPLE-ALLY-B (make-ally 5 "Player2" 210))
(define SAMPLE-ALLY-FAR (make-ally 12 "Player3" 350))

;; Tests using sample computations for ally-hit-ally?
(check-expect (ally-hit-ally? SAMPLE-ALLY-A '()) #false)
(check-expect (ally-hit-ally? SAMPLE-ALLY-A (list SAMPLE-ALLY-A)) #false)

;; Tests using sample values for ally-hit-ally?
(check-expect (ally-hit-ally? SAMPLE-ALLY-A (list SAMPLE-ALLY-A SAMPLE-ALLY-B)) #true)
(check-expect (ally-hit-ally? SAMPLE-ALLY-A (list SAMPLE-ALLY-A SAMPLE-ALLY-FAR)) #false)

;; world -> world
;; Purpose: Move an ally that hit an alien or another ally back to the bottom of the screen
(define (reset-ally w)
  (local [(define bottom-y (sub1 (image-height E-SCENE)))
          (define a-loa (world-aliens w))
          (define a-lor (world-allies w))]
    (make-world
     (map (λ (an-ally)
            (if (or (ally-hit-alien? an-ally a-loa)
                    (ally-hit-ally? an-ally a-lor))
                (make-ally (ally-rocket an-ally)
                           (ally-name an-ally)
                           bottom-y)
                an-ally))
          a-lor)
     a-loa
     (world-dir w)
     (world-shots w))))

;; Sample expressions for reset-ally
(define SAMPLE-RESET-WORLD
  (make-world (list (make-ally 5 "Player1" (heightToPix 3))
                    (make-ally 10 "Player2" 200))
              (list (make-posn 5 3))
              'left
              '()))

;; Tests using sample computations for reset-ally
(check-expect (reset-ally (make-world '() '() 'left '()))
              (make-world '() '() 'left '()))

;; Tests using sample values for reset-ally
(check-expect (reset-ally SAMPLE-RESET-WORLD)
              (make-world (list (make-ally 5 "Player1" (sub1 (image-height E-SCENE)))
                                (make-ally 10 "Player2" 200))
                          (list (make-posn 5 3))
                          'left
                          '()))
(check-expect (reset-ally (make-world (list SAMPLE-ALLY-A SAMPLE-ALLY-B SAMPLE-ALLY-FAR)
                                      '()
                                      'left
                                      '()))
              (make-world (list (make-ally 5 "Player1" (sub1 (image-height E-SCENE)))
                                (make-ally 5 "Player2" (sub1 (image-height E-SCENE)))
                                SAMPLE-ALLY-FAR)
                          '()
                          'left
                          '()))

;; world -> image
;; Purpose: Draw the world when the game is over
(define (draw-last-world w)
  (if (any-alien-reached-earth? (world-aliens w))
      (place-image (text "EARTH IS CONQUERED!" 26 'red)
                   (/ E-SCENE-W 2)
                   (/ E-SCENE-H 4)
                   (draw-world w))
      (place-image (text "YOU WIN!" 26 'darkgreen)
                   (/ E-SCENE-W 2)
                   (/ E-SCENE-H 4)
                   (draw-world w))))

;; Sample expressions for draw-last-world
(define SAMPLE-WIN-WORLD (make-world '() '() 'left '()))
(define SAMPLE-CONQUERED-WORLD
  (make-world '()
              (list (make-posn 4 (sub1 MAX-CHARS-VERTICAL)))
              'left
              '()))

;; Tests using sample computations for draw-last-world
(check-expect (draw-last-world INIT-WORLD)
              (place-image (text "YOU WIN!" 26 'darkgreen)
                           (/ E-SCENE-W 2)
                           (/ E-SCENE-H 4)
                           (draw-world INIT-WORLD)))

;; Tests using sample values for draw-last-world
(check-expect (draw-last-world SAMPLE-WIN-WORLD)
              (place-image (text "YOU WIN!" 26 'darkgreen)
                           (/ E-SCENE-W 2)
                           (/ E-SCENE-H 4)
                           (draw-world SAMPLE-WIN-WORLD)))
(check-expect (draw-last-world SAMPLE-CONQUERED-WORLD)
              (place-image (text "EARTH IS CONQUERED!" 26 'red)
                           (/ E-SCENE-W 2)
                           (/ E-SCENE-H 4)
                           (draw-world SAMPLE-CONQUERED-WORLD)))

;; world tpm -> world or package throws error
;; Purpose: Process given to-player message
(define (process-message a-world a-tpm)
  (local [(define tag (first a-tpm))]
    (cond [(eq? tag 'rckt-move)
           (local [(define ally (unmarshal-ally (second a-tpm)))]
             (make-world (replace-ally ally (world-allies a-world))
                         (world-aliens a-world)
                         (world-dir a-world)
                         (world-shots a-world)))]
          [(eq? tag 'new-shot)
           (local [(define shot (unmarshal-shot (second a-tpm)))]
             (if (eq? shot NO-SHOT)
                 a-world
                 (make-world (world-allies a-world)
                             (world-aliens a-world)
                             (world-dir a-world)
                             (cons shot (world-shots a-world)))))]
          [(eq? tag 'new-ally)
           (local [(define ally (unmarshal-ally (second a-tpm)))]
             (make-world (cons ally (world-allies a-world))
                         (world-aliens a-world)
                         (world-dir a-world)
                         (world-shots a-world)))]
          [(eq? tag 'rm-ally)
           (local [(define name (second a-tpm))]
             (make-world (remove-ally name (world-allies a-world))
                         (world-aliens a-world)
                         (world-dir a-world)
                         (world-shots a-world)))]
          [(eq? tag 'send-world)
           (local [(define name (second a-tpm))]
             (make-package a-world
                           (cons 'world-back
                                 (cons name (marshal-world a-world)))))]
          [(eq? tag 'start)
           (local [(define world (unmarshal-world (rest a-tpm)))
                   (define allies (world-allies world))
                   (define aliens (world-aliens world))
                   (define dir (world-dir world))
                   (define shots (world-shots world))]
             (make-world allies aliens dir shots))]
          [else (error (format "Unknown message type received: ~s" 
                               (first a-tpm)))])))

;; Sample expressions for process-message
(define SAMPLE-MSG-BASE-W
  (make-world (list (make-ally 4 "Player1" 200)
                    (make-ally 8 "Player2" 200))
              (list (make-posn 3 2))
              'left
              '()))

;; Tests using sample values for process-message
(check-expect (process-message SAMPLE-MSG-BASE-W (list 'rckt-move (list 9 "Player2" 200)))
              (make-world (list (make-ally 4 "Player1" 200)
                                (make-ally 9 "Player2" 200))
                          (list (make-posn 3 2))
                          'left
                          '()))
(check-expect (process-message SAMPLE-MSG-BASE-W (list 'new-shot NO-SHOT))
              SAMPLE-MSG-BASE-W)
(check-expect (process-message SAMPLE-MSG-BASE-W (list 'new-shot (list 4 12)))
              (make-world (world-allies SAMPLE-MSG-BASE-W)
                          (world-aliens SAMPLE-MSG-BASE-W)
                          (world-dir SAMPLE-MSG-BASE-W)
                          (cons (make-posn 4 12) (world-shots SAMPLE-MSG-BASE-W))))
(check-expect (process-message SAMPLE-MSG-BASE-W (list 'new-ally (list 6 "Player3" 200)))
              (make-world (cons (make-ally 6 "Player3" 200) (world-allies SAMPLE-MSG-BASE-W))
                          (world-aliens SAMPLE-MSG-BASE-W)
                          (world-dir SAMPLE-MSG-BASE-W)
                          (world-shots SAMPLE-MSG-BASE-W)))
(check-expect (process-message SAMPLE-MSG-BASE-W (list 'rm-ally "Player2"))
              (make-world (list (make-ally 4 "Player1" 200))
                          (world-aliens SAMPLE-MSG-BASE-W)
                          (world-dir SAMPLE-MSG-BASE-W)
                          (world-shots SAMPLE-MSG-BASE-W)))
(check-expect (process-message SAMPLE-MSG-BASE-W (list 'send-world "Player3"))
              (make-package SAMPLE-MSG-BASE-W
                            (cons 'world-back
                                  (cons "Player3" (marshal-world SAMPLE-MSG-BASE-W)))))
(check-expect (process-message 'uninitialized
                               (cons 'start (marshal-world SAMPLE-MSG-BASE-W)))
              SAMPLE-MSG-BASE-W)

;; ally lor -> lor
;; Purpose: Replace the ally with the same name as new-ally in the given lor
(define (replace-ally new-ally a-lor)
  (map (λ (an-ally)
         (if (string=? (ally-name an-ally) (ally-name new-ally))
             new-ally
             an-ally))
       a-lor))

;; Sample expressions for replace-ally
(define SAMPLE-REPLACE-LIST
  (list (make-ally 4 "Player1" 200)
        (make-ally 8 "Player2" 200)))
(define SAMPLE-REPLACEMENT-ALLY (make-ally 9 "Player2" 180))

;; Tests using sample computations for replace-ally
(check-expect (replace-ally (make-ally 9 "Player3" 180)
                            (list (make-ally 4 "Player1" 200)))
              (list (make-ally 4 "Player1" 200)))

;; Tests using sample values for replace-ally
(check-expect (replace-ally SAMPLE-REPLACEMENT-ALLY SAMPLE-REPLACE-LIST)
              (list (make-ally 4 "Player1" 200)
                    (make-ally 9 "Player2" 180)))

;; string lor -> lor
;; Purpose: Remove the ally with the given name from the given lor
(define (remove-ally target-name a-lor)
  (filter (λ (an-ally)
            (not (string=? (ally-name an-ally) target-name)))
          a-lor))

;; Sample expressions for remove-ally
(define SAMPLE-REMOVE-LIST
  (list (make-ally 4 "Player1" 200)
        (make-ally 8 "Player2" 200)))

;; Tests using sample computations for remove-ally
(check-expect (remove-ally "Nobody"
                           (list (make-ally 4 "Player1" 200)))
              (list (make-ally 4 "Player1" 200)))

;; Tests using sample values for remove-ally
(check-expect (remove-ally "Player2" SAMPLE-REMOVE-LIST)
              (list (make-ally 4 "Player1" 200)))