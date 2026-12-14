;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname |Player V7 (spaced the aliens, added a few alien lines, changed pixtoheight function)|) (read-case-sensitive #t) (teachpacks ((lib "universe.rkt" "teachpack" "2htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "universe.rkt" "teachpack" "2htdp")) #f)))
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

;this function exists purely for debug purposes
(define (ID x)
  x)

;; ally -> mr
;; Purpose: Marshal the given ally
(define (marshal-ally an-ally)
  (list (ally-rocket an-ally) (ally-name an-ally) (ally-y an-ally)))

;; mr -> ally
;; Purpose: Unmarshal the given marshaled ally
(define (unmarshal-ally ma)
  (local [(define rocket (first ma))
          (define name (second ma))
          (define y (third ma))]
    (make-ally rocket name y)))

;; alien -> ma
;; Purpose Marshal the given alien
(define (marshal-alien an-alien)
  (list (posn-x an-alien) (posn-y an-alien)))

;; ma -> alien
;; Purpose: Unmarshal given marshal alien
(define (unmarshal-alien a-ma)
  (make-posn (first a-ma) (second a-ma)))

;; shot -> ms
;; Purpose: Marshal the given shot
(define (marshal-shot a-shot)
  (if (eq? a-shot NO-SHOT)
      NO-SHOT
      (list (posn-x a-shot) (posn-y a-shot))))

;; ms -> shot
;; Purpose: Unmarshal the given marshaled shot
(define (unmarshal-shot ms)
  (if (list? ms)
      (local [(define img-x (first ms))
              (define img-y (second ms))]
        (make-posn img-x img-y))
      ms))

;; world -> mw
;; Purpose: Marshal the given world
;; ASSUMPTION: The given world is a structure
(define (marshal-world a-world)
  (list (map marshal-ally (world-allies a-world))
        (map marshal-alien (world-aliens a-world))
        (world-dir a-world)
        (map marshal-shot (world-shots a-world))))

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

#|
;; world -> marshal-world
;; Purpose: To marshal the given world
(define (marshal-world a-world)
  (local [;; X (X -> Y) (X -> Z) -> marshal-X
          ;; Purpose: Marshal the given
          (define (marshal-x an-x f1 f2)
            (list (f1 an-x) (f2 an-x)))]
    (list (map (λ (an-ally) (marshal-x an-ally ally-rocket ally-name))
               (world-allies a-world))
          (map (λ (an-alien) (marshal-x an-alien posn-x posn-y))
               (world-aliens a-world))
          (map (λ (a-shot) (marshal-x a-shot posn-x posn-y))
               (world-shots a-world))
          (world-dir a-world))))

;; marshal-world -> world
;; Purpose: To unmarshal the given world
(define (unmarshal-world a-mw)
  (make-world
   (map (λ (data) (make-ally (first data) (second data)))
        (first a-mw))
   (map (λ (data) (make-posn (first data) (second data)))
        (second a-mw))
   (map (λ (data) (make-posn (first data) (second data)))
        (third a-mw))
   (fourth a-mw)))

;; Tests for marshal-world and unmarshal-world
(define SAMPLE-WORLD
  (make-world (list (make-ally 5 MY-NAME) (make-ally 10 "Alex"))
              (list (make-posn 3 1) (make-posn 4 1))
              (list (make-posn 5 8))
              'left))

(check-expect (unmarshal-world (marshal-world INIT-WORLD))
              INIT-WORLD)

(check-expect (unmarshal-world (marshal-world SAMPLE-WORLD))
              SAMPLE-WORLD)
|#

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


;; Tests for create-alien-army
(check-expect (create-alien-army 0) '())

(check-expect (length (create-alien-army 1)) ALIENS-PER-LINE)

(check-expect (create-alien-army 2)
              (append
               (build-list ALIENS-PER-LINE
                           (λ (i) (make-posn (* (+ ALIEN-LINE-XLOW i) 1) 2)))
               (build-list ALIENS-PER-LINE
                           (λ (i) (make-posn (+ ALIEN-LINE-XLOW i) 0)))))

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



;; purpose, place a rocket at the corrct position
; img, ally, scene -> scene
(define (placeRocket img x y s)
  (place-image img (widthToPix x) y s))
 
 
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


SCREEN-WIDTH
SCREEN-HEIGHT


;the teachpack doesn't use pixels, so I wrote unit conversion functions to get around that

(define (heightToPix x)
  (round (* x (/ SCREEN-HEIGHT MAX-CHARS-VERTICAL))))

(define (widthToPix x)
  (round (* x (/ SCREEN-WIDTH MAX-CHARS-HORIZONTAL))))

(define (pixToHeight x)
  (floor (* x (/ MAX-CHARS-VERTICAL SCREEN-HEIGHT))))

(define (pixToWidth x)
  (round (* x (/ MAX-CHARS-HORIZONTAL SCREEN-WIDTH))))

 
;creates a shot at the rockets position
(define (createShot allies)
  (make-posn  (ally-rocket (findMe allies)) (pixToHeight (ally-y (findMe allies) ) )))

;;I lowkey don't understand why this wasn't put into the teachpack. its a very useful function
(define (findMe a-lor)
            (first (filter (λ (an-ally) (string=? (ally-name an-ally)
                                                  MY-NAME))
                           a-lor)))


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

#|
FIX
;; Tests for process-key
(check-expect (process-key INIT-WORLD "right")
              (make-world (list (make-ally (move-rckt-right INIT-ROCKET) MY-NAME))
                          INIT-LOA
                          INIT-DIR
                          INIT-LOS))

(check-expect (process-key INIT-WORLD "left")
              (make-world (list (make-ally (move-rckt-left INIT-ROCKET) MY-NAME))
                          INIT-LOA
                          INIT-DIR
                          INIT-LOS))

(check-expect (process-key INIT-WORLD " ")
              (make-world (world-allies INIT-WORLD)
                          INIT-LOA
                          INIT-DIR
                          (cons (process-shooting INIT-ROCKET) INIT-LOS)))

(check-expect (process-key INIT-WORLD "m")
              INIT-WORLD)
|#

(define (moveRocketUp ally)
  (make-ally (ally-rocket ally) (ally-name ally) (- (ally-y ally) 5)))

(define (moveRocketListUp L)
  (map moveRocketUp L))

;; loa -> boolean
;; Purpose: Determine if any alien in loa is at or past the left edge
(define (hit-left-edge? a-loa)
  (ormap (λ (an-alien) (<= (posn-x an-alien) 0)) a-loa))

;; loa -> boolean
;; Purpose: Determine if any alien in loa is at or past the right edge
(define (hit-right-edge? a-loa)
  (ormap (λ (an-alien) (>= (posn-x an-alien) (sub1 MAX-CHARS-HORIZONTAL))) a-loa))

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

#|
;; Tests for process-tick
(check-expect (process-tick INIT-WORLD)
              (make-world (world-allies INIT-WORLD)
                          (remove-hit-aliens (move-loa INIT-LOA INIT-DIR)
                                             (move-los INIT-LOS))
                          (cond [(eq? INIT-DIR 'right)
                                 (new-dir-after-right (move-loa INIT-LOA INIT-DIR))]
                                [(eq? INIT-DIR 'left)
                                 (new-dir-after-left (move-loa INIT-LOA INIT-DIR))]
                                [else
                                 (new-dir-after-down (move-loa INIT-LOA INIT-DIR))])
                          (remove-shots (move-los INIT-LOS)
                                        (move-loa INIT-LOA INIT-DIR))))

(check-expect (process-tick (make-world (list (make-ally 2 MY-NAME))
                                        (list (make-posn 1 11))
                                        'left
                                        (list (make-posn 13 0))))
              (make-world (list (make-ally 2 MY-NAME   ))
                          (remove-hit-aliens (list (make-posn 0 11))
                                             (move-los (list (make-posn 13 0))))
                          (new-dir-after-left (list (make-posn 0 11)))
                          (remove-shots (move-los (list (make-posn 13 0)))
                                        (list (make-posn 0 11)))))

(check-expect (process-tick (make-world (list (make-ally 9 MY-NAME))
                                        (list (make-posn 19 1))
                                        'down
                                        '()))
              (make-world (list (make-ally 9 MY-NAME))
                          (remove-hit-aliens (list (make-posn 19 2)) '())
                          (new-dir-after-down (list (make-posn 19 2)))
                          (remove-shots '() (list (make-posn 19 2)))))
|#

#|
Now contained locally inside process-tick. These prove that it works.
;; Test for new-direction-after-tick
(check-expect
 (new-direction-after-tick INIT-ALIEN 'right)
 'right)

(check-expect
 (new-direction-after-tick INIT-ALIEN 'left)
 'left)

(check-expect
 (new-direction-after-tick (make-posn 19 5) 'right)
 'down)

(check-expect
 (new-direction-after-tick (make-posn 0 3) 'left)
 'down)

(check-expect
 (new-direction-after-tick (make-posn 19 5) 'down)
 'left)

(check-expect
 (new-direction-after-tick (make-posn 0 3) 'down)
 'right)
|#

(define (reachedEnd ally)
  (< (ally-y ally) 0)
  )
  
(define (allRocketsWon L)
  (andmap reachedEnd L))
;; world -> Boolean
;; Purpose: Determine if the game is over
(define (game-over? w)
  (allRocketsWon (world-allies w))
  )

;; Tests for game-over?
#|
(check-expect (game-over? INIT-WORLD) #f)

(check-expect (game-over? (make-world (list (make-ally 6 MY-NAME))
                                      (list (make-posn 0 (sub1 MAX-CHARS-VERTICAL)))
                                      'right
                                      (list (make-posn 17 12))))
              #t)

(check-expect (game-over? (make-world (list (make-ally 6 MY-NAME))
                                      (list (make-posn 0 (sub1 MAX-CHARS-VERTICAL)))
                                      'right
                                      '()))
              #t)

(check-expect (game-over? (make-world (list (make-ally 12 MY-NAME))
                                      '()
                                      'right
                                      (list (make-posn 15 6))))
              #t)
|#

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

;; Tests for ally-hit-alien?
(check-expect
 (ally-hit-alien? (make-ally 5 "Player1" (heightToPix 3))
                  (list (make-posn 5 3)))
 #true)

(check-expect
 (ally-hit-alien? (make-ally 5 "Player1" (+ (heightToPix 3) 18))
                  (list (make-posn 5 3)))
 #true)

(check-expect
 (ally-hit-alien? (make-ally 5 "Player1" (+ (heightToPix 3) 40))
                  (list (make-posn 5 3)))
 #false)

(check-expect
 (ally-hit-alien? (make-ally 5 "Player1" (heightToPix 3))
                  '())
 #false)

;; world -> world
;; Purpose: Move an ally that hit an alien back to the bottom of the screen
(define (reset-ally w)
  (local [(define bottom-y (sub1 (image-height E-SCENE)))
          (define a-loa (world-aliens w))]
    (make-world
     (map (λ (an-ally)
            (if (ally-hit-alien? an-ally a-loa)
                (make-ally (ally-rocket an-ally)
                           (ally-name an-ally)
                           bottom-y)
                an-ally))
          (world-allies w))
     a-loa
     (world-dir w)
     (world-shots w))))

;; ADD TESTS PLEASE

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
             (make-world (cons INIT-ALLY allies) aliens dir shots))]
          [else (error (format "Unknown message type received: ~s" 
                               (first a-tpm)))])))

;; ally lor -> lor
;; Purpose: Replace the ally with the same name as new-ally in the given lor
(define (replace-ally new-ally a-lor)
  (map (λ (an-ally)
         (if (string=? (ally-name an-ally) (ally-name new-ally))
             new-ally
             an-ally))
       a-lor))

;; string lor -> lor
;; Purpose: Remove the ally with the given name from the given lor
(define (remove-ally target-name a-lor)
  (filter (λ (an-ally)
            (not (string=? (ally-name an-ally) target-name)))
          a-lor))

