;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname |Server-V7 (but it actually works, hopefully) (1)|) (read-case-sensitive #t) (teachpacks ((lib "universe.rkt" "teachpack" "2htdp") (lib "image.rkt" "teachpack" "2htdp"))) (htdp-settings #(#t constructor repeating-decimal #f #t none #f ((lib "universe.rkt" "teachpack" "2htdp") (lib "image.rkt" "teachpack" "2htdp")) #f)))
(require APS-Aliens-Attack)
(require 2htdp/image)
(require 2htdp/universe)

;; A universe is a (listof iworld), where each iworld has a unique name
;; A rocket is an image-x
;; An alien is a posn: (make-posn image-x image-y)
;; A (listof alien), loa, is either:
;;    1. empty
;;    2. (cons alien loa)
;; An alien-direction is either:
;;    1. 'right
;;    2. 'left
;;    3. 'down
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
;; An ally is a structure (define struct ally (rocket name y))
;; A lor is a (listof ally)
;; A world is either:
;;    1. 'uninitialized
;;    2. (make-world lor loa dir los)
;; A marshalled ally (mr) is a (list image-x string number)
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

;; Sample instances of universe
(define INIT-UNIV '())
(define A-UNIV (list iworld1 iworld2))

;; Z -> universe
;; Purpose: Run the chat server
(define (run-server a-z)
  (universe INIT-UNIV
            (on-new add-player)
            (on-msg process-message)
            (on-disconnect rm-player)))

;; Sample values
(define NUM-ALIEN-LINES 6)
(define ALIENS-PER-LINE 12)
(define ALIEN-LINE-XLOW
  (- (floor (/ MAX-CHARS-HORIZONTAL 2))
     (floor (/ ALIENS-PER-LINE 2))))
(define ALIEN-LINE-XHIGH
  (sub1 (+ (floor (/ MAX-CHARS-HORIZONTAL 2))
           (floor (/ ALIENS-PER-LINE 2)))))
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
(define-struct ally (rocket name y))
(define-struct world (allies aliens dir shots))
(define INIT-ROCKET (/ MAX-CHARS-HORIZONTAL 2))
(define INIT-LOR '())
(define INIT-LOA (create-alien-army NUM-ALIEN-LINES))
(define INIT-DIR 'right)
(define INIT-LOS '())

;; ally -> mr
;; Purpose: Marshal the given ally
(define (marshal-ally an-ally)
  (list (ally-rocket an-ally) (ally-name an-ally) (ally-y an-ally)))

;; alien -> ma
;; Purpose Marshal the given alien
(define (marshal-alien an-alien)
  (list (posn-x an-alien) (posn-y an-alien)))

;; shot -> ms
;; Purpose: Marshal the given shot
(define (marshal-shot a-shot)
  (if (eq? a-shot NO-SHOT)
      NO-SHOT
      (list (posn-x a-shot) (posn-y a-shot))))

;; world -> mw
;; Purpose: Marshal the given world
;; ASSUMPTION: The given world is a structure
(define (marshal-world a-world)
  (list (map marshal-ally (world-allies a-world))
        (map marshal-alien (world-aliens a-world))
        (world-dir a-world)
        (map marshal-shot (world-shots a-world))))

;; universe iworld -> bundle
;; Purpose: Add new world to the universe
(define (add-player a-univ an-iw)
  (cond
    [(member? (iworld-name an-iw) (map iworld-name a-univ))
     (make-bundle a-univ '() (list an-iw))]
    [(empty? a-univ)
     (make-bundle
      (cons an-iw a-univ)
      (list (make-mail
             an-iw
             (cons 'start
                   (marshal-world
                    (make-world (list (make-ally INIT-ROCKET
                                                 (iworld-name an-iw)
                                                 0))
                                INIT-LOA
                                INIT-DIR
                                INIT-LOS)))))
      '())]
    [else
     (make-bundle
      (cons an-iw a-univ)
      (cons (make-mail (first a-univ)
                       (list 'send-world (iworld-name an-iw)))
            (map
             (λ (iw)
               (make-mail
                iw
                (list 'new-ally (list INIT-ROCKET (iworld-name an-iw) 0)))) 
             a-univ))
      '())]))

;; universe iworld -> bundle
;; Purpose: Remove a player from the game
(define (rm-player a-univ an-iw)
  (local
    [(define new-univ (filter (λ (iw)
                                (not (string=? (iworld-name iw)
                                               (iworld-name an-iw))))
                              a-univ))]
    (make-bundle
     new-univ
     (map (λ (iw)
            (make-mail iw
                       (list 'rm-ally (iworld-name an-iw))))
          new-univ)
     '())))

;; universe iworld tsm -> bundle
;; Purpose: To process the given message from the given world
(define (process-message a-univ an-iw a-tsm)
  (local
    [(define tag (first a-tsm))
     (define send-list (if (eq? tag 'world-back)
                           (filter (λ (iw) (string=? (iworld-name iw)
                                                     (second a-tsm)))
                                   a-univ)
                           (filter
                            (λ (iw) (not (string=? (iworld-name iw)
                                                   (iworld-name an-iw))))
                            a-univ)))]
    (cond [(eq? tag 'rckt-move)
           (make-bundle
            a-univ
            (map (λ (iw) (make-mail iw a-tsm)) send-list)
            '())]
          
          [(eq? tag 'world-back)
 (make-bundle
  a-univ
  (list
   (make-mail
    (first send-list)
    (cons 'start
          (cons
           (cons
            (list INIT-ROCKET
                  (second a-tsm)
                  (sub1 (image-height E-SCENE)))
            (third a-tsm))
           (rest (rest (rest a-tsm)))))))
  '())]
          [(eq? tag 'new-shot)
   (make-bundle
    a-univ
    (map (λ (iw) (make-mail iw a-tsm)) send-list)
    '())]
          [(eq? tag 'world-back)
           (make-bundle
            a-univ
            (list (make-mail
                   (first send-list)
                   (cons 'start
                         (rest (rest a-tsm)))))
            '())]
          [else
           (error (format "Unknown message received by server: ~s."
                          a-tsm))])))