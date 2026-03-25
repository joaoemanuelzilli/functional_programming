#lang racket
(require 2htdp/image 2htdp/universe)

(struct orc-world (player lom attack# target) #:transparent #:mutable)
(struct player (health agility strength armor) #:transparent #:mutable)
(struct monster (image [health #:mutable]) #:transparent)
(struct orc monster (club) #:transparent)
(struct hydra monster () #:transparent)
(struct slime monster (sliminess) #:transparent)
(struct brigand monster () #:transparent)

;; -----------------------------------------------------------------------------
;; CONSTANTES

;; atributos do player
(define MAX-HEALTH 35)
(define MAX-AGILITY 35)
(define MAX-STRENGTH 35)
(define MAX-ARMOR 35)

;; ataques
(define ATTACKS# 4)
(define STAB-DAMAGE 2)
(define FLAIL-DAMAGE 3)
(define HEALING 8)

;; atributos do monstro 
(define MONSTER# 12)
(define PER-ROW 4)
(unless (zero? (remainder MONSTER# PER-ROW))
  (error 'constraint "ERROR "))

(define MONSTER-HEALTH0 9)
(define CLUB-STRENGTH 8)
(define SLIMINESS 5)

(define HEALTH-DAMAGE -2)
(define AGILITY-DAMAGE -3)
(define STRENGTH-DAMAGE -4)

(define STRENGTH "FORÇA")
(define AGILITY "AGILIDADE")
(define HEALTH "SAÚDE")
(define LOSE  "YOU LOSE")
(define WIN "YOU WIN")
(define DEAD "DEAD")
(define REMAINING "Ataques Restantes: ")
(define INSTRUCTIONS-2 "Selecione o monstro usando as setas")
(define INSTRUCTIONS-1
  "      | < A > Atacar                     | < W > Pegar Armadura
      | < S > Atacar em Área    | < Z >  Recuperar Força
      | < D > Curar                     | < X >  Recuperar Agilidade |")

(define HEALTH-BAR-HEIGHT 12)
(define HEALTH-BAR-WIDTH  50)

(define ORC (bitmap "graphics/7orc.png"))
(define HYDRA (bitmap "graphics/7hydra.png"))
(define SLIME (bitmap "graphics/7slime.png"))
(define BRIGAND (bitmap "graphics/7brigand.png"))
(define PLAYER-IMAGE  (bitmap "graphics/1player.png"))
(define BACKGROUND (bitmap "graphics/7background.jpg"))

(define PIC-LIST (list ORC HYDRA SLIME BRIGAND))
(define w (apply max (map image-width PIC-LIST)))
(define h (apply max (map image-height PIC-LIST)))

(define FRAME (rectangle w h 'outline 'black))
(define TARGET (circle (- (/ w 2) 2) 'outline 'crimson))

(define ORC-IMAGE     (overlay ORC FRAME))
(define HYDRA-IMAGE   (overlay HYDRA FRAME))
(define SLIME-IMAGE   (overlay SLIME FRAME))
(define BRIGAND-IMAGE (overlay BRIGAND FRAME))

(define V-SPACER (rectangle 0 10 "solid" "white"))
(define H-SPACER (rectangle 10 0 "solid" "white"))

(define AGILITY-COLOR "blue")
(define HEALTH-COLOR "red")
(define STRENGTH-COLOR "green") 
(define MONSTER-COLOR "red")
(define MESSAGE-COLOR "red")
(define ATTACK-COLOR "red")

(define HEALTH-SIZE (- HEALTH-BAR-HEIGHT 4))
(define DEAD-TEXT-SIZE (- HEALTH-BAR-HEIGHT 2))
(define INSTRUCTION-TEXT-SIZE 16)
(define MESSAGES-SIZE 40)

(define INSTRUCTION-TEXT
  (above 
   (text INSTRUCTIONS-2 (- INSTRUCTION-TEXT-SIZE 2) "white")
   (text INSTRUCTIONS-1 (- INSTRUCTION-TEXT-SIZE 4) "white")))

(define DEAD-TEXT (text DEAD DEAD-TEXT-SIZE "red"))
                                 
(define (play) 
  (big-bang (initialize-orc-world)
            (on-key player-acts-on-monsters) 
            (to-draw render-orc-battle)
            (stop-when end-of-orc-battle? render-the-end)))

(define (initialize-orc-world)
  (define player0 (initialize-player))
  (define lom0 (initialize-monsters))
  (orc-world player0 lom0 (random-number-of-attacks player0) 0))

(define (player-acts-on-monsters w k)
  (cond 
    [(zero? (orc-world-attack# w)) w]
    
    [(key=? "a" k) (stab w)]
    [(key=? "d" k) (heal w)]
    [(key=? "s" k) (flail w)]
    
    [(key=? "right" k) (move-target w +1)]
    [(key=? "left" k)  (move-target w -1)]
    [(key=? "down" k)  (move-target w (+ PER-ROW))]
    [(key=? "up" k)    (move-target w (- PER-ROW))]
    
    [(key=? "e" k) (end-turn w)]
    
    [(key=? "w" k) (collect-armor w)] ; coletar armadura
    [(key=? "z" k) (regain-strength w)] ; recuperar força
    [(key=? "x" k) (regain-agility w)] ; recuperar agilidade
    [else w])
  (give-monster-turn-if-attack#=0 w)
  w)

(define (render-orc-battle w)
  (underlay BACKGROUND
    (render-orc-world w (orc-world-target w) (instructions w))))

(define (end-of-orc-battle? w)
  (or (win? w) (lose? w)))

(define (render-the-end w)
  (underlay BACKGROUND
           (render-orc-world w #f (message (if (lose? w) LOSE WIN)))))

(define (initialize-player) 
  (player MAX-HEALTH MAX-AGILITY MAX-STRENGTH 0)) ;armadura começa zerada

;; Lista aleatória de monstros
(define (initialize-monsters)
  ;; monstros aleatórios 
  (define (create-monster _)
    (define health (random+ MONSTER-HEALTH0))
    (case (random 4)
      [(0) (orc ORC-IMAGE health (random+ CLUB-STRENGTH))]
      [(1) (hydra HYDRA-IMAGE health)]
      [(2) (slime SLIME-IMAGE health (random+ SLIMINESS))]
      [(3) (brigand BRIGAND-IMAGE health)]
      [else (error "can't happen")]))
  (build-list MONSTER# create-monster))

;; Gera qnts ataques o player tem
(define (random-number-of-attacks p)
  (random-quotient (player-agility p)
                   ATTACKS#))

(define (move-target w n) 
  (set-orc-world-target! w (modulo (+ n (orc-world-target w)) MONSTER#)))

(define (end-turn w)
  (set-orc-world-attack#! w 0))
 
(define (heal w)
  (decrease-attack# w)
  (player-health+ (orc-world-player w) HEALING))

(define (stab w)
  (decrease-attack# w)
  (define target (current-target w))
  (define damage 
    (random-quotient (player-strength (orc-world-player w)) 
                     STAB-DAMAGE))
  ;; redução de dano pela armadura
  (define armor (player-armor (orc-world-player w)))
  (set! damage (- damage armor)) ; reduz dano dependendo da armadura
  (if (< damage 0) 
    (set! damage 0) 
    (damage-monster target damage)))

(define (flail w)
  (decrease-attack# w)
  (define target (current-target w))
  (define alive (filter monster-alive? (orc-world-lom w)))
  (define pick# 
    (min
     (random-quotient (player-strength (orc-world-player w)) 
                      FLAIL-DAMAGE)
     (length alive)))
  (define getem (cons target (take alive pick#)))
  (for-each (lambda (m) (damage-monster m 1)) getem))

;; diminui o num de ataques restantes 
(define (decrease-attack# w)
  (set-orc-world-attack#! w (sub1 (orc-world-attack# w))))

(define (damage-monster m delta)
  (set-monster-health! m (interval- (monster-health m) delta)))

(define (current-target w)
  (list-ref (orc-world-lom w) (orc-world-target w)))

;; os monstros atacam se for a vez deles
(define (give-monster-turn-if-attack#=0 w)
  (when (zero? (orc-world-attack# w))
    (define player (orc-world-player w))
    (all-monsters-attack-player player (orc-world-lom w))
    (set-orc-world-attack#! w (random-number-of-attacks player))))
 
;; atacam o player 
(define (all-monsters-attack-player player lom) 
  (define armor (player-armor player)) ; pega armadura
  (define (one-monster-attacks-player monster)
    (cond
      [(orc? monster)
       (player-health+ player (max 0 (- (random- (orc-club monster)) armor)))] ; reduz o dano
      [(hydra? monster)
       (player-health+ player (max 0 (- (random- (monster-health monster)) armor)))]  ; reduz o dano
      [(slime? monster) 
       (player-health+ player -1)
       (player-agility+ player (random- (slime-sliminess monster)))
       (player-armor+ player -1)] ; reduz o dano
      [(brigand? monster) 
       (case (random 3)
         [(0) (player-health+ player HEALTH-DAMAGE)]
         [(1) (player-agility+ player AGILITY-DAMAGE)]
         [(2) (player-strength+ player STRENGTH-DAMAGE)])]))
  (for-each one-monster-attacks-player (filter monster-alive? lom)))

(define (player-update! setter selector max-value)
  (lambda (player delta)
    (setter player 
            (interval+ (selector player) delta max-value))))

;; atualiza seus atributos
(define player-health+ 
  (player-update! set-player-health! player-health MAX-HEALTH))

(define player-agility+ 
  (player-update! set-player-agility! player-agility MAX-AGILITY))
 
(define player-strength+ 
  (player-update! set-player-strength! player-strength MAX-STRENGTH))
                                                                  
(define player-armor+ 
  (player-update! set-player-armor! player-armor MAX-ARMOR))

;; renderiza os monstros e o player com as imagens
(define (render-orc-world w with-target additional-text)
  (define i-player  (render-player (orc-world-player w)))
  (define i-monster (render-monsters (orc-world-lom w) with-target))
  (above V-SPACER
         (beside H-SPACER
                 i-player
                 H-SPACER H-SPACER H-SPACER 
                 (above i-monster
                        V-SPACER V-SPACER V-SPACER 
                        additional-text)
                 H-SPACER)
         V-SPACER))

;; função para aumentar a armadura
(define (increase-armor player amount)
  (player-armor+ player amount))

(define (collect-armor w)
  (increase-armor (orc-world-player w) 5)
  w)

;; função para recuperar força
(define (regain-strength w)
  (define strength-increase 5) ; Define how much strength increases
  (player-strength+ (orc-world-player w) strength-increase) ; Increase strength
  w)

;; função para recuperar aglidade
(define (regain-agility w)
  (define agility-increase 5) ; Define how much agility increases
  (player-agility+ (orc-world-player w) agility-increase) ; Increase agility
  w)

;; renderiza o player com os 4 atributos e suas barras
(define (render-player p)
  (above/align 
   "left"
   (status-bar (player-strength p) MAX-STRENGTH STRENGTH-COLOR STRENGTH)
   V-SPACER
   (status-bar (player-agility p) MAX-AGILITY AGILITY-COLOR AGILITY)
   V-SPACER
   (status-bar (player-health p) MAX-HEALTH HEALTH-COLOR HEALTH)
   V-SPACER
   (status-bar (player-armor p) MAX-ARMOR "orange" "ARMADURA")
   V-SPACER V-SPACER V-SPACER
   PLAYER-IMAGE))

(define (status-bar v-current v-max color label)
  (define w (* (/ v-current v-max) HEALTH-BAR-WIDTH))
  (define f (rectangle w HEALTH-BAR-HEIGHT 'solid color))
  (define b (rectangle HEALTH-BAR-WIDTH HEALTH-BAR-HEIGHT 'outline color))
  (define bar (overlay/align 'left 'top f b))
  (beside bar H-SPACER (text label HEALTH-SIZE color)))
(define (message str)
  (text str MESSAGES-SIZE MESSAGE-COLOR))

(define (instructions w)
  (define na (number->string (orc-world-attack# w)))
  (define ra (string-append REMAINING na))
  (above (text ra INSTRUCTION-TEXT-SIZE ATTACK-COLOR) INSTRUCTION-TEXT))

(define (render-monsters lom with-target)
  (define target
    (if (number? with-target) 
        (list-ref lom with-target)
        'a-silly-symbol-that-cannot-be-eq-to-an-orc))
  (define (render-one-monster m)
    (define image
      (if (eq? m target)
          (overlay TARGET (monster-image m))
          (monster-image m)))
    (define health (monster-health m))
    (define health-bar
      (if (= health 0)
          (overlay DEAD-TEXT (status-bar 0 1 'black ""))
          (status-bar health MONSTER-HEALTH0 MONSTER-COLOR "")))
    (above health-bar image))
  
  (arrange (map render-one-monster lom)))

(define (arrange lom)
  (cond
    [(empty? lom) empty-image]
    [else (define row-image (apply beside (take lom PER-ROW)))
          (above row-image (arrange (drop lom PER-ROW)))]))

;; o player venceu?
(define (win? w)
  (all-dead? (orc-world-lom w)))

;; o player perdeu?
(define (lose? w) 
  (player-dead? (orc-world-player w)))

;; o player morreu?
(define (player-dead? p)
  (or (= (player-health p) 0) 
      (= (player-agility p) 0)
      (= (player-strength p) 0)))

;; tem algum monstro vivo?
(define (all-dead? lom)
  (not (ormap monster-alive? lom)))

(define (monster-alive? m)
  (> (monster-health m) 0))
                             
;; aux: num aleatórilos
(define (random-quotient x y)
  (define div (quotient x y))
  (if (> 0 div) 0 (random+ (add1 div))))

(define (random+ n)
  (add1 (random n)))

(define (random- n)
  (- (add1 (random n))))

(define (interval- n m (max-value 100))
  (min (max 0 (- n m)) max-value))

(define (interval+ n m (max-value 100))
  (interval- n (- m) max-value))