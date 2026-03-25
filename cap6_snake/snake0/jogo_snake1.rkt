#lang racket
(require 2htdp/universe 2htdp/image)

(struct pit (snake goos obstacles))
(struct snake (dir segs eaten));eaten é o contador de goos comidos (*****)
(struct obstacle (segs))
(struct posn (x y))
(struct goo (loc expire type))

(define NORMAL 0)
(define DIAMOND 1)
(define DIMX 30)
(define DIMY 20)
(define TICK-RATE 0.1)

(define SIZE 18)
(define SEG-SIZE 32)

(define MIN-GOOS 5)
(define MIN-OBSTACLES 4)
(define MAX-GOOS 10)
(define MAX-OBSTACLES 6)
(define LEN-OBSTACLE 4)
(define EXPIRATION-TIME 150)

(define WIDTH-PX (* SEG-SIZE DIMX))
(define HEIGHT-PX (* SEG-SIZE DIMY))

(define ENDGAME-TEXT-SIZE 30)

(define OBSTACLE-IMG (bitmap "graphics/Obstacle.png"))                      
(define MT-SCENE (empty-scene WIDTH-PX HEIGHT-PX))
(define GOO-IMG (bitmap "graphics/Goo.png"))
(define DIAMOND-IMG (bitmap "graphics/Goo_special.png"))
(define SEG-IMG (bitmap "graphics/Body.png"))
(define HEAD-IMG (bitmap "graphics/Head.png"))

(define HEAD-LEFT-IMG HEAD-IMG)
(define HEAD-DOWN-IMG (rotate 90 HEAD-LEFT-IMG))
(define HEAD-RIGHT-IMG (flip-horizontal HEAD-LEFT-IMG))
(define HEAD-UP-IMG (flip-vertical HEAD-DOWN-IMG))

(define (can-eat snake goos)
  (cond [(empty? goos) #f]
        [else (if (close? (snake-head snake) (first goos))
                  (first goos);retorna o primeiro goo de goos e finaliza
                  (can-eat snake (rest goos)))]));testa recursivamente se a snake pode comer a cauda de goos

(define (next-pit w)
  (define snake (pit-snake w)); primeiro ela separa a snake e os goos do mundo w
  (define goos (pit-goos w))              ; depois faz goo-to-eat ser uma lista onde o elemento da cabeça
  (define obst (pit-obstacles w))
  (define goo-to-eat (can-eat snake goos)); eh o goo que a snake come, caso contrario a lista eh vazia
  (if goo-to-eat ; se a lista goo-to-eat nao for vazia
      (pit (grow snake (goo-type goo-to-eat)) (age-goo (eat goos goo-to-eat obst) obst) obst); se verdadeiro, crescer a snake, retornado o mundo
      (pit (slither snake) (age-goo goos obst) obst))) ; se falso, movimenta a snake, renova os goos e retorna o mundo

(define (close? s g); s é uma snake e g um goo
  (posn=? s (goo-loc g)));retorna ser a snake s tem mesma posicao se o goo g

(define (eat goos goo-to-eat obst)
  (cons (fresh-goo (goo-type goo-to-eat) obst) (remove goo-to-eat goos)));retorna uma lista com um goo aleatorio na 
                          
(define (grow sn tp)
  (cond [(= tp NORMAL) 
         (snake (snake-dir sn) ;retorna uma snake com mesma direção
           (cons (next-head sn) (snake-segs sn))
           (add1 (snake-eaten sn)))];insere um novo segmento na cabeça de sn
        [else (grow (grow sn NORMAL) NORMAL)]))

(define (slither sn)
  (snake (snake-dir sn)
         (cons (next-head sn) (all-but-last (snake-segs sn)))
         (snake-eaten sn)))

(define (all-but-last segs)
  (cond [(empty? (rest segs)) empty]
        [else (cons (first segs) (all-but-last (rest segs)))]))

(define (next-head sn)
  (define head (snake-head sn));head é o primeiro segumento da snake sn
  (define dir (snake-dir sn));dir é a direção da snake sn
  (cond [(string=? dir "up") (posn-move head 0 -1)];dependendo da direção dir
        [(string=? dir "down") (posn-move head 0 1)];será retornada uma estrutura
        [(string=? dir "left") (posn-move head -1 0)];como a próxima posição da
        [(string=? dir "right") (posn-move head 1 0)]));cabeça 

(define (posn-move p dx dy)
  (posn (+ (posn-x p) dx);retorna a estrutura posn com a nova posicao
        (+ (posn-y p) dy)))

(define (age-goo goos obst)
  (rot (renew goos obst)));aplica a funcao rot, no resultado da função renew aplicada a goos

(define (rot goos)
  (cond [(empty? goos) empty] ;se vazio goos parar e retornar empty (vazio)
        [else (cons (decay (first goos)) (rot (rest goos)))]));caso contrário,

(define (decay g)
  (goo (goo-loc g) (sub1 (goo-expire g)) (goo-type g)));mantem o loc de g e reduz o expire

(define (renew goos obst)
  (cond [(empty? goos) empty];se a lista goos for vazia, retorna empty
        [(rotten? (first goos));se o primeiro de goos estiver expirado
         (cons (fresh-goo (goo-type (first goos)) obst) (renew (rest goos) obst))];retorna uma lista com o novo goo aleatório
        [else                                   ;como cabeça e cauda resultante do renew recursivo com a cauda da lista goos   
         (cons (first goos) (renew (rest goos) obst))]));senão, retorna uma lista com o mesmo goo da cabeça de goos

(define (rotten? g)
  (zero? (goo-expire g)));retorna #t ou #f

(define (list-obstacles n)
  (if (= n 0) 
      '()
      (cons (fresh-obstacle) (list-obstacles (sub1 n)))))

(define (obstacles-number)
  (add1 (random MAX-OBSTACLES)))

(define (build-obstacle len dir pos)
  (if (= len 0) '()
      (cons pos (build-obstacle (sub1 len) dir (next-pos pos dir)))))

(define (next-pos pos dir)
  (cond [(string=? dir "vert") (posn-move pos 1 0)]
        [(string=? dir "horiz") (posn-move pos 0 1)]))
       
(define (fresh-obstacle)
  (return-obstacle LEN-OBSTACLE (return-dir (random 2))))
  
(define (return-dir n)
  (cond [(= n 0) "horiz"]
        [(= n 1) "vert"]))
    
(define (return-obstacle len dir)  
  (build-obstacle len dir (posn (add1 (random (sub1 DIMX)))
                                (add1 (random (sub1 DIMY))))))
  
       (define (list-goos n obst)
  (if (= n 1) 
      (cons (fresh-goo DIAMOND obst) '())
      (cons (fresh-goo NORMAL obst) (list-goos (sub1 n) obst))))

(define (obst-number)
  (max MIN-OBSTACLES (add1 (random MAX-OBSTACLES))))

(define (goos-number)
  (max MIN-GOOS (add1 (random MAX-GOOS))))

(define (fresh-goo tp obst)
  (define pos (posn (add1 (random (sub1 DIMX))) (add1 (random (sub1 DIMY)))))
  (cond [(pos-colliding? pos obst) (fresh-goo tp obst)]
        [else (goo pos EXPIRATION-TIME tp)]));retorna o goo

(define (direct-snake w ke)
  (cond [(dir? ke) (world-change-dir w ke)]
        [else w]))
(define (dir? x)
  (or (key=? x "up")
      (key=? x "down")
      (key=? x "left")
      (key=? x "right")));retorna o resultado do or

(define (opposite-dir? d1 d2)
  (cond [(string=? d1 "up") (string=? d2 "down")];testa o d1 e retorna do teste do d2
        [(string=? d1 "down") (string=? d2 "up")];veja que não foi necessário o uso 
        [(string=? d1 "left") (string=? d2 "right")];de and
        [(string=? d1 "right") (string=? d2 "left")]))

(define (snake+scene snake scene)
  (define snake-placar-scene 
    (img+scene (posn 1 1 ) (text (number->string (snake-eaten snake)) 28 "red") scene)); coloca o placar (*****)
  (define snake-body-scene
    (img-list+scene (snake-body snake) SEG-IMG snake-placar-scene))
  (define dir (snake-dir snake))
  (img+scene (snake-head snake);insere a cabeça da snake na scene
             (cond [(string=? "up" dir) HEAD-UP-IMG]
                   [(string=? "down" dir) HEAD-DOWN-IMG]
                   [(string=? "left" dir) HEAD-LEFT-IMG]
                   [(string=? "right" dir) HEAD-RIGHT-IMG])
             snake-body-scene))

(define (img-type tp)
  (cond [(= tp NORMAL) GOO-IMG]
        [else DIAMOND-IMG]))

(define (img-goos-list+scene posns types scene) 
  (cond [(empty? posns) scene]
        [else (img+scene
               (first posns)
               (img-type (first types))
               (img-goos-list+scene (rest posns) (rest types) scene))]))

(define (img-list+scene posns img scene)
  (cond [(empty? posns) scene]
        [else (img+scene
               (first posns)
               img
               (img-list+scene (rest posns) img scene))]))

(define (img+scene posn img scene)
  (place-image img 
               (* (posn-x posn) SEG-SIZE)
               (* (posn-y posn) SEG-SIZE)
               scene))

(define (obstacle-list+scene obs scene)
  (cond [(empty? obs) scene]
        [else (img-list+scene
               (first obs)
               OBSTACLE-IMG
               (obstacle-list+scene (rest obs) scene))]))
 
(define (goo-list+scene goos scene)
  (define (get-posns-from-goos goos)
    (cond [(empty? goos) empty]
          [else (cons (goo-loc (first goos))
                      (get-posns-from-goos (rest goos)))]))
  (define (get-types-from-goos goos)
    (cond [(empty? goos) empty]
          [else (cons (goo-type (first goos))
                      (get-types-from-goos (rest goos)))]))
  (img-goos-list+scene (get-posns-from-goos goos) (get-types-from-goos goos) scene))

(define (dead? w)
  (define snake (pit-snake w))
  (define obs (pit-obstacles w))
  (or (self-colliding? snake) (wall-colliding? snake) (obstacles-colliding? snake obs)))

(define (render-end w)
  (overlay (text "GAME OVER" ENDGAME-TEXT-SIZE "black")
           (render-pit w)))


(define (obstacles-colliding? snake obs)
  (cond [(empty? obs) #f]
        [(obstacle-colliding? snake (first obs)) #t]
        [else (obstacles-colliding? snake (rest obs))]))
  
(define (obstacle-colliding? snake ob)
  (member-posn? (snake-head snake) ob))
                           
(define (pos-colliding? p ob)
  (cons? (member p ob)))

(define (member-posn? p l)
  (cond [(empty? l) #f]
        [(posn=? p (first l)) #t]
        [ else (member-posn? p (rest l))]))

(define (self-colliding? snake)
  (member-posn? (snake-head snake) (snake-body snake)))

(define (wall-colliding? snake)
  (define x (posn-x (snake-head snake)));x é a abscissa da cabeça da snake
  (define y (posn-y (snake-head snake)));y é a ordenada da cabeça da snake
  (or (= 0 x) (= x DIMX);se x ou y forem bordas retorna #t,
      (= 0 y) (= y DIMY)));caso contrário, retorna #f

(define (posn=? p1 p2)
  (and (= (posn-x p1) (posn-x p2))
       (= (posn-y p1) (posn-y p2))))

(define (snake-head sn)
  (first (snake-segs sn)))

(define (snake-body sn)
  (rest (snake-segs sn)))

(define (snake-tail sn)
  (last (snake-segs sn)))

(define (snake-change-dir sn d)
  (snake d (snake-segs sn) (snake-eaten sn))); (*****)

(define (start-snakes)
  (define obst (list-obstacles (obst-number)))
  (big-bang (list (pit (snake "right" (list (posn 3 3)) 0)
                    (list-goos (goos-number) obst)
                    obst)
                (pit (snake "left" (list (posn (- DIMX 3) (- DIMY 3))) 0)
                    (list-goos (goos-number) obst)
                    obst))
            (on-tick next-pit TICK-RATE)
            (on-key direct-snakes)
            (to-draw render-pit)
            (stop-when any-dead? render-end)))

(define (any-dead? ws)
  (ormap dead? ws))

(define (direct-snakes ws ke)
  (cond [(key=? ke "w") (world-change-dir (first ws) "up")]
        [(key=? ke "s") (world-change-dir (first ws) "down")]
        [(key=? ke "a") (world-change-dir (first ws) "left")]
        [(key=? ke "d") (world-change-dir (first ws) "right")]
        [(key=? ke "up") (world-change-dir (second ws) "up")]
        [(key=? ke "down") (world-change-dir (second ws) "down")]
        [(key=? ke "left") (world-change-dir (second ws) "left")]
        [(key=? ke "right") (world-change-dir (second ws) "right")]
        [else ws]))


(define (render-pit ws)
  (overlay/xy (text "Snake 1: " 20 "blue")
              10 10
              (overlay/xy (text (number->string (snake-eaten (pit-snake (first ws)))) 20 "blue")
                          120 10
                          (overlay/xy (text "Snake 2: " 20 "yellow")
                                      10 40
                                      (overlay/xy (text (number->string (snake-eaten (pit-snake (second ws)))) 20 "yellow")
                                                  120 40
                                                  (overlay (render-pit-helper (first ws))
                                                           (render-pit-helper (second ws))))))))

(define (render-pit-helper w)
  (snake+scene (pit-snake w)
               (goo-list+scene (pit-goos w)
                               (obstacle-list+scene (pit-obstacles w) MT-SCENE))))

(define (world-change-dir ws d)
  (list (world-change-dir-helper (first ws) d)
        (second ws)))

(define (world-change-dir-helper w d)
  (define the-snake (pit-snake w))
  (cond [(and (opposite-dir? (snake-dir the-snake) d)
              (cons? (rest (snake-segs the-snake))))
         (stop-with w)]
        [else (pit (snake-change-dir the-snake d)
                   (pit-goos w)
                   (pit-obstacles w))]))

(start-snakes)

