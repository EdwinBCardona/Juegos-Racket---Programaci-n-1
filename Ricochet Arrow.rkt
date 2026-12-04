(require (lib "graphics.ss" "graphics"))
(open-graphics)
(define ventana1 (open-viewport "Ricochet Arrow" 1000 700))
(define pantalla (open-pixmap "buffer" 1000 700))
(define fondo (open-pixmap "fondo" 1000 700))

(define arenaClara (make-rgb 0.96 0.88 0.65))
(define arenaOscura (make-rgb 0.68 0.52 0.30))
(define sombra (make-rgb 0.50 0.37 0.21))
(define polvo (make-rgb 0.92 0.82 0.62))
(define piedraClara (make-rgb 0.62 0.45 0.25))
(define piedraBrillo (make-rgb 0.78 0.60 0.37))
(define piedraOscura (make-rgb 0.30 0.19 0.09))
(define mortero (make-rgb 0.38 0.26 0.13))
(define cactus (make-rgb 0.10 0.55 0.15))
(define cactusClaro (make-rgb 0.30 0.78 0.32))
(define cactusOscuro (make-rgb 0.04 0.33 0.10))
(define rocaGris (make-rgb 0.50 0.48 0.45))
(define rocaClara (make-rgb 0.70 0.68 0.63))
(define hueso (make-rgb 0.97 0.96 0.86))
(define huesoSombra (make-rgb 0.72 0.70 0.58))
(define cavidad (make-rgb 0.22 0.17 0.12))
(define verdeZombi (make-rgb 0.20 0.95 0.20))
(define trapo (make-rgb 0.70 0.15 0.10))
(define verdeIrl (make-rgb 0.10 0.60 0.20))
(define verdeIrl2 (make-rgb 0.05 0.38 0.10))
(define piel (make-rgb 1.00 0.80 0.60))
(define naranja (make-rgb 1.00 0.50 0.00))
(define cafe (make-rgb 0.45 0.28 0.10))
(define oro (make-rgb 1.00 0.85 0.10))
(define acero (make-rgb 0.55 0.55 0.62))
(define estela (make-rgb 1.00 0.95 0.70))

(define velocidad 10)
(define esqW 36)
(define esqH 48)

(define muroX (make-vector 8 0))
(define muroY (make-vector 8 0))
(define muroW (make-vector 8 0))
(define muroH (make-vector 8 0))
(define esqX (make-vector 6 0))
(define esqY (make-vector 6 0))
(define esqVivo (make-vector 6 0))
(define jugador (make-vector 2 0))
(define flecha (make-vector 5 0))
(define rastroX (make-vector 8 0))
(define rastroY (make-vector 8 0))
(define colorPiso (vector 0.88 0.74 0.46))
(define juego (vector 1 0 0 0 1 0 0))

(define (nivel) (vector-ref juego 0))
(define (total) (vector-ref juego 1))
(define (px) (vector-ref jugador 0))
(define (py) (vector-ref jugador 1))
(define (fx) (vector-ref flecha 0))
(define (fy) (vector-ref flecha 1))
(define (fdx) (vector-ref flecha 2))
(define (fdy) (vector-ref flecha 3))

(define (par? n)
  (cond ((= n 0) #t)
        ((= n 1) #f)
        (else (par? (- n 2)))))

(define (tic)
  (if (>= (vector-ref juego 6) 23)
      (vector-set! juego 6 0)
      (vector-set! juego 6 (+ (vector-ref juego 6) 1))))

(define (poner-muro i x y w h)
  (begin
    (vector-set! muroX i x)
    (vector-set! muroY i y)
    (vector-set! muroW i w)
    (vector-set! muroH i h)))

(define (poner-esqueleto i x y)
  (begin
    (vector-set! esqX i x)
    (vector-set! esqY i y)
    (vector-set! esqVivo i 1)))

(define (poner-jugador x y)
  (begin
    (vector-set! jugador 0 x)
    (vector-set! jugador 1 y)))

(define (poner-color-piso r g b)
  (begin
    (vector-set! colorPiso 0 r)
    (vector-set! colorPiso 1 g)
    (vector-set! colorPiso 2 b)))

(define (poner-paredes)
  (begin
    (poner-muro 0 0 0 1000 20)
    (poner-muro 1 0 680 1000 20)
    (poner-muro 2 0 0 20 700)
    (poner-muro 3 980 0 20 700)))

(define (cargar-nivel n)
  (begin
    (poner-paredes)
    (vector-set! juego 2 0)
    (vector-set! juego 4 1)
    (cond
      ((= n 1)
       (begin
         (poner-color-piso 0.88 0.74 0.46)
         (vector-set! juego 1 3)
         (vector-set! juego 3 6)
         (vector-set! juego 5 5)
         (poner-jugador 150 600)
         (poner-muro 4 490 220 30 460)
         (poner-esqueleto 0 300 150)
         (poner-esqueleto 1 750 450)
         (poner-esqueleto 2 850 120)))
      ((= n 2)
       (begin
         (poner-color-piso 0.92 0.62 0.38)
         (vector-set! juego 1 4)
         (vector-set! juego 3 5)
         (vector-set! juego 5 7)
         (poner-jugador 100 350)
         (poner-muro 4 300 100 30 300)
         (poner-muro 5 600 300 30 380)
         (poner-muro 6 700 120 200 30)
         (poner-esqueleto 0 420 550)
         (poner-esqueleto 1 450 120)
         (poner-esqueleto 2 820 520)
         (poner-esqueleto 3 800 220)))
      (else
       (begin
         (poner-color-piso 0.66 0.50 0.44)
         (vector-set! juego 1 5)
         (vector-set! juego 3 4)
         (vector-set! juego 5 8)
         (poner-jugador 880 600)
         (poner-muro 4 200 150 400 30)
         (poner-muro 5 200 400 30 280)
         (poner-muro 6 500 300 30 300)
         (poner-muro 7 700 150 30 250)
         (poner-esqueleto 0 100 100)
         (poner-esqueleto 1 350 300)
         (poner-esqueleto 2 420 550)
         (poner-esqueleto 3 620 400)
         (poner-esqueleto 4 840 120))))))

(define (banda-piso k)
  (if (= k 14)
      (display "")
      (begin
        ((draw-solid-rectangle fondo)(make-posn 0 (* k 50)) 1000 50
         (make-rgb (- (vector-ref colorPiso 0) (* k 0.012))
                   (- (vector-ref colorPiso 1) (* k 0.012))
                   (- (vector-ref colorPiso 2) (* k 0.010))))
        (banda-piso (+ k 1)))))

(define (motas k)
  (if (= k 0)
      (display "")
      (begin
        ((draw-solid-rectangle fondo)(make-posn (+ 20 (random 940)) (+ 20 (random 640))) (+ 2 (random 6)) 2 arenaOscura)
        ((draw-solid-rectangle fondo)(make-posn (+ 20 (random 940)) (+ 20 (random 640))) 2 2 arenaClara)
        (motas (- k 1)))))

(define (un-cactus x y)
  (begin
    ((draw-solid-ellipse fondo)(make-posn (- x 8) (+ y 38)) 40 12 sombra)
    ((draw-solid-rectangle fondo)(make-posn (- x 10) (+ y 14)) 10 6 cactus)
    ((draw-solid-rectangle fondo)(make-posn (- x 10) (+ y 6)) 6 14 cactus)
    ((draw-solid-rectangle fondo)(make-posn (+ x 12) (+ y 22)) 10 6 cactus)
    ((draw-solid-rectangle fondo)(make-posn (+ x 16) (+ y 12)) 6 16 cactus)
    ((draw-solid-rectangle fondo)(make-posn x y) 12 44 cactus)
    ((draw-solid-rectangle fondo)(make-posn x y) 3 44 cactusClaro)
    ((draw-solid-rectangle fondo)(make-posn (+ x 9) y) 3 44 cactusOscuro)
    ((draw-solid-rectangle fondo)(make-posn (+ x 5) (+ y 6) ) 2 2 "yellow")
    ((draw-solid-rectangle fondo)(make-posn (+ x 5) (+ y 18)) 2 2 "yellow")
    ((draw-solid-rectangle fondo)(make-posn (+ x 5) (+ y 30)) 2 2 "yellow")))

(define (roca x y)
  (begin
    ((draw-solid-ellipse fondo)(make-posn (+ x 4) (+ y 14)) 34 10 sombra)
    ((draw-solid-ellipse fondo)(make-posn x y) 34 22 rocaGris)
    ((draw-solid-ellipse fondo)(make-posn (+ x 4) (+ y 3)) 16 9 rocaClara)))

(define (calavera-vaca x y)
  (begin
    ((draw-line fondo)(make-posn (+ x 4) (+ y 8))(make-posn (- x 16) (- y 4)) hueso)
    ((draw-line fondo)(make-posn (+ x 4) (+ y 9))(make-posn (- x 16) (- y 3)) hueso)
    ((draw-line fondo)(make-posn (+ x 30) (+ y 8))(make-posn (+ x 50) (- y 4)) hueso)
    ((draw-line fondo)(make-posn (+ x 30) (+ y 9))(make-posn (+ x 50) (- y 3)) hueso)
    ((draw-solid-ellipse fondo)(make-posn x (+ y 20)) 34 8 sombra)
    ((draw-solid-ellipse fondo)(make-posn x y) 34 24 hueso)
    ((draw-solid-ellipse fondo)(make-posn (+ x 7) (+ y 7)) 7 7 "black")
    ((draw-solid-ellipse fondo)(make-posn (+ x 20) (+ y 7)) 7 7 "black")
    ((draw-solid-rectangle fondo)(make-posn (+ x 14) (+ y 18)) 6 4 huesoSombra)))

(define (juntas xc yr xfin ymax)
  (if (>= xc xfin)
      (display "")
      (begin
        ((draw-line fondo)(make-posn xc yr)(make-posn xc (if (> (+ yr 12) ymax) ymax (+ yr 12))) mortero)
        (juntas (+ xc 24) yr xfin ymax))))

(define (ladrillos-fila x y w h r)
  (if (>= (+ y (* r 12)) (+ y h))
      (display "")
      (begin
        ((draw-line fondo)(make-posn x (+ y (* r 12)))(make-posn (+ x w) (+ y (* r 12))) mortero)
        (juntas (+ x (if (par? r) 0 12)) (+ y (* r 12)) (+ x w) (+ y h))
        (ladrillos-fila x y w h (+ r 1)))))

(define (pintar-muro x y w h)
  (begin
    ((draw-solid-rectangle fondo)(make-posn x y) w h piedraClara)
    (ladrillos-fila x y w h 0)
    ((draw-solid-rectangle fondo)(make-posn x y) w 3 piedraBrillo)
    ((draw-solid-rectangle fondo)(make-posn x y) 3 h piedraBrillo)
    ((draw-solid-rectangle fondo)(make-posn x (- (+ y h) 3)) w 3 piedraOscura)
    ((draw-solid-rectangle fondo)(make-posn (- (+ x w) 3) y) 3 h piedraOscura)))

(define (sombras-muros i)
  (if (= i (vector-ref juego 5))
      (display "")
      (begin
        ((draw-solid-rectangle fondo)(make-posn (+ (vector-ref muroX i) 8) (+ (vector-ref muroY i) 8))
                                     (vector-ref muroW i) (vector-ref muroH i) sombra)
        (sombras-muros (+ i 1)))))

(define (muros-fondo i)
  (if (= i (vector-ref juego 5))
      (display "")
      (begin
        (pintar-muro (vector-ref muroX i) (vector-ref muroY i) (vector-ref muroW i) (vector-ref muroH i))
        (muros-fondo (+ i 1)))))

(define (preparar-fondo)
  (begin
    (banda-piso 0)
    (motas 140)
    (calavera-vaca 130 440)
    (roca 260 640)
    (roca 750 620)
    (roca 400 60)
    (roca 680 540)
    (un-cactus 60 60)
    (un-cactus 935 300)
    (un-cactus 560 630)
    (sombras-muros 0)
    (muros-fondo 0)))

(define (balanceo i)
  (if (< (vector-ref juego 6) 12)
      (if (par? i) 0 2)
      (if (par? i) 2 0)))

(define (dibujar-huesos ex ey)
  (begin
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 5) (- ey 1)) 26 22 "black")
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 6) ey) 24 20 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 25) ey) 5 20 huesoSombra)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 10) (+ ey 6)) 6 7 "black")
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 20) (+ ey 6)) 6 7 "black")
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 12) (+ ey 8)) 3 3 verdeZombi)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 22) (+ ey 8)) 3 3 verdeZombi)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 17) (+ ey 12)) 2 3 "black")
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 10) (+ ey 16)) 16 4 "black")
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 12) (+ ey 16)) 2 3 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 17) (+ ey 16)) 2 3 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 22) (+ ey 16)) 2 3 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 16) (+ ey 20)) 4 4 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 9) (+ ey 23)) 18 13 cavidad)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 16) (+ ey 23)) 4 14 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 8) (+ ey 24)) 20 2 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 9) (+ ey 28)) 18 2 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 10) (+ ey 32)) 16 2 huesoSombra)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 10) (+ ey 36)) 16 5 trapo)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 4) (+ ey 23)) 4 8 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 3) (+ ey 31)) 4 9 huesoSombra)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 28) (+ ey 23)) 4 8 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 29) (+ ey 31)) 4 9 huesoSombra)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 12) (+ ey 41)) 4 7 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 20) (+ ey 41)) 4 7 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 10) (+ ey 47)) 8 3 huesoSombra)
    ((draw-solid-rectangle pantalla)(make-posn (+ ex 19) (+ ey 47)) 8 3 huesoSombra)))

(define (dibujar-esqueleto ex ey i)
  (begin
    ((draw-solid-ellipse pantalla)(make-posn (- ex 1) (+ ey 44)) 40 10 sombra)
    (dibujar-huesos ex (+ ey (balanceo i)))))

(define (dibujar-esqueletos i)
  (if (= i (total))
      (display "")
      (begin
        (if (= (vector-ref esqVivo i) 1)
            (dibujar-esqueleto (vector-ref esqX i) (vector-ref esqY i) i)
            (display ""))
        (dibujar-esqueletos (+ i 1)))))

(define (dibujar-jugador)
  (begin
    ((draw-solid-ellipse pantalla)(make-posn (- (px) 22) (+ (py) 30)) 44 12 sombra)
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 22) (- (py) 12)) 8 24 cafe)
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 21) (- (py) 18)) 2 6 "red")
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 18) (- (py) 20)) 2 8 "white")
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 10) (+ (py) 16)) 8 18 cafe)
    ((draw-solid-rectangle pantalla)(make-posn (+ (px) 2) (+ (py) 16)) 8 18 cafe)
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 14) (- (py) 8)) 28 26 verdeIrl)
    ((draw-solid-rectangle pantalla)(make-posn (+ (px) 8) (- (py) 8)) 6 26 verdeIrl2)
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 14) (+ (py) 8)) 28 4 "black")
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 3) (+ (py) 8)) 6 4 oro)
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 10) (- (py) 28)) 20 20 piel)
    ((draw-solid-rectangle pantalla)(make-posn (+ (px) 6) (- (py) 28)) 4 20 naranja)
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 10) (- (py) 12)) 20 6 naranja)
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 6) (- (py) 22)) 3 3 "black")
    ((draw-solid-rectangle pantalla)(make-posn (+ (px) 3) (- (py) 22)) 3 3 "black")
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 13) (- (py) 34)) 26 7 verdeIrl2)
    ((draw-solid-rectangle pantalla)(make-posn (- (px) 8) (- (py) 42)) 16 9 verdeIrl2)
    ((draw-solid-rectangle pantalla)(make-posn (+ (px) 6) (- (py) 48)) 3 10 "red")))

(define (dibujar-hud i)
  (if (= i (total))
      (display "")
      (begin
        (if (= (vector-ref esqVivo i) 1)
            (begin
              ((draw-solid-rectangle pantalla)(make-posn (+ 30 (* i 18)) 4) 12 11 hueso)
              ((draw-solid-rectangle pantalla)(make-posn (+ 32 (* i 18)) 7) 3 3 "black")
              ((draw-solid-rectangle pantalla)(make-posn (+ 37 (* i 18)) 7) 3 3 "black"))
            ((draw-solid-rectangle pantalla)(make-posn (+ 30 (* i 18)) 4) 12 11 piedraOscura))
        (dibujar-hud (+ i 1)))))

(define (dibujar-nivel)
  (cond
    ((= (nivel) 1) ((draw-string pantalla)(make-posn 460 16) "NIVEL 1" "white"))
    ((= (nivel) 2) ((draw-string pantalla)(make-posn 460 16) "NIVEL 2" "white"))
    (else ((draw-string pantalla)(make-posn 460 16) "NIVEL 3" "white"))))

(define (dibujar-escena)
  (begin
    (copy-viewport fondo pantalla)
    (dibujar-esqueletos 0)
    (dibujar-jugador)
    (dibujar-hud 0)
    (dibujar-nivel)))

(define (mostrar)
  (copy-viewport pantalla ventana1))

(define (refrescar)
  (begin
    (dibujar-escena)
    (mostrar)))

(define (distancia a b)
  (sqrt (+ (* a a) (* b b))))

(define (ux mx my)
  (exact->inexact (/ (- mx (px)) (distancia (- mx (px)) (- my (py))))))

(define (uy mx my)
  (exact->inexact (/ (- my (py)) (distancia (- mx (px)) (- my (py))))))

(define (ptx a b mx my)
  (+ (px) (* a (ux mx my)) (* (- 0 b) (uy mx my))))

(define (pty a b mx my)
  (+ (py) (* a (uy mx my)) (* b (ux mx my))))

(define (puntos-mira k mx my)
  (if (= k 8)
      (display "")
      (begin
        ((draw-solid-rectangle pantalla)
         (make-posn (- (ptx (* k 30) 0 mx my) 2) (- (pty (* k 30) 0 mx my) 2)) 4 4 "black")
        (puntos-mira (+ k 1) mx my))))

(define (dibujar-arco mx my)
  (begin
    ((draw-line pantalla)(make-posn (ptx 18 14 mx my) (pty 18 14 mx my))
                         (make-posn (ptx 28 0 mx my) (pty 28 0 mx my)) cafe)
    ((draw-line pantalla)(make-posn (ptx 28 0 mx my) (pty 28 0 mx my))
                         (make-posn (ptx 18 -14 mx my) (pty 18 -14 mx my)) cafe)
    ((draw-line pantalla)(make-posn (ptx 18 14 mx my) (pty 18 14 mx my))
                         (make-posn (ptx 18 -14 mx my) (pty 18 -14 mx my)) "black")
    ((draw-line pantalla)(make-posn (px) (py))
                         (make-posn (ptx 32 0 mx my) (pty 32 0 mx my)) cafe)
    (puntos-mira 1 mx my)))

(define (mira p)
  (if p
      (if (> (distancia (- (posn-x p) (px)) (- (posn-y p) (py))) 10)
          (dibujar-arco (posn-x p) (posn-y p))
          (display ""))
      (display "")))

(define (reiniciar-rastro i)
  (if (= i 8)
      (display "")
      (begin
        (vector-set! rastroX i (px))
        (vector-set! rastroY i (py))
        (reiniciar-rastro (+ i 1)))))

(define (avanzar-rastro i)
  (if (= i 0)
      (begin
        (vector-set! rastroX 0 (fx))
        (vector-set! rastroY 0 (fy)))
      (begin
        (vector-set! rastroX i (vector-ref rastroX (- i 1)))
        (vector-set! rastroY i (vector-ref rastroY (- i 1)))
        (avanzar-rastro (- i 1)))))

(define (dibujar-rastro i)
  (if (= i 8)
      (display "")
      (begin
        ((draw-solid-ellipse pantalla)
         (make-posn (- (vector-ref rastroX i) (* 0.5 (- 8 i))) (- (vector-ref rastroY i) (* 0.5 (- 8 i))))
         (- 8 i) (- 8 i) estela)
        (dibujar-rastro (+ i 1)))))

(define (dibujar-flecha)
  (begin
    (dibujar-rastro 1)
    ((draw-line pantalla)(make-posn (- (fx) (* 2.6 (fdx))) (- (fy) (* 2.6 (fdy)))) (make-posn (fx) (fy)) cafe)
    ((draw-line pantalla)(make-posn (+ 1 (- (fx) (* 2.6 (fdx)))) (- (fy) (* 2.6 (fdy)))) (make-posn (+ 1 (fx)) (fy)) cafe)
    ((draw-line pantalla)(make-posn (- (fx) (* 2.1 (fdx))) (- (fy) (* 2.1 (fdy))))
                         (make-posn (+ (- (fx) (* 2.7 (fdx))) (* 0.6 (- 0 (fdy)))) (+ (- (fy) (* 2.7 (fdy))) (* 0.6 (fdx)))) "red")
    ((draw-line pantalla)(make-posn (- (fx) (* 2.1 (fdx))) (- (fy) (* 2.1 (fdy))))
                         (make-posn (- (- (fx) (* 2.7 (fdx))) (* 0.6 (- 0 (fdy)))) (- (- (fy) (* 2.7 (fdy))) (* 0.6 (fdx)))) "red")
    ((draw-solid-ellipse pantalla)(make-posn (- (fx) 4) (- (fy) 4)) 8 8 acero)
    ((draw-solid-ellipse pantalla)(make-posn (- (fx) 2) (- (fy) 3)) 3 3 "white")))

(define (dentro-muro i)
  (and (>= (fx) (vector-ref muroX i))
       (<= (fx) (+ (vector-ref muroX i) (vector-ref muroW i)))
       (>= (fy) (vector-ref muroY i))
       (<= (fy) (+ (vector-ref muroY i) (vector-ref muroH i)))))

(define (en-muro i)
  (cond
    ((= i (vector-ref juego 5)) #f)
    ((dentro-muro i) #t)
    (else (en-muro (+ i 1)))))

(define (mover-x)
  (begin
    (vector-set! flecha 0 (+ (fx) (fdx)))
    (if (en-muro 0)
        (begin
          (vector-set! flecha 0 (- (fx) (fdx)))
          (vector-set! flecha 2 (- 0 (fdx)))
          (vector-set! flecha 4 (+ (vector-ref flecha 4) 1)))
        (display ""))))

(define (mover-y)
  (begin
    (vector-set! flecha 1 (+ (fy) (fdy)))
    (if (en-muro 0)
        (begin
          (vector-set! flecha 1 (- (fy) (fdy)))
          (vector-set! flecha 3 (- 0 (fdy)))
          (vector-set! flecha 4 (+ (vector-ref flecha 4) 1)))
        (display ""))))

(define (choca i)
  (and (= (vector-ref esqVivo i) 1)
       (>= (fx) (vector-ref esqX i))
       (<= (fx) (+ (vector-ref esqX i) esqW))
       (>= (fy) (vector-ref esqY i))
       (<= (fy) (+ (vector-ref esqY i) esqH))))

(define (trozo cx cy dx dy f)
  ((draw-solid-rectangle pantalla)
   (make-posn (+ cx (* dx f 5)) (+ cy (* dy f 5) (* f f 0.6)))
   6 4 hueso))

(define (explotar i f)
  (if (= f 10)
      (display "")
      (begin
        (dibujar-escena)
        (dibujar-flecha)
        ((draw-solid-ellipse pantalla)
         (make-posn (- (+ (vector-ref esqX i) 18) (+ 2 (* f 3))) (- (+ (vector-ref esqY i) 24) (+ 2 (* f 3))))
         (+ 4 (* f 6)) (+ 4 (* f 6)) polvo)
        (trozo (+ (vector-ref esqX i) 18) (+ (vector-ref esqY i) 24) -1.2 -1 f)
        (trozo (+ (vector-ref esqX i) 18) (+ (vector-ref esqY i) 24) 1.3 -1.4 f)
        (trozo (+ (vector-ref esqX i) 18) (+ (vector-ref esqY i) 24) -1.6 0.2 f)
        (trozo (+ (vector-ref esqX i) 18) (+ (vector-ref esqY i) 24) 1.5 0.3 f)
        (trozo (+ (vector-ref esqX i) 18) (+ (vector-ref esqY i) 24) 0.2 -2 f)
        (trozo (+ (vector-ref esqX i) 18) (+ (vector-ref esqY i) 24) -0.4 -1.6 f)
        (mostrar)
        (sleep 0.02)
        (explotar i (+ f 1)))))

(define (revisar-golpes i)
  (if (= i (total))
      (display "")
      (begin
        (if (choca i)
            (begin
              (vector-set! esqVivo i 0)
              (vector-set! juego 2 (+ (vector-ref juego 2) 1))
              (explotar i 0))
            (display ""))
        (revisar-golpes (+ i 1)))))

(define (revisar-jugador)
  (if (and (>= (vector-ref flecha 4) 1)
           (>= (fx) (- (px) 16)) (<= (fx) (+ (px) 16))
           (>= (fy) (- (py) 40)) (<= (fy) (+ (py) 34)))
      (vector-set! juego 4 0)
      (display "")))

(define (mover-flecha)
  (if (or (> (vector-ref flecha 4) (vector-ref juego 3))
          (= (vector-ref juego 4) 0)
          (= (vector-ref juego 2) (total)))
      (refrescar)
      (begin
        (mover-x)
        (mover-y)
        (avanzar-rastro 7)
        (revisar-golpes 0)
        (revisar-jugador)
        (tic)
        (dibujar-escena)
        (dibujar-flecha)
        (mostrar)
        (sleep 0.01)
        (mover-flecha))))

(define (disparar cx cy)
  (if (> (distancia (- cx (px)) (- cy (py))) 10)
      (begin
        (vector-set! flecha 0 (px))
        (vector-set! flecha 1 (py))
        (vector-set! flecha 2 (exact->inexact (* velocidad (ux cx cy))))
        (vector-set! flecha 3 (exact->inexact (* velocidad (uy cx cy))))
        (vector-set! flecha 4 0)
        (reiniciar-rastro 0)
        (mover-flecha))
      (display "")))

(define (revisar-click c)
  (if c
      (disparar (posn-x (mouse-click-posn c)) (posn-y (mouse-click-posn c)))
      (display "")))

(define (fin mensaje color)
  (begin
    ((draw-solid-rectangle ventana1)(make-posn 300 300) 400 100 "black")
    ((draw-solid-rectangle ventana1)(make-posn 306 306) 388 88 "yellow")
    ((draw-string ventana1)(make-posn 400 355) mensaje color)))

(define (apuntar)
  (cond
    ((= (vector-ref juego 2) (total)) (siguiente-nivel))
    ((= (vector-ref juego 4) 0) (reiniciar-nivel))
    (else
     (begin
       (tic)
       (dibujar-escena)
       (mira (query-mouse-posn ventana1))
       (mostrar)
       (sleep 0.03)
       (revisar-click (ready-mouse-click ventana1))
       (apuntar)))))

(define (siguiente-nivel)
  (if (= (nivel) 3)
      (begin
        (fin "GANASTE: TODOS LOS ESQUELETOS ELIMINADOS" "green")
        (sleep 3)
        (portada))
      (begin
        (fin "NIVEL COMPLETADO" "blue")
        (sleep 2)
        (iniciar-nivel (+ (nivel) 1)))))

(define (reiniciar-nivel)
  (begin
    (fin "TE DISPARASTE A TI MISMO: REINTENTA" "red")
    (sleep 1.5)
    (iniciar-nivel (nivel))))

(define (aviso-nivel)
  (cond
    ((= (nivel) 1) (fin "NIVEL 1: ELIMINA A LOS 3 ESQUELETOS" "black"))
    ((= (nivel) 2) (fin "NIVEL 2: ELIMINA A LOS 4 ESQUELETOS" "black"))
    (else (fin "NIVEL 3: ELIMINA A LOS 5 ESQUELETOS" "black"))))

(define (iniciar-nivel n)
  (begin
    (vector-set! juego 0 n)
    (cargar-nivel n)
    (preparar-fondo)
    (refrescar)
    (aviso-nivel)
    (sleep 1.5)
    (apuntar)))

(define arenaPortada (make-rgb 0.90 0.76 0.48))
(define mesaColor (make-rgb 0.55 0.27 0.18))
(define pergamino (make-rgb 0.96 0.90 0.72))

(define (banda-cielo k)
  (if (= k 6)
      (display "")
      (begin
        ((draw-solid-rectangle fondo)(make-posn 0 (* k 70)) 1000 70
         (make-rgb (+ 0.35 (* k 0.12)) (+ 0.25 (* k 0.08)) (- 0.55 (* k 0.06))))
        (banda-cielo (+ k 1)))))

(define (motas-portada k)
  (if (= k 0)
      (display "")
      (begin
        ((draw-solid-rectangle fondo)(make-posn (+ 10 (random 980)) (+ 410 (random 280))) (+ 2 (random 6)) 2 arenaOscura)
        ((draw-solid-rectangle fondo)(make-posn (+ 10 (random 980)) (+ 410 (random 280))) 2 2 arenaClara)
        (motas-portada (- k 1)))))

(define (fondo-portada)
  (begin
    (banda-cielo 0)
    ((draw-solid-ellipse fondo)(make-posn 850 20) 90 90 naranja)
    ((draw-solid-ellipse fondo)(make-posn 865 35) 60 60 "yellow")
    ((draw-solid-rectangle fondo)(make-posn 0 350) 260 60 mesaColor)
    ((draw-solid-rectangle fondo)(make-posn 30 325) 200 25 mesaColor)
    ((draw-solid-rectangle fondo)(make-posn 650 340) 350 70 mesaColor)
    ((draw-solid-rectangle fondo)(make-posn 700 310) 250 30 mesaColor)
    ((draw-solid-rectangle fondo)(make-posn 0 400) 1000 300 arenaPortada)
    ((draw-solid-rectangle fondo)(make-posn 0 650) 1000 50 arenaOscura)
    (motas-portada 120)
    (calavera-vaca 420 560)
    (roca 300 610)
    (roca 700 600)
    (un-cactus 45 470)
    (un-cactus 940 470)))

(define (linea-texto y texto)
  ((draw-string pantalla)(make-posn 225 y) texto "black"))

(define (titulo-grande x y texto color)
  (begin
    ((draw-string pantalla)(make-posn x y) texto color)
    ((draw-string pantalla)(make-posn (+ x 1) y) texto color)
    ((draw-string pantalla)(make-posn x (+ y 1)) texto color)
    ((draw-string pantalla)(make-posn (+ x 1) (+ y 1)) texto color)))

(define (calavera-adorno x y)
  (begin
    ((draw-solid-rectangle pantalla)(make-posn x y) 14 13 hueso)
    ((draw-solid-rectangle pantalla)(make-posn (+ x 3) (+ y 4)) 3 3 "black")
    ((draw-solid-rectangle pantalla)(make-posn (+ x 8) (+ y 4)) 3 3 "black")
    ((draw-solid-rectangle pantalla)(make-posn (+ x 4) (+ y 9)) 6 2 "black")))

(define (boton-nivel x nombre texto)
  (begin
    ((draw-solid-rectangle pantalla)(make-posn x 400) 170 60 "black")
    ((draw-solid-rectangle pantalla)(make-posn (+ x 4) 404) 162 52 piedraClara)
    (titulo-grande (+ x 55) 426 nombre "white")
    ((draw-string pantalla)(make-posn (+ x 42) 446) texto "white")))

(define (dibujar-portada)
  (begin
    (fondo-portada)
    (copy-viewport fondo pantalla)
    (poner-jugador 110 560)
    (dibujar-jugador)
    (dibujar-esqueleto 850 540 0)
    ((draw-solid-rectangle pantalla)(make-posn 196 116) 608 358 "black")
    ((draw-solid-rectangle pantalla)(make-posn 200 120) 600 350 pergamino)
    ((draw-solid-rectangle pantalla)(make-posn 200 120) 600 50 verdeIrl2)
    (calavera-adorno 220 138)
    (calavera-adorno 766 138)
    (titulo-grande 405 150 "RICOCHET ARROW" "white")
    (linea-texto 192 "Bienvenido, valiente arquero.")
    (linea-texto 212 "Eres Rick O'Shay, un arquero irlandes. Los esqueletos zombis")
    (linea-texto 230 "invadieron el desierto de Arizona. Elimina a todos para salvarlo.")
    (titulo-grande 225 262 "COMO JUGAR" "black")
    (linea-texto 284 "- Mueve el mouse para apuntar y haz CLIC para disparar.")
    (linea-texto 302 "- Tus flechas son ilimitadas y rebotan en los muros.")
    (linea-texto 320 "- Una sola flecha puede atravesar a varios esqueletos.")
    (linea-texto 338 "- Si tu flecha rebota y te golpea, pierdes el nivel.")
    (linea-texto 356 "- Al pasar un nivel avanzas automaticamente al siguiente.")
    (titulo-grande 225 386 "ELIGE UN NIVEL PARA EMPEZAR:" "red")
    (boton-nivel 225 "NIVEL 1" "3 esqueletos")
    (boton-nivel 415 "NIVEL 2" "4 esqueletos")
    (boton-nivel 605 "NIVEL 3" "5 esqueletos")
    (mostrar)))

(define (dentro cx cy x y w h)
  (and (>= cx x) (<= cx (+ x w))
       (>= cy y) (<= cy (+ y h))))

(define (elegir cx cy)
  (cond
    ((dentro cx cy 225 400 170 60) (iniciar-nivel 1))
    ((dentro cx cy 415 400 170 60) (iniciar-nivel 2))
    ((dentro cx cy 605 400 170 60) (iniciar-nivel 3))
    (else (esperar-clic))))

(define (procesar-portada click)
  (elegir (posn-x (mouse-click-posn click)) (posn-y (mouse-click-posn click))))

(define (esperar-clic)
  (procesar-portada (get-mouse-click ventana1)))

(define (vaciar-clics)
  (if (ready-mouse-click ventana1)
      (vaciar-clics)
      (display "")))

(define (portada)
  (begin
    (vaciar-clics)
    (dibujar-portada)
    (esperar-clic)))

(portada)
