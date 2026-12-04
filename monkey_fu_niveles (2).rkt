(require (lib "graphics.ss" "graphics"))
(open-graphics)

; =========================================================
; MONKEY FU - Nivel 1 (combate) + Nivel 2 (plataformas)
; Controles: [a]/[d] mover | [w] saltar | [f] o ESPACIO golpear
;            [p] pausa | [r] reintentar | [n] siguiente nivel | [q] salir
;            [1] / [2] / [3] ir directo a ese nivel
; Niveles: 1 = combate, 2 = plataformas, 3 = jefe del templo.
; El juego termina al derrotar al jefe (nivel 3).
; =========================================================

(define ANCHO 900)
(define ALTO 600)
(define SUELO-Y 355)          ; y del mono parado en el suelo (nivel de combate)
(define LIM-IZQ 40)

(define lienzo (open-viewport "Monkey Fu - Selva" ANCHO ALTO))
(define pantalla (open-pixmap "buffer" ANCHO ALTO)) ; doble buffer: evita parpadeo

; ---------------------------------------------------------
; Estado del juego
; ---------------------------------------------------------
(define mx 140)               ; posicion x del mono (en el mundo)
(define my SUELO-Y)           ; posicion y del mono
(define vy 0)                 ; velocidad vertical
(define dir 1)                ; 1 = derecha, -1 = izquierda
(define mov 0)                ; velocidad horizontal actual
(define mov-t 0)              ; frames que le quedan al impulso horizontal
(define en-suelo #t)          ; #t si esta parado sobre una plataforma
(define puntos 0)
(define bananos 0)
(define vidas 3)
(define nivel 1)
(define tipo 'combate)        ; 'combate o 'plataformas
(define estado 'jugando)      ; 'jugando 'pausa 'victoria 'derrota
(define ataque 0)
(define enfriamiento 0)
(define invulnerable 0)
(define enemigos '())
(define jefe #f)              ; vector (x vida aturdido direccion cuenta-ataque), o #f
(define ondas '())            ; ondas de choque del jefe: vectores (x direccion)
(define bananas-suelo '())    ; lista de pares (x . y) con el centro x y la y del banano
(define plataformas '())      ; lista de vectores (x y ancho), y = parte de arriba
(define checkpoints '())      ; lista de vectores (x y-de-la-plataforma)
(define check-x 140)
(define check-y 386)
(define mundo-ancho 900)
(define camx 0)               ; desplazamiento de la camara
(define meta-x 3300)
(define mensaje "")
(define mensaje-t 0)
(define activo #t)

(define (poner-mensaje txt t)
  (set! mensaje txt)
  (set! mensaje-t t))

; ---------------------------------------------------------
; Plataformas
; ---------------------------------------------------------
(define (plx p) (vector-ref p 0))
(define (ply p) (vector-ref p 1))
(define (plw p) (vector-ref p 2))

; Nivel 2: x, y (parte de arriba) y ancho. Los huecos son de ~100-150 px.
(define nivel-plataformas
  (list (vector 0 420 320)
        (vector 440 400 180)
        (vector 740 360 150)
        (vector 1040 420 160)
        (vector 1300 380 140)
        (vector 1560 330 120)
        (vector 1800 380 110)
        (vector 2030 340 120)
        (vector 2270 400 200)
        (vector 2590 360 130)
        (vector 2830 320 120)
        (vector 3070 400 330)))

(define nivel-bananos
  '((530 . 355) (815 . 315) (965 . 330) (1120 . 320) (1370 . 335)
    (1500 . 300) (1620 . 220) (1855 . 335) (2090 . 295) (2210 . 330)
    (2330 . 355) (2410 . 300) (2655 . 315) (2890 . 215) (3150 . 355)
    (3230 . 355)))

(define nivel-checkpoints
  (list (vector 1370 380) (vector 2370 400)))

; Busca una plataforma bajo los pies del mono: venia por encima (pa) y ahora esta en/bajo el borde (pn)
(define (buscar-plataforma pa pn)
  (let ([l (filter (lambda (p)
                     (and (<= pa (ply p))
                          (>= pn (ply p))
                          (> (+ mx 44) (plx p))
                          (< (+ mx 8) (+ (plx p) (plw p)))))
                   plataformas)])
    (if (null? l) #f (car l))))

; ---------------------------------------------------------
; Enemigos: vector (x vida aturdido direccion color)
; ---------------------------------------------------------
(define colores (vector (make-rgb 0.85 0.62 0.45)
                        (make-rgb 0.72 0.45 0.35)
                        (make-rgb 0.55 0.38 0.52)))

(define (ex e) (vector-ref e 0))
(define (evida e) (vector-ref e 1))
(define (ehurt e) (vector-ref e 2))
(define (edir e) (vector-ref e 3))
(define (ecolor e) (vector-ref e 4))

(define (crear-enemigos n)
  (let loop ([i 0] [acc '()])
    (if (= i n)
        (reverse acc)
        (loop (+ i 1)
              (cons (vector (+ 380 (quotient (* i 420) n)) 3 0 -1
                            (vector-ref colores (modulo i 3)))
                    acc)))))

; ---------------------------------------------------------
; Inicio de niveles
; ---------------------------------------------------------
(define (actualizar-camara!)
  (set! camx (max 0 (min (- mundo-ancho ANCHO) (- mx 330)))))

(define (iniciar-nivel n)
  (set! nivel n)
  (set! tipo (let ([r (modulo n 3)])
               (cond [(= r 1) 'combate]
                     [(= r 2) 'plataformas]
                     [else 'jefe])))
  (set! vy 0)
  (set! dir 1)
  (set! mov 0)
  (set! mov-t 0)
  (set! en-suelo #t)
  (set! ataque 0)
  (set! enfriamiento 0)
  (set! invulnerable 60)
  (cond
    [(or (eq? tipo 'combate) (eq? tipo 'jefe))
     (set! mundo-ancho 900)
     (set! plataformas (list (vector -200 389 1300)))   ; el suelo es una plataforma larga
     (set! mx 140)
     (set! my SUELO-Y)
     (set! enemigos (if (eq? tipo 'combate) (crear-enemigos (min 6 (+ 2 n))) '()))
     (set! jefe (if (eq? tipo 'jefe) (crear-jefe) #f))
     (set! ondas '())
     (set! bananas-suelo '())
     (set! checkpoints '())]
    [else
     (set! mundo-ancho 3500)
     (set! plataformas nivel-plataformas)
     (set! mx 140)
     (set! my 386)
     (set! enemigos '())
     (set! jefe #f)
     (set! ondas '())
     (set! bananas-suelo nivel-bananos)
     (set! checkpoints nivel-checkpoints)
     (set! check-x 140)
     (set! check-y 386)])
  (set! estado 'jugando)
  (actualizar-camara!)
  (poner-mensaje (cond [(eq? tipo 'combate)
                        (string-append "NIVEL " (number->string n) " - COMBATE")]
                       [(eq? tipo 'jefe)
                        (string-append "NIVEL " (number->string n) " - JEFE DEL TEMPLO")]
                       [else
                        (string-append "NIVEL " (number->string n) " - SALTA LAS PLATAFORMAS")])
                 70))

(define (reiniciar)
  (set! puntos 0)
  (set! bananos 0)
  (set! vidas 3)
  (iniciar-nivel 1))

(define (reiniciar-nivel)
  (set! puntos 0)
  (set! bananos 0)
  (set! vidas 3)
  (iniciar-nivel nivel))

(define (ir-a-nivel n)
  (when (<= vidas 0) (set! vidas 3))
  (iniciar-nivel n))

; ---------------------------------------------------------
; Atajos de dibujo (todo va al buffer "pantalla")
; ---------------------------------------------------------
(define (rect x y w h c) ((draw-solid-rectangle pantalla) (make-posn x y) w h c))
(define (marco x y w h c) ((draw-rectangle pantalla) (make-posn x y) w h c))
(define (elip x y w h c) ((draw-solid-ellipse pantalla) (make-posn x y) w h c))
(define (linea x1 y1 x2 y2 c) ((draw-line pantalla) (make-posn x1 y1) (make-posn x2 y2) c))
(define (texto x y s c) ((draw-string pantalla) (make-posn x y) s c))

; ---------------------------------------------------------
; Fondos
; ---------------------------------------------------------
(define (dibujarfondo)
  (rect 0 0 900 310 (make-rgb 0.04 0.11 0.25))
  (rect 660 245 170 55 (make-rgb 0.45 0.46 0.48))
  (rect 680 215 130 30 (make-rgb 0.50 0.51 0.53))
  (rect 700 185 90 30 (make-rgb 0.55 0.56 0.58))
  (rect 720 160 50 25 (make-rgb 0.60 0.61 0.63))
  (rect 0 210 900 95 (make-rgb 0.04 0.25 0.11))
  (rect 0 300 900 300 (make-rgb 0.06 0.48 0.13))
  (rect 210 132 240 42 (make-rgb 0.95 0.94 0.88))
  (texto 250 158 (string-append "MONKEY FU  -  NIVEL " (number->string nivel)) "black")
  (texto 30 565 "[a] Izq | [d] Der | [w] Saltar | [f] Golpear | [p] Pausa | [q] Salir" "white"))

(define estrellas
  '((50 . 30) (200 . 70) (330 . 25) (470 . 90) (560 . 40) (700 . 70)
    (820 . 30) (130 . 150) (390 . 170) (640 . 160) (780 . 130) (260 . 220)))

(define (dibujarfondo-plataformas)
  (rect 0 0 900 600 (make-rgb 0.04 0.11 0.25))
  (rect 0 300 900 150 (make-rgb 0.07 0.16 0.30))
  (for-each (lambda (s) (rect (car s) (cdr s) 3 3 "white")) estrellas)
  (elip 90 50 50 50 (make-rgb 0.95 0.94 0.82))
  ; piramide lejana que se mueve mas lento que el mundo
  (let ([ox (- 520 (quotient camx 5))])
    (rect ox 410 200 40 (make-rgb 0.20 0.22 0.30))
    (rect (+ ox 25) 380 150 30 (make-rgb 0.24 0.26 0.34))
    (rect (+ ox 50) 350 100 30 (make-rgb 0.28 0.30 0.38))
    (rect (+ ox 75) 325 50 25 (make-rgb 0.32 0.34 0.42)))
  ; el abismo
  (rect 0 450 900 150 (make-rgb 0.02 0.03 0.09))
  (rect 0 575 900 25 (make-rgb 0.75 0.20 0.05))
  (rect 0 575 900 6 (make-rgb 0.95 0.50 0.10))
  (texto 30 565 "[a] Izq | [d] Der | [w] Saltar | [p] Pausa | [q] Salir   - No caigas al abismo!" "white"))

(define (dibujar-plataforma p)
  (let ([x (- (plx p) camx)]
        [y (ply p)]
        [w (plw p)])
    (when (and (< x ANCHO) (> (+ x w) 0))
      (rect x y w 9 (make-rgb 0.10 0.55 0.16))
      (rect x (+ y 9) w 24 (make-rgb 0.40 0.27 0.14))
      (rect x (+ y 33) w 6 (make-rgb 0.25 0.16 0.08))
      (marco x y w 39 (make-rgb 0.05 0.20 0.08)))))

(define (dibujar-bandera cx top)
  (let ([x (- cx camx)])
    (rect x (- top 60) 4 60 (make-rgb 0.7 0.7 0.7))
    (rect (+ x 4) (- top 60) 26 16 (if (>= check-x cx) "green" "red"))))

(define (dibujar-meta)
  (let ([x (- meta-x camx)])
    (rect (- x 45) 320 90 80 (make-rgb 0.75 0.62 0.20))
    (rect (- x 55) 303 110 18 (make-rgb 0.55 0.10 0.10))
    (rect (- x 15) 350 30 50 "black")
    (texto (- x 14) 292 "META" "yellow")))

; ---------------------------------------------------------
; HUD y objetos
; ---------------------------------------------------------
(define (dibujarhud)
  (rect 630 22 240 44 (make-rgb 0.92 0.68 0.12))
  (marco 630 22 240 44 "white")
  (texto 645 49 (string-append "SCORE   " (number->string puntos)) "black")
  (rect 630 74 115 36 (make-rgb 0.92 0.68 0.12))
  (marco 630 74 115 36 "white")
  (texto 645 97 (string-append "BANANA: " (number->string bananos)) "black")
  (rect 755 74 115 36 (make-rgb 0.92 0.68 0.12))
  (marco 755 74 115 36 "white")
  (texto 770 97 (string-append "LIVES: " (number->string vidas)) "black")
  (cond
    [(eq? tipo 'combate)
     (texto 30 35 (string-append "ENEMIGOS RESTANTES: " (number->string (length enemigos))) "yellow")]
    [(eq? tipo 'jefe)
     (texto 30 35 "JEFE DEL TEMPLO" "yellow")
     (rect 30 45 240 14 (make-rgb 0.30 0.0 0.0))
     (when jefe
       (rect 30 45 (* 20 (max 0 (jvida jefe))) 14 (make-rgb 0.85 0.15 0.15)))
     (marco 30 45 240 14 "white")]
    [else
     (texto 30 35 (string-append "NIVEL " (number->string nivel) " - LLEGA AL TEMPLO: "
                                 (number->string (min 100 (quotient (* 100 (max 0 mx)) (- meta-x 30))))
                                 "%")
            "yellow")]))

; ---------------------------------------------------------
; Jefe del templo
; ---------------------------------------------------------
(define JEFE-Y 259)           ; parte de arriba del jefe (mide 130, pisa el suelo en 389)
(define JEFE-VIDA 12)

(define (jx j) (vector-ref j 0))
(define (jvida j) (vector-ref j 1))
(define (jhurt j) (vector-ref j 2))
(define (jdir j) (vector-ref j 3))
(define (jtimer j) (vector-ref j 4))
(define (onx o) (vector-ref o 0))
(define (ond o) (vector-ref o 1))

(define (crear-jefe) (vector 700 JEFE-VIDA 0 -1 100))

(define (dibujarfondo-jefe)
  (rect 0 0 900 600 (make-rgb 0.10 0.04 0.10))
  (rect 0 300 900 300 (make-rgb 0.26 0.18 0.14))
  (rect 0 292 900 12 (make-rgb 0.16 0.08 0.06))
  (for-each (lambda (x)
              (rect x 60 50 240 (make-rgb 0.38 0.26 0.20))
              (rect (- x 6) 52 62 12 (make-rgb 0.50 0.36 0.26))
              (elip (+ x 14) 110 22 32 "orange")
              (elip (+ x 19) 118 12 18 "yellow"))
            '(60 330 600 830))
  (texto 30 565 "[a] Izq | [d] Der | [w] Saltar | [f] Golpear | [p] Pausa | [q] Salir   - Salta sus ondas!" "white"))

(define (dibujarjefe j)
  (let* ([x (jx j)]
         [y JEFE-Y]
         [d (jdir j)]
         [aviso (and (< (jtimer j) 20) (= (jhurt j) 0))]
         [color (cond [(and (> (jhurt j) 0) (even? (jhurt j))) "white"]
                      [aviso (make-rgb 0.95 0.45 0.15)]
                      [else (make-rgb 0.45 0.20 0.20)])])
    (rect x y 90 130 color)
    (rect (+ x 6) (- y 18) 12 20 "white")
    (rect (+ x 72) (- y 18) 12 20 "white")
    (elip (+ x 20) (+ y 20) 20 16 "yellow")
    (elip (+ x 50) (+ y 20) 20 16 "yellow")
    (elip (+ x 26 (* d 3)) (+ y 24) 8 8 "red")
    (elip (+ x 56 (* d 3)) (+ y 24) 8 8 "red")
    (rect (+ x 22) (+ y 60) 46 10 "black")
    ; brazo con garrote hacia el mono; se levanta antes de lanzar la onda
    (rect (if (= d 1) (+ x 88) (- x 30))
          (if aviso (- y 30) (+ y 40))
          32
          (if aviso 90 70)
          (make-rgb 0.35 0.20 0.10))))

(define (dibujar-onda o)
  (elip (- (onx o) 25) 363 50 26 "orange")
  (elip (- (onx o) 14) 369 28 14 "yellow"))

(define (dibujarbanano posx posy)
  (elip posx posy 18 10 "yellow")
  (elip (+ posx 3) (- posy 2) 14 6 (make-rgb 0.06 0.48 0.13)))

(define (dibujarenemigo e)
  (let* ([x (ex e)]
         [y 318]
         [vida (evida e)]
         [d (edir e)]
         [color (if (and (> (ehurt e) 0) (even? (quotient (ehurt e) 2)))
                    "white"
                    (ecolor e))])
    (rect x y 42 72 color)
    (rect (if (= d 1) (+ x 38) (- x 7)) (+ y 10) 11 52 (make-rgb 0.45 0.22 0.08))
    (elip (+ x 8) (+ y 10) 9 9 "white")
    (elip (+ x 25) (+ y 10) 9 9 "white")
    (elip (+ x 10 (* d 2)) (+ y 13) 4 4 "black")
    (elip (+ x 27 (* d 2)) (+ y 13) 4 4 "black")
    (elip (- x 6) (- y 18) 10 10 (if (>= vida 1) "green" "red"))
    (elip (+ x 10) (- y 18) 10 10 (if (>= vida 2) "green" "red"))
    (elip (+ x 26) (- y 18) 10 10 (if (>= vida 3) "green" "red"))))

; ---------------------------------------------------------
; Mono (se refleja segun la direccion)
; ---------------------------------------------------------
(define (dibujarmono posx posy forma)
  (define (px dx w) (if (= dir 1) (+ posx dx) (- (+ posx 52) dx w)))
  (define (lx dx) (if (= dir 1) (+ posx dx) (- (+ posx 52) dx)))
  (linea (lx 5) (+ posy 20) (lx -25) (+ posy 30) "white")
  (linea (lx -25) (+ posy 30) (lx -32) (+ posy 13) "white")
  (elip posx posy 52 34 "white")
  (cond
    [(string=? forma "ataque")
     (linea (lx 42) (+ posy 5) (lx 118) (+ posy 12) "white")
     (linea (lx 42) (+ posy 7) (lx 118) (+ posy 14) "white")
     (elip (px 108 20) (+ posy 6) 20 12 "orange")
     (linea (lx 132) (- posy 8) (lx 148) (+ posy 14) "yellow")
     (linea (lx 132) (+ posy 24) (lx 148) (+ posy 2) "yellow")]
    [(string=? forma "salto")
     (linea (lx 35) (- posy 5) (lx 72) (- posy 38) "white")
     (linea (lx 36) (- posy 3) (lx 73) (- posy 36) "white")
     (elip (px 64 16) (- posy 44) 16 10 "orange")
     (linea (lx 10) (+ posy 25) (lx 28) (+ posy 38) "white")
     (elip (px 22 16) (+ posy 36) 16 9 "orange")]
    [else
     (linea (lx 15) (+ posy 23) (lx 5) (+ posy 43) "white")
     (elip (px -5 18) (+ posy 39) 18 9 "orange")
     (linea (lx 42) (+ posy 3) (lx 95) (+ posy 33) "white")
     (linea (lx 43) (+ posy 5) (lx 96) (+ posy 35) "white")
     (linea (lx 48) (+ posy 9) (lx 108) (+ posy 37) "white")
     (elip (px 88 18) (+ posy 29) 18 10 "orange")
     (elip (px 100 18) (+ posy 33) 18 10 "orange")])
  (elip (px 38 38) (- posy 30) 38 30 "white")
  (elip (px 48 25) (- posy 24) 25 20 "orange")
  (rect (px 34 40) (- posy 37) 40 8 "red")
  (elip (px 52 6) (- posy 30) 6 7 "white")
  (elip (px 63 6) (- posy 30) 6 7 "white")
  (elip (px 54 3) (- posy 28) 3 3 "black")
  (elip (px 65 3) (- posy 28) 3 3 "black"))

; ---------------------------------------------------------
; Paneles y escena completa
; ---------------------------------------------------------
(define (dibujar-panel titulo l2 l3)
  (rect 230 210 440 120 "black")
  (marco 230 210 440 120 "gold")
  (texto 260 245 titulo "yellow")
  (texto 260 275 l2 "white")
  (texto 260 305 l3 "white"))

(define (dibujar-escena)
  (cond [(eq? tipo 'plataformas) (dibujarfondo-plataformas)]
        [(eq? tipo 'jefe) (dibujarfondo-jefe)]
        [else (dibujarfondo)])
  (when (eq? tipo 'plataformas)
    (for-each dibujar-plataforma plataformas)
    (for-each (lambda (c) (dibujar-bandera (vector-ref c 0) (vector-ref c 1))) checkpoints)
    (dibujar-meta))
  (dibujarhud)
  (for-each (lambda (b) (dibujarbanano (- (car b) camx 9) (cdr b))) bananas-suelo)
  (for-each dibujarenemigo enemigos)
  (when jefe (dibujarjefe jefe))
  (for-each dibujar-onda ondas)
  (when (or (= invulnerable 0) (< (modulo invulnerable 6) 3))
    (dibujarmono (- mx camx) my (cond [(> ataque 0) "ataque"]
                                      [(not en-suelo) "salto"]
                                      [else "normal"])))
  (when (> mensaje-t 0)
    (texto 330 200 mensaje "white"))
  (cond
    [(eq? estado 'pausa)
     (dibujar-panel "PAUSA" "Pulsa [p] para continuar" "[q] para salir")]
    [(and (eq? estado 'victoria) (>= nivel 3))
     (dibujar-panel "FELICIDADES! JUEGO COMPLETADO"
                    (string-append "PUNTAJE FINAL: " (number->string puntos))
                    "[r] Jugar de nuevo   [q] Salir")]
    [(eq? estado 'victoria)
     (dibujar-panel (string-append "VICTORIA - NIVEL " (number->string nivel) " COMPLETADO")
                    (string-append "PUNTAJE: " (number->string puntos))
                    "[n] Siguiente nivel   [q] Salir")]
    [(eq? estado 'derrota)
     (dibujar-panel "GAME OVER"
                    (string-append "PUNTAJE FINAL: " (number->string puntos))
                    "[r] Reintentar nivel   [q] Salir")])
  (copy-viewport pantalla lienzo))

; ---------------------------------------------------------
; Logica
; ---------------------------------------------------------
(define (fisica!)
  (let* ([vy2 (min 20 (+ vy 1))]
         [pies-antes (+ my 34)]
         [ny (+ my vy2)]
         [pl (buscar-plataforma pies-antes (+ ny 34))])
    (set! vy vy2)
    (if (and (>= vy2 0) pl)
        (begin (set! my (- (ply pl) 34))
               (set! vy 0)
               (set! en-suelo #t))
        (begin (set! my ny)
               (set! en-suelo #f)))))

(define (mover-horizontal!)
  (when (> mov-t 0)
    (set! mx (max LIM-IZQ (min (- mundo-ancho 100) (+ mx mov))))
    (set! mov-t (- mov-t 1))))

(define (mover-enemigo! e)
  (if (> (ehurt e) 0)
      (vector-set! e 2 (- (ehurt e) 1))
      (let* ([dist (- (+ mx 26) (+ (ex e) 21))]
             [vel (min 5 (+ 2 (quotient nivel 2)))])
        (when (and (< (abs dist) 450) (> (abs dist) 45))
          (let ([nd (if (> dist 0) 1 -1)])
            (vector-set! e 3 nd)
            (vector-set! e 0 (max 40 (min 840 (+ (ex e) (* nd vel))))))))))

(define (choca? e)
  (and (< (abs (- (+ mx 26) (+ (ex e) 21))) 40)
       (> (+ my 34) 330)))

(define (revisar-dano!)
  (for-each
   (lambda (e)
     (when (and (= invulnerable 0) (choca? e))
       (set! vidas (- vidas 1))
       (set! invulnerable 70)
       (set! mx (max LIM-IZQ (min 800 (+ mx (* 70 (if (> (+ mx 26) (+ (ex e) 21)) 1 -1))))))
       (if (<= vidas 0)
           (begin (set! vidas 0) (set! estado 'derrota))
           (poner-mensaje "AUCH!" 25))))
   enemigos))

(define (recoger-bananos!)
  (let* ([cx (+ mx 26)]
         [cy (+ my 17)]
         [cerca? (lambda (b) (and (< (abs (- cx (car b))) 40)
                                  (< (abs (- cy (cdr b))) 45)))]
         [tomados (filter cerca? bananas-suelo)])
    (unless (null? tomados)
      (set! bananas-suelo (filter (lambda (b) (not (cerca? b))) bananas-suelo))
      (for-each
       (lambda (b)
         (set! puntos (+ puntos 100))
         (set! bananos (+ bananos 1))
         ; cada 3 bananos = 1 vida extra (maximo 5)
         (when (and (= (modulo bananos 3) 0) (< vidas 5))
           (set! vidas (+ vidas 1))
           (poner-mensaje "+1 VIDA" 40)))
       tomados))))

(define (golpear!)
  (when (= enfriamiento 0)
    (set! ataque 8)
    (set! enfriamiento 14)
    (let* ([x1 (if (= dir 1) (+ mx 40) (- (+ mx 52) 150))]
           [x2 (+ x1 110)])
      (for-each
       (lambda (e)
         (when (and (> (+ my 34) 330)
                    (> (+ (ex e) 42) x1)
                    (< (ex e) x2))
           (vector-set! e 1 (- (evida e) 1))
           (vector-set! e 2 14)
           (vector-set! e 0 (max 40 (min 840 (+ (ex e) (* dir 35)))))
           (set! puntos (+ puntos 150))
           (when (<= (evida e) 0)
             (set! puntos (+ puntos 250))
             (set! bananas-suelo (cons (cons (+ (ex e) 21) 380) bananas-suelo)))))
       enemigos)
      (when jefe (golpear-jefe! x1 x2))
      (set! enemigos (filter (lambda (e) (> (evida e) 0)) enemigos)))))

; Caer al abismo: pierde una vida y reaparece en el ultimo checkpoint
(define (caer!)
  (set! vidas (- vidas 1))
  (if (<= vidas 0)
      (begin (set! vidas 0) (set! estado 'derrota))
      (begin (set! mx check-x)
             (set! my check-y)
             (set! vy 0)
             (set! mov 0)
             (set! mov-t 0)
             (set! en-suelo #t)
             (set! invulnerable 60)
             (poner-mensaje "CAISTE! -1 VIDA" 50))))

(define (revisar-checkpoints!)
  (for-each
   (lambda (c)
     (when (and (> (+ mx 26) (vector-ref c 0))
                (> (vector-ref c 0) check-x))
       (set! check-x (vector-ref c 0))
       (set! check-y (- (vector-ref c 1) 34))
       (poner-mensaje "CHECKPOINT!" 40)))
   checkpoints))

; ---- Logica del jefe ----
(define (golpear-jefe! x1 x2)
  (when (and jefe
             (> (+ (jx jefe) 90) x1)
             (< (jx jefe) x2)
             (> (+ my 34) 270))
    (vector-set! jefe 1 (- (jvida jefe) 1))
    (vector-set! jefe 2 8)
    (vector-set! jefe 0 (max 20 (min 800 (+ (jx jefe) (* dir 15)))))
    (set! puntos (+ puntos 150))
    ; a media vida y a un tercio suelta bananos
    (when (or (= (jvida jefe) 8) (= (jvida jefe) 4))
      (set! bananas-suelo
            (append (list (cons 120 380) (cons 170 380) (cons 220 380)) bananas-suelo))
      (poner-mensaje "BANANOS!" 40))
    (when (<= (jvida jefe) 0)
      (set! puntos (+ puntos 1000))
      (set! jefe #f)
      (set! ondas '()))))

(define (actualizar-jefe!)
  (let* ([j jefe]
         [dist (- (+ mx 26) (+ (jx j) 45))]
         [furioso (<= (jvida j) 6)]          ; con poca vida va mas rapido
         [vel (if furioso 3 2)])
    (vector-set! j 3 (if (> dist 0) 1 -1))
    (if (> (jhurt j) 0)
        (vector-set! j 2 (- (jhurt j) 1))
        (begin
          (when (> (abs dist) 80)
            (vector-set! j 0 (max 20 (min 800 (+ (jx j) (* (jdir j) vel))))))
          (vector-set! j 4 (- (jtimer j) 1))
          (when (<= (jtimer j) 0)
            (set! ondas (cons (vector (+ (jx j) 45) (jdir j)) ondas))
            (vector-set! j 4 (if furioso 70 105)))))))

(define (actualizar-ondas!)
  (for-each (lambda (o) (vector-set! o 0 (+ (onx o) (* (ond o) 7)))) ondas)
  (set! ondas (filter (lambda (o) (and (> (onx o) -60) (< (onx o) 960))) ondas)))

(define (herir-mono! knock)
  (set! vidas (- vidas 1))
  (set! invulnerable 70)
  (set! mx (max LIM-IZQ (min 800 (+ mx (* 70 knock)))))
  (if (<= vidas 0)
      (begin (set! vidas 0) (set! estado 'derrota))
      (poner-mensaje "AUCH!" 25)))

(define (revisar-dano-jefe!)
  (when (and jefe
             (= invulnerable 0)
             (< (abs (- (+ mx 26) (+ (jx jefe) 45))) 62)
             (> (+ my 34) 270))
    (herir-mono! (if (> (+ mx 26) (+ (jx jefe) 45)) 1 -1)))
  ; las ondas rasan el suelo: hay que estar en el aire para esquivarlas
  (for-each
   (lambda (o)
     (when (and (= invulnerable 0)
                (< (abs (- (+ mx 26) (onx o))) 32)
                (> (+ my 34) 366))
       (herir-mono! 0)))
   ondas))

(define (victoria!)
  (set! puntos (+ puntos (* 500 nivel)))
  (set! estado 'victoria))

(define (actualizar!)
  (mover-horizontal!)
  (fisica!)
  (when (> ataque 0) (set! ataque (- ataque 1)))
  (when (> enfriamiento 0) (set! enfriamiento (- enfriamiento 1)))
  (when (> invulnerable 0) (set! invulnerable (- invulnerable 1)))
  (when (> mensaje-t 0) (set! mensaje-t (- mensaje-t 1)))
  (for-each mover-enemigo! enemigos)
  (when jefe (actualizar-jefe!))
  (actualizar-ondas!)
  (recoger-bananos!)
  (when (= invulnerable 0) (revisar-dano!))
  (when (= invulnerable 0) (revisar-dano-jefe!))
  (when (eq? tipo 'plataformas)
    (revisar-checkpoints!)
    (when (and (eq? estado 'jugando) (> my 640))
      (caer!)))
  (actualizar-camara!)
  (when (eq? estado 'jugando)
    (cond
      [(eq? tipo 'combate) (when (null? enemigos) (victoria!))]
      [(eq? tipo 'jefe) (when (not jefe) (victoria!))]
      [else (when (and en-suelo (>= (+ mx 26) (- meta-x 30))) (victoria!))])))

; ---------------------------------------------------------
; Teclado
; ---------------------------------------------------------
(define (normalizar k) (if (char? k) (char-downcase k) k))

(define (procesar-tecla k)
  (cond
    [(or (equal? k #\q) (equal? k 'escape)) (set! activo #f)]
    [(equal? k #\p)
     (cond [(eq? estado 'jugando) (set! estado 'pausa)]
           [(eq? estado 'pausa) (set! estado 'jugando)])]
    [(equal? k #\1) (ir-a-nivel 1)]
    [(equal? k #\2) (ir-a-nivel 2)]
    [(equal? k #\3) (ir-a-nivel 3)]
    [(eq? estado 'jugando)
     (cond
       [(or (equal? k #\d) (equal? k 'right))
        (set! dir 1)
        (set! mov 7)
        (set! mov-t 8)]
       [(or (equal? k #\a) (equal? k 'left))
        (set! dir -1)
        (set! mov -7)
        (set! mov-t 8)]
       [(or (equal? k #\w) (equal? k 'up))
        (when en-suelo
          (set! vy -15)
          (set! en-suelo #f)
          ; si ibas corriendo, conservas el impulso durante todo el salto
          (when (> mov-t 0) (set! mov-t 30)))]
       [(or (equal? k #\f) (equal? k #\space))
        (golpear!)])]
    [(and (eq? estado 'victoria) (< nivel 3) (equal? k #\n)) (iniciar-nivel (+ nivel 1))]
    [(and (eq? estado 'victoria) (>= nivel 3) (equal? k #\r)) (reiniciar)]
    [(and (eq? estado 'derrota) (equal? k #\r)) (reiniciar-nivel)]))

; ---------------------------------------------------------
; Bucle principal (~30 cuadros por segundo)
; ---------------------------------------------------------
(define (bucle)
  (when activo
    (let leer ()
      (when (ready-key-press lienzo)
        (procesar-tecla (normalizar (key-value (get-key-press lienzo))))
        (leer)))
    (when (eq? estado 'jugando) (actualizar!))
    (dibujar-escena)
    (sleep 0.03)
    (bucle)))

(reiniciar)
(bucle)
(close-viewport lienzo)
