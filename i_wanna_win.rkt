(require (lib "graphics.ss" "graphics"))
(open-graphics)

; =========================================================
; I WANNA WIN - 3 minijuegos encadenados (tiempo real)
;   Nivel 1: Memoria (6 parejas, maximo 12 fallos)
;   Nivel 2: Asteroides (esquiva o destruye 20, 3 vidas)
;   Nivel 3: Secuencia tipo Simon (6 rondas, 3 vidas)
; Cada nivel desbloquea el siguiente. Al terminar los 3 se gana el trofeo.
; Teclas generales: [m] menu | [q] salir
; =========================================================

(define ANCHO 800)
(define ALTO 600)

(define lienzo (open-viewport "I Wanna Win" ANCHO ALTO))
(define pantalla (open-pixmap "buffer" ANCHO ALTO)) ; doble buffer: sin parpadeo

; ---------------------------------------------------------
; Estado general
; ---------------------------------------------------------
(define activo #t)
(define estado 'titulo)     ; 'titulo 'nivel1 'nivel2 'nivel3 'completado 'fallo 'final
(define nivel-actual 1)
(define completados 0)      ; niveles superados (desbloquea el siguiente)
(define puntos 0)
(define puntos-ini 0)       ; puntos al empezar el nivel (para reintentar)
(define vidas 3)
(define invulnerable 0)
(define progreso 0)
(define tiempo 0)
(define mensaje "")
(define mensaje-t 0)
(define razon "")

(define (poner-mensaje txt t)
  (set! mensaje txt)
  (set! mensaje-t t))

; ---------------------------------------------------------
; Atajos de dibujo
; ---------------------------------------------------------
(define (rect x y w h c) ((draw-solid-rectangle pantalla) (make-posn x y) w h c))
(define (marco x y w h c) ((draw-rectangle pantalla) (make-posn x y) w h c))
(define (elip x y w h c) ((draw-solid-ellipse pantalla) (make-posn x y) w h c))
(define (linea x1 y1 x2 y2 c) ((draw-line pantalla) (make-posn x1 y1) (make-posn x2 y2) c))
(define (texto x y s c) ((draw-string pantalla) (make-posn x y) s c))

; ---------------------------------------------------------
; Utilidades
; ---------------------------------------------------------
(define (quitar-indice lista i)
  (if (= i 0)
      (cdr lista)
      (cons (car lista) (quitar-indice (cdr lista) (- i 1)))))

(define (barajar lista)
  (if (null? lista)
      '()
      (let* ([i (random (length lista))]
             [elem (list-ref lista i)])
        (cons elem (barajar (quitar-indice lista i))))))

(define (herir!)
  (set! vidas (- vidas 1))
  (set! invulnerable 60)
  (if (<= vidas 0)
      (begin (set! vidas 0)
             (set! razon "Te quedaste sin vidas")
             (set! estado 'fallo))
      (poner-mensaje "IMPACTO!" 30)))

(define (completar-nivel!)
  (set! completados (max completados nivel-actual))
  (set! puntos (+ puntos 500))
  (set! estado (if (>= nivel-actual 3) 'final 'completado)))

; ---------------------------------------------------------
; Cabecera comun (barra de nivel, puntos, trofeos)
; ---------------------------------------------------------
(define (dibujar-cabecera titulo prog extra)
  (rect 0 0 800 600 (make-rgb 0.96 0.84 0.45))
  (rect 20 14 760 62 (make-rgb 0.16 0.22 0.36))
  (marco 20 14 760 62 "white")
  (texto 40 40 (string-append "NIVEL " (number->string nivel-actual) "/3 - " titulo) "yellow")
  (texto 40 64 prog "white")
  (texto 400 40 (string-append "PUNTOS: " (number->string puntos)) "white")
  (texto 400 64 extra "white")
  (for-each
   (lambda (i)
     (elip (+ 640 (* i 45)) 30 30 30
           (if (> completados i) "gold" (make-rgb 0.35 0.38 0.48)))
     (marco (+ 640 (* i 45)) 30 30 30 "white"))
   '(0 1 2)))

(define (dibujar-panel titulo l2 l3)
  (rect 130 200 540 140 "black")
  (marco 130 200 540 140 "gold")
  (texto 160 240 titulo "yellow")
  (texto 160 275 l2 "white")
  (texto 160 310 l3 "white"))

(define (dibujar-trofeo x y)
  (elip x y 60 50 "gold")
  (rect (+ x 22) (+ y 40) 16 24 "gold")
  (rect (+ x 8) (+ y 62) 44 10 (make-rgb 0.70 0.50 0.10)))

; =========================================================
; NIVEL 1: MEMORIA
; =========================================================
(define MAX-FALLOS 12)
(define cartas (make-vector 12 0))
(define halladas (make-vector 12 #f))
(define volteadas '())      ; indices de cartas boca arriba (maximo 2)
(define cursor 0)
(define parejas 0)
(define fallos 0)
(define espera-n1 0)

(define (carta-x i) (+ 130 (* (modulo i 4) 140)))
(define (carta-y i) (+ 100 (* (quotient i 4) 140)))

(define (dibujar-simbolo v x y fondo)
  (cond
    [(= v 0)   ; sol
     (elip (+ x 30) (+ y 18) 60 60 "orange")
     (elip (+ x 40) (+ y 28) 40 40 "yellow")
     (texto (+ x 50) (+ y 106) "SOL" "black")]
    [(= v 1)   ; luna
     (elip (+ x 30) (+ y 18) 60 60 (make-rgb 0.25 0.30 0.85))
     (elip (+ x 48) (+ y 12) 52 58 fondo)
     (texto (+ x 46) (+ y 106) "LUNA" "black")]
    [(= v 2)   ; estrella
     (let ([c (make-rgb 0.90 0.70 0.0)])
       (linea (+ x 60) (+ y 18) (+ x 60) (+ y 78) c)
       (linea (+ x 61) (+ y 18) (+ x 61) (+ y 78) c)
       (linea (+ x 30) (+ y 48) (+ x 90) (+ y 48) c)
       (linea (+ x 30) (+ y 49) (+ x 90) (+ y 49) c)
       (linea (+ x 38) (+ y 26) (+ x 82) (+ y 70) c)
       (linea (+ x 82) (+ y 26) (+ x 38) (+ y 70) c)
       (elip (+ x 50) (+ y 38) 20 20 c))
     (texto (+ x 32) (+ y 106) "ESTRELLA" "black")]
    [(= v 3)   ; gota
     (elip (+ x 42) (+ y 14) 36 60 (make-rgb 0.10 0.60 0.90))
     (elip (+ x 50) (+ y 28) 8 14 "white")
     (texto (+ x 46) (+ y 106) "GOTA" "black")]
    [(= v 4)   ; hoja
     (elip (+ x 25) (+ y 28) 70 40 (make-rgb 0.10 0.60 0.20))
     (linea (+ x 30) (+ y 62) (+ x 90) (+ y 36) (make-rgb 0.05 0.35 0.10))
     (texto (+ x 46) (+ y 106) "HOJA" "black")]
    [else      ; fuego
     (elip (+ x 38) (+ y 14) 44 66 "red")
     (elip (+ x 46) (+ y 34) 28 44 "orange")
     (elip (+ x 53) (+ y 52) 14 26 "yellow")
     (texto (+ x 42) (+ y 106) "FUEGO" "black")]))

(define (dibujar-carta i)
  (let* ([x (carta-x i)]
         [y (carta-y i)]
         [hallada (vector-ref halladas i)]
         [arriba (or hallada (member i volteadas))]
         [fondo (if hallada (make-rgb 0.80 0.95 0.78) "white")])
    (if arriba
        (begin
          (rect x y 120 120 fondo)
          (marco x y 120 120 "black")
          (dibujar-simbolo (vector-ref cartas i) x y fondo))
        (begin
          (rect x y 120 120 (make-rgb 0.28 0.35 0.52))
          (marco x y 120 120 "white")
          (texto (+ x 56) (+ y 66) "?" "yellow")))
    (when (and (= i cursor) (eq? estado 'nivel1))
      (marco (- x 4) (- y 4) 128 128 "red")
      (marco (- x 5) (- y 5) 130 130 "red"))))

(define (dibujar-n1)
  (dibujar-cabecera "MEMORIA"
                    (string-append "PAREJAS: " (number->string parejas) "/6")
                    (string-append "FALLOS: " (number->string fallos) "/" (number->string MAX-FALLOS)))
  (for-each dibujar-carta '(0 1 2 3 4 5 6 7 8 9 10 11))
  (texto 130 535 "Mueve el cursor con [a][d][w][s] o flechas y voltea con [ESPACIO]" "black")
  (texto 130 560 "Encuentra las 6 parejas sin pasar de 12 fallos.  [m] menu | [q] salir" "black"))

(define (voltear-carta!)
  (when (and (= espera-n1 0)
             (not (vector-ref halladas cursor))
             (not (member cursor volteadas)))
    (set! volteadas (append volteadas (list cursor)))
    (when (= (length volteadas) 2)
      (let ([a (car volteadas)]
            [b (cadr volteadas)])
        (if (= (vector-ref cartas a) (vector-ref cartas b))
            (begin
              (vector-set! halladas a #t)
              (vector-set! halladas b #t)
              (set! volteadas '())
              (set! parejas (+ parejas 1))
              (set! puntos (+ puntos 100))
              (poner-mensaje "PAREJA!" 40)
              (when (>= parejas 6) (completar-nivel!)))
            (begin
              (set! fallos (+ fallos 1))
              (set! espera-n1 25)
              (poner-mensaje "No coinciden" 25)))))))

(define (actualizar-n1!)
  (when (> espera-n1 0)
    (set! espera-n1 (- espera-n1 1))
    (when (= espera-n1 0)
      (set! volteadas '())
      (when (> fallos MAX-FALLOS)
        (set! razon "Demasiados fallos en la memoria")
        (set! estado 'fallo)))))

(define (tecla-n1 k)
  (cond
    [(or (equal? k #\a) (equal? k 'left))
     (when (> (modulo cursor 4) 0) (set! cursor (- cursor 1)))]
    [(or (equal? k #\d) (equal? k 'right))
     (when (< (modulo cursor 4) 3) (set! cursor (+ cursor 1)))]
    [(or (equal? k #\w) (equal? k 'up))
     (when (>= cursor 4) (set! cursor (- cursor 4)))]
    [(or (equal? k #\s) (equal? k 'down))
     (when (< cursor 8) (set! cursor (+ cursor 4)))]
    [(or (equal? k #\space) (equal? k #\return))
     (voltear-carta!)]))

; =========================================================
; NIVEL 2: ASTEROIDES
; =========================================================
(define META-N2 20)
(define NAVE-Y 490)
(define nave-x 376)
(define mov 0)
(define mov-t 0)
(define asteroides '())     ; vectores (x y velocidad tamano)
(define balas '())          ; vectores (x y)
(define spawn-t 40)
(define cooldown 0)

(define estrellas-fondo
  '((70 . 20) (150 . 300) (230 . 120) (320 . 380) (400 . 60) (470 . 250)
    (540 . 410) (610 . 150) (680 . 330) (730 . 40) (110 . 210) (360 . 200)
    (590 . 20) (260 . 420)))

(define (crear-asteroide)
  (let ([tam (+ 30 (random 21))])
    (vector (+ 50 (random (- 700 tam)))
            98
            (+ 3 (random 3) (quotient progreso 7))
            tam)))

(define (bala-golpea? b a)
  (and (> (vector-ref b 0) (- (vector-ref a 0) 4))
       (< (vector-ref b 0) (+ (vector-ref a 0) (vector-ref a 3) 4))
       (> (vector-ref b 1) (vector-ref a 1))
       (< (vector-ref b 1) (+ (vector-ref a 1) (vector-ref a 3)))))

(define (nave-choca? a)
  (and (< (+ nave-x 4) (+ (vector-ref a 0) (vector-ref a 3)))
       (> (+ nave-x 44) (vector-ref a 0))
       (< NAVE-Y (+ (vector-ref a 1) (vector-ref a 3)))
       (> (+ NAVE-Y 28) (vector-ref a 1))))

(define (dibujar-nave x y)
  (rect x (+ y 10) 48 18 "cyan")
  (rect (+ x 14) y 20 14 (make-rgb 0.20 0.60 0.90))
  (elip (+ x 18) (+ y 2) 12 10 "white")
  (rect (+ x 6) (+ y 28) 8 8 "orange")
  (rect (+ x 34) (+ y 28) 8 8 "orange"))

(define (dibujar-asteroide a)
  (let ([x (vector-ref a 0)]
        [y (vector-ref a 1)]
        [t (vector-ref a 3)])
    (elip x y t t (make-rgb 0.55 0.45 0.35))
    (elip (+ x (quotient t 4)) (+ y (quotient t 4)) (quotient t 3) (quotient t 3) (make-rgb 0.40 0.32 0.25))))

(define (dibujar-n2)
  (dibujar-cabecera "ASTEROIDES"
                    (string-append "SUPERADOS: " (number->string progreso) "/" (number->string META-N2))
                    (string-append "VIDAS: " (number->string vidas)))
  (rect 40 96 720 444 (make-rgb 0.06 0.08 0.16))
  (marco 40 96 720 444 "cyan")
  (for-each (lambda (s)
              (rect (car s) (+ 100 (modulo (+ (cdr s) (* tiempo 2)) 436)) 3 3 "white"))
            estrellas-fondo)
  (for-each dibujar-asteroide asteroides)
  (for-each (lambda (b) (rect (- (vector-ref b 0) 2) (vector-ref b 1) 4 12 "yellow")) balas)
  (when (or (= invulnerable 0) (< (modulo invulnerable 6) 3))
    (dibujar-nave nave-x NAVE-Y))
  (texto 40 565 "[a]/[d] mover | [ESPACIO] disparar | esquiva o destruye 20 asteroides | [m] menu" "black"))

(define (actualizar-n2!)
  (when (> mov-t 0)
    (set! nave-x (max 40 (min 712 (+ nave-x mov))))
    (set! mov-t (- mov-t 1)))
  (when (> cooldown 0) (set! cooldown (- cooldown 1)))
  (when (> invulnerable 0) (set! invulnerable (- invulnerable 1)))
  ; aparicion de asteroides (cada vez mas seguidos)
  (set! spawn-t (- spawn-t 1))
  (when (<= spawn-t 0)
    (set! asteroides (cons (crear-asteroide) asteroides))
    (set! spawn-t (max 16 (- 42 (* 2 progreso)))))
  ; movimiento
  (for-each (lambda (b) (vector-set! b 1 (- (vector-ref b 1) 12))) balas)
  (for-each (lambda (a) (vector-set! a 1 (+ (vector-ref a 1) (vector-ref a 2)))) asteroides)
  ; balas contra asteroides (tamano 0 = destruido)
  (for-each
   (lambda (a)
     (when (and (> (vector-ref a 3) 0)
                (not (null? (filter (lambda (b) (bala-golpea? b a)) balas))))
       (set! balas (filter (lambda (b) (not (bala-golpea? b a))) balas))
       (vector-set! a 3 0)
       (set! progreso (+ progreso 1))
       (set! puntos (+ puntos 50))))
   asteroides)
  ; choque con la nave o asteroide que escapa por abajo
  (for-each
   (lambda (a)
     (when (> (vector-ref a 3) 0)
       (cond
         [(and (= invulnerable 0) (nave-choca? a))
          (vector-set! a 3 0)
          (herir!)]
         [(> (vector-ref a 1) 540)
          (vector-set! a 3 0)
          (set! progreso (+ progreso 1))])))
   asteroides)
  (set! asteroides (filter (lambda (a) (> (vector-ref a 3) 0)) asteroides))
  (set! balas (filter (lambda (b) (> (vector-ref b 1) 92)) balas))
  (when (and (eq? estado 'nivel2) (>= progreso META-N2))
    (completar-nivel!)))

(define (tecla-n2 k)
  (cond
    [(or (equal? k #\d) (equal? k 'right))
     (set! mov 8)
     (set! mov-t 6)]
    [(or (equal? k #\a) (equal? k 'left))
     (set! mov -8)
     (set! mov-t 6)]
    [(equal? k #\space)
     (when (= cooldown 0)
       (set! balas (cons (vector (+ nave-x 24) (- NAVE-Y 10)) balas))
       (set! cooldown 9))]))

; =========================================================
; NIVEL 3: SECUENCIA (tipo Simon)
; =========================================================
(define META-N3 6)
(define secuencia (make-vector 7 1))
(define ronda 2)            ; largo de la secuencia actual
(define fase 'espera)       ; 'espera 'mostrar 'turno 'error
(define fase-t 40)
(define entrada 0)          ; cuantos pasos ha acertado en el turno
(define lit 0)              ; pad encendido (0 = ninguno)
(define lit-t 0)

(define (color-pad k brillo)
  (cond
    [(= k 1) (if brillo (make-rgb 1.0 0.25 0.25) (make-rgb 0.55 0.12 0.12))]
    [(= k 2) (if brillo (make-rgb 0.30 1.0 0.40) (make-rgb 0.10 0.45 0.15))]
    [(= k 3) (if brillo (make-rgb 0.35 0.55 1.0) (make-rgb 0.12 0.20 0.60))]
    [else    (if brillo (make-rgb 1.0 0.92 0.20) (make-rgb 0.60 0.50 0.10))]))

(define (dibujar-pad k)
  (let ([x (+ 185 (* (modulo (- k 1) 2) 230))]
        [y (+ 110 (* (quotient (- k 1) 2) 170))]
        [on (= lit k)])
    (rect x y 200 150 (color-pad k on))
    (marco x y 200 150 (if on "white" "black"))
    (when on (marco (+ x 4) (+ y 4) 192 142 "white"))
    (texto (+ x 88) (+ y 80) (string-append "[" (number->string k) "]") (if on "black" "white"))))

(define (dibujar-n3)
  (dibujar-cabecera "SECUENCIA"
                    (string-append "RONDAS: " (number->string progreso) "/" (number->string META-N3))
                    (string-append "VIDAS: " (number->string vidas)))
  (for-each dibujar-pad '(1 2 3 4))
  (texto 250 475
         (cond
           [(eq? fase 'espera) "Preparate..."]
           [(eq? fase 'mostrar) (string-append "Memoriza la secuencia (" (number->string ronda) " pasos)")]
           [(eq? fase 'turno) (string-append "Tu turno: paso " (number->string (+ entrada 1))
                                             " de " (number->string ronda))]
           [else "Error! Se repite la secuencia"])
         "black")
  (texto 160 530 "Repite la secuencia con las teclas [1] [2] [3] [4]" "black")
  (texto 160 555 "Cada error cuesta una vida.  [m] menu | [q] salir" "black"))

(define (actualizar-n3!)
  (when (> lit-t 0)
    (set! lit-t (- lit-t 1))
    (when (= lit-t 0) (set! lit 0)))
  (cond
    [(eq? fase 'espera)
     (set! fase-t (- fase-t 1))
     (when (<= fase-t 0)
       (set! fase 'mostrar)
       (set! fase-t 0))]
    [(eq? fase 'mostrar)
     (let ([i (quotient fase-t 32)]
           [r (modulo fase-t 32)])
       (if (>= i ronda)
           (begin (set! fase 'turno)
                  (set! entrada 0)
                  (set! lit 0)
                  (set! lit-t 0))
           (begin (set! lit (if (< r 22) (vector-ref secuencia i) 0))
                  (set! fase-t (+ fase-t 1)))))]
    [(eq? fase 'error)
     (set! fase-t (- fase-t 1))
     (when (<= fase-t 0)
       (set! fase 'espera)
       (set! fase-t 40))]
    [else #f]))

(define (tecla-n3 k)
  (when (eq? fase 'turno)
    (let ([n (cond [(equal? k #\1) 1]
                   [(equal? k #\2) 2]
                   [(equal? k #\3) 3]
                   [(equal? k #\4) 4]
                   [else 0])])
      (when (> n 0)
        (set! lit n)
        (set! lit-t 10)
        (if (= n (vector-ref secuencia entrada))
            (begin
              (set! entrada (+ entrada 1))
              (when (>= entrada ronda)
                (set! progreso (+ progreso 1))
                (set! puntos (+ puntos (* 100 ronda)))
                (set! ronda (+ ronda 1))
                (if (>= progreso META-N3)
                    (completar-nivel!)
                    (begin (set! fase 'espera)
                           (set! fase-t 45)
                           (poner-mensaje "CORRECTO!" 40)))))
            (begin
              (set! vidas (- vidas 1))
              (if (<= vidas 0)
                  (begin (set! vidas 0)
                         (set! razon "Te equivocaste demasiadas veces")
                         (set! estado 'fallo))
                  (begin (set! fase 'error)
                         (set! fase-t 50)
                         (poner-mensaje "ERROR! Mira otra vez" 50)))))))))

; =========================================================
; INICIO DE NIVELES
; =========================================================
(define nombres-niveles '("MEMORIA" "ASTEROIDES" "SECUENCIA"))

(define (iniciar-nivel n)
  (set! nivel-actual n)
  (set! vidas 3)
  (set! invulnerable 0)
  (set! progreso 0)
  (cond
    [(= n 1)
     (set! cartas (list->vector (barajar '(0 0 1 1 2 2 3 3 4 4 5 5))))
     (set! halladas (make-vector 12 #f))
     (set! volteadas '())
     (set! cursor 0)
     (set! parejas 0)
     (set! fallos 0)
     (set! espera-n1 0)
     (set! estado 'nivel1)]
    [(= n 2)
     (set! nave-x 376)
     (set! mov 0)
     (set! mov-t 0)
     (set! asteroides '())
     (set! balas '())
     (set! spawn-t 40)
     (set! cooldown 0)
     (set! estado 'nivel2)]
    [else
     (set! secuencia (list->vector (map (lambda (i) (+ 1 (random 4))) '(1 2 3 4 5 6 7))))
     (set! ronda 2)
     (set! fase 'espera)
     (set! fase-t 50)
     (set! entrada 0)
     (set! lit 0)
     (set! lit-t 0)
     (set! estado 'nivel3)])
  (poner-mensaje (string-append "NIVEL " (number->string n) " - " (list-ref nombres-niveles (- n 1))) 60))

(define (empezar-nivel n)
  (set! puntos-ini puntos)
  (iniciar-nivel n))

(define (intentar-nivel n)
  (when (<= n (+ completados 1))
    (empezar-nivel n)))

; =========================================================
; TITULO / MENU, PANELES Y DIBUJO GENERAL
; =========================================================
(define (dibujar-titulo)
  (rect 0 0 800 600 (make-rgb 0.96 0.84 0.45))
  (rect 100 40 600 90 (make-rgb 0.16 0.22 0.36))
  (marco 100 40 600 90 "white")
  (texto 335 80 "I   W A N N A   W I N" "yellow")
  (texto 205 108 "Supera 3 minijuegos para desbloquear el trofeo final" "white")
  (for-each
   (lambda (i)
     (let* ([x (+ 70 (* i 235))]
            [y 170]
            [hecho (> completados i)]
            [libre (<= i completados)])
       (rect x y 200 150 (if libre (make-rgb 0.20 0.30 0.50) (make-rgb 0.45 0.45 0.48)))
       (marco x y 200 150 (if hecho "gold" "white"))
       (texto (+ x 60) (+ y 35) (string-append "NIVEL " (number->string (+ i 1))) "yellow")
       (texto (+ x 60) (+ y 65) (list-ref nombres-niveles i) "white")
       (texto (+ x 50) (+ y 105)
              (cond [hecho "COMPLETADO"] [libre "DISPONIBLE"] [else "BLOQUEADO"])
              (cond [hecho "green"] [libre "white"] [else "red"]))
       (when hecho (elip (+ x 160) (+ y 10) 30 30 "gold"))))
   '(0 1 2))
  (texto 70 360 (string-append "PUNTAJE TOTAL: " (number->string puntos)) "black")
  (texto 70 395 "[ESPACIO] Continuar | [1][2][3] Elegir nivel desbloqueado | [q] Salir" "black")
  (texto 70 440 "1. Memoria: encuentra las 6 parejas (a/d/w/s y ESPACIO)." "black")
  (texto 70 465 "2. Asteroides: esquiva o destruye 20 (a/d mover, ESPACIO dispara)." "black")
  (texto 70 490 "3. Secuencia: repite el patron de colores con las teclas 1-4." "black"))

(define (dibujar-final)
  (dibujar-cabecera "VICTORIA" "Trofeo final desbloqueado" "")
  (rect 120 120 560 330 (make-rgb 0.10 0.25 0.16))
  (marco 120 120 560 330 "gold")
  (dibujar-trofeo 370 150)
  (texto 245 270 "TODOS LOS NIVELES DESBLOQUEADOS" "yellow")
  (texto 255 305 "Completaste los 3 minijuegos en Racket." "white")
  (texto 300 340 (string-append "PUNTAJE FINAL: " (number->string puntos)) "white")
  (texto 245 400 "[r] Jugar de nuevo | [m] Menu | [q] Salir" "white"))

(define (dibujar-escena-nivel)
  (cond [(= nivel-actual 1) (dibujar-n1)]
        [(= nivel-actual 2) (dibujar-n2)]
        [else (dibujar-n3)])
  (when (> mensaje-t 0)
    (texto 330 91 mensaje "black")))

(define (dibujar-todo)
  (cond
    [(eq? estado 'titulo) (dibujar-titulo)]
    [(eq? estado 'final) (dibujar-final)]
    [else
     (dibujar-escena-nivel)
     (when (eq? estado 'completado)
       (dibujar-panel (string-append "MINIJUEGO COMPLETADO - NIVEL "
                                     (number->string (+ nivel-actual 1)) " DESBLOQUEADO")
                      (string-append "PUNTOS: " (number->string puntos))
                      "[ESPACIO] Siguiente nivel | [m] Menu"))
     (when (eq? estado 'fallo)
       (dibujar-panel "FALLASTE" razon "[r] Reintentar | [m] Menu"))])
  (copy-viewport pantalla lienzo))

; =========================================================
; TECLADO Y BUCLE PRINCIPAL
; =========================================================
(define (normalizar k) (if (char? k) (char-downcase k) k))

(define (tecla-titulo k)
  (cond
    [(or (equal? k #\space) (equal? k #\return))
     (empezar-nivel (if (>= completados 3) 1 (+ completados 1)))]
    [(equal? k #\1) (intentar-nivel 1)]
    [(equal? k #\2) (intentar-nivel 2)]
    [(equal? k #\3) (intentar-nivel 3)]))

(define (procesar-tecla k)
  (cond
    [(or (equal? k #\q) (equal? k 'escape)) (set! activo #f)]
    [(eq? estado 'titulo) (tecla-titulo k)]
    [(equal? k #\m) (set! estado 'titulo)]
    [(eq? estado 'nivel1) (tecla-n1 k)]
    [(eq? estado 'nivel2) (tecla-n2 k)]
    [(eq? estado 'nivel3) (tecla-n3 k)]
    [(eq? estado 'completado)
     (when (or (equal? k #\space) (equal? k #\return))
       (empezar-nivel (+ nivel-actual 1)))]
    [(eq? estado 'fallo)
     (when (equal? k #\r)
       (set! puntos puntos-ini)
       (iniciar-nivel nivel-actual))]
    [(eq? estado 'final)
     (when (equal? k #\r)
       (set! completados 0)
       (set! puntos 0)
       (set! estado 'titulo))]))

(define (actualizar!)
  (set! tiempo (+ tiempo 1))
  (when (> mensaje-t 0) (set! mensaje-t (- mensaje-t 1)))
  (cond [(eq? estado 'nivel1) (actualizar-n1!)]
        [(eq? estado 'nivel2) (actualizar-n2!)]
        [(eq? estado 'nivel3) (actualizar-n3!)]))

(define (bucle)
  (when activo
    (let leer ()
      (when (ready-key-press lienzo)
        (procesar-tecla (normalizar (key-value (get-key-press lienzo))))
        (leer)))
    (actualizar!)
    (dibujar-todo)
    (sleep 0.03)
    (bucle)))

(bucle)
(close-viewport lienzo)
