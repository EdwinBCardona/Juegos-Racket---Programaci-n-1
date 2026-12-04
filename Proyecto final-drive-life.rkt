(require 2htdp/image)
(require 2htdp/universe)

; Tamano de la ventana y espacio de la cuadricula
(define ANCHO 760)
(define ALTO 420)
(define PASO-GRID 20)

; =========================================================
; 1. DIBUJO DEL FONDO DE CUADRICULA
; =========================================================

; Dibuja las lineas verticales una por una hasta llegar al ancho de la pantalla
(define (dibujar-lineas-v x escena)
  (if (> x ANCHO)
      escena
      (dibujar-lineas-v (+ x PASO-GRID)
                        (add-line escena x 0 x ALTO (make-color 230 230 230)))))

; Dibuja las lineas horizontales hasta cubrir todo el alto
(define (dibujar-lineas-h y escena)
  (if (> y ALTO)
      escena
      (dibujar-lineas-h (+ y PASO-GRID)
                        (add-line escena 0 y ANCHO y (make-color 230 230 230)))))

; Junta las lineas verticales y horizontales sobre un fondo blanco
(define FONDO-CUADRICULA
  (dibujar-lineas-h 0 (dibujar-lineas-v 0 (empty-scene ANCHO ALTO "white"))))

; =========================================================
; 2. DIBUJOS DEL CARRITO, META Y BOTONES
; =========================================================

; Rueda blanca con borde gris oscuro
(define RUEDA-MIN
  (overlay (circle 4 "solid" "white")
           (circle 6 "solid" (make-color 45 45 45))))

; Armo el carrito juntando las dos ruedas abajo y dos rectangulos rojos arriba
(define CARRITO
  (overlay/align "middle" "bottom"
                 (beside RUEDA-MIN (rectangle 14 1 "solid" "transparent") RUEDA-MIN)
                 (above/align "right"
                              (overlay (rectangle 32 13 "solid" (make-color 225 40 50))
                                       (rectangle 36 17 "solid" (make-color 45 45 45)))
                              (overlay (rectangle 42 12 "solid" (make-color 225 40 50))
                                       (rectangle 46 16 "solid" (make-color 45 45 45)))
                              (rectangle 1 4 "solid" "transparent"))))

; Cuadro de meta estilo bandera de carreras (3x3 cuadritos)
(define META-CUADROS
  (let* ([n (square 11 "solid" (make-color 45 45 45))]
         [b (square 11 "solid" "white")]
         [f1 (beside n b n)]
         [f2 (beside b n b)])
    (overlay (above f1 f2 f1)
             (square 36 "solid" (make-color 45 45 45)))))

; Linea punteada que sirve de guia en el primer nivel
(define (crear-punteada n)
  (if (<= n 0)
      empty-image
      (beside (rectangle 7 3 "solid" (make-color 55 55 55))
              (rectangle 9 3 "solid" "transparent")
              (crear-punteada (- n 1)))))

(define GUIA-PUNTEADA (crear-punteada 31))

; Base circular blanca con borde oscuro para los botones de arriba
(define CIRCULO-BTN
  (overlay (circle 15 "solid" "white")
           (circle 16.5 "solid" (make-color 65 65 65))))

; Boton de las tres rayitas para abrir el menu de niveles
(define BTN-MENU
  (overlay (above (rectangle 13 2.5 "solid" (make-color 65 65 65))
                  (rectangle 1 2.5 "solid" "transparent")
                  (rectangle 13 2.5 "solid" (make-color 65 65 65))
                  (rectangle 1 2.5 "solid" "transparent")
                  (rectangle 13 2.5 "solid" (make-color 65 65 65)))
           CIRCULO-BTN))

; Boton de la rueda/flecha circular para reiniciar el nivel
(define BTN-RESET
  (overlay (text/font "↻" 20 (make-color 65 65 65) "Arial" 'swiss 'normal 'bold #f)
           CIRCULO-BTN))

; Boton de sonido (si esta apagado le pone una raya roja encima)
(define (btn-sonido activo?)
  (define bocina
    (beside (rectangle 4 7 "solid" (make-color 65 65 65))
            (rotate 90 (triangle 11 "solid" (make-color 65 65 65)))))
  (if activo?
      (overlay (beside bocina (rectangle 2 1 "solid" "transparent") (circle 2.5 "solid" (make-color 65 65 65)))
               CIRCULO-BTN)
      (overlay (rotate 45 (rectangle 22 2 "solid" "crimson"))
               bocina
               CIRCULO-BTN)))

; Funcion para crear los botones ovalados de abajo (START, RETRY, NEXT, FINISH)
(define (crear-pill texto color-borde color-texto)
  (define cuerpo
    (beside (circle 22 "solid" "white")
            (rectangle 86 44 "solid" "white")
            (circle 22 "solid" "white")))
  (define borde
    (beside (circle 24 "solid" color-borde)
            (rectangle 86 48 "solid" color-borde)
            (circle 24 "solid" color-borde)))
  (overlay (text/font texto 21 color-texto "Arial" 'swiss 'normal 'bold #f)
           cuerpo
           borde))

(define BOTON-START  (crear-pill "START"  (make-color 48 138 192) (make-color 48 138 192)))
(define BOTON-RETRY  (crear-pill "RETRY"  (make-color 220 65 65)  (make-color 220 65 65)))
(define BOTON-NEXT   (crear-pill "NEXT"   (make-color 55 170 95)  (make-color 55 170 95)))
(define BOTON-FINISH (crear-pill "FINISH" (make-color 55 170 95)  (make-color 55 170 95)))

; =========================================================
; 3. ELEMENTOS DE LA PANTALLA DE SELECCION DE NIVELES
; =========================================================

; Titulo LEVELS blanco con borde oscuro grueso
(define TITULO-LEVELS
  (overlay (text/font "LEVELS" 44 "white" "Arial" 'swiss 'normal 'bold #f)
           (text/font "LEVELS" 48 (make-color 55 55 55) "Arial" 'swiss 'normal 'bold #f)))

; Dibuja cada circulo de nivel (1, 2 o 3)
(define (dibujar-circulo-nivel num)
  (overlay (text/font (number->string num) 24 (make-color 55 55 55) "Arial" 'swiss 'normal 'bold #f)
           (circle 30 "solid" "white")
           (circle 32 "solid" (make-color 55 55 55))))

; Dibuja unicamente los 3 primeros circulos de niveles centrados en pantalla
(define (dibujar-fila-niveles n escena)
  (if (> n 3)
      escena
      (let* ([x (+ 270 (* (- n 1) 110))] ; Posiciones: 270, 380 y 490
             [circulo (dibujar-circulo-nivel n)])
        (dibujar-fila-niveles (+ n 1)
                              (place-image circulo x 250 escena)))))

; =========================================================
; 4. CONFIGURACION DE LOS 3 NIVELES JUGABLES
; =========================================================
; Cada nivel guarda: (x-carro y-carro x-meta y-meta guia-punteada? plataformas obstaculos)
; Cada plataforma ahora guarda: (x1 x2 y alto) para poder hacer bloques grises gruesos

(define NIVEL-1
  (list 175 224 585 224 #t
        (list (list 135 625 242 4))
        empty))

; Nivel 2 igual a la imagen: bloque gris elevado a la izquierda y bloque gris largo abajo a la derecha
(define NIVEL-2
  (list 125 182 705 278 #f
        (list (list 95 315 200 28)     ; Plataforma superior izquierda
              (list 315 730 300 28))   ; Plataforma inferior derecha con la meta
        empty))

(define NIVEL-3
  (list 140 264 610 264 #f
        (list (list 90 220 282 24)
              (list 540 670 282 24))
        (list (list 365 395 190 360))))

(define NIVELES (list NIVEL-1 NIVEL-2 NIVEL-3))

; Estructura principal que guarda todo lo que pasa en el juego en cada momento
; pantalla puede ser: 'intro | 'niveles | 'nivel
; estado puede ser: 'dibujando | 'jugando | 'gano | 'perdio | 'victoria
(define-struct juego (pantalla lvl cx cy camino sonido? estado))

; Estado con el que arranca el programa
(define INICIO (make-juego 'intro 0 0 0 empty #t 'dibujando))

; Carga los datos iniciales de un nivel especifico (sirve para empezar o reiniciar)
(define (cargar-nivel idx sonido?)
  (define datos (list-ref NIVELES idx))
  (make-juego 'nivel idx (first datos) (second datos) empty sonido? 'dibujando))

; =========================================================
; 5. FUNCIONES PARA DIBUJAR EL ESCENARIO Y LA INTERFAZ
; =========================================================

; Dibuja las plataformas rectangulares grises con borde oscuro como en la imagen
(define (dibujar-plataformas plats escena)
  (if (empty? plats)
      escena
      (let* ([p (first plats)]
             [x1 (first p)] [x2 (second p)] [y (third p)] [h (fourth p)]
             [w (- x2 x1)]
             [cx (/ (+ x1 x2) 2)]
             [cy (+ y (/ h 2))]
             [bloque (if (<= h 6)
                         (rectangle w h "solid" (make-color 55 55 55))
                         (overlay (rectangle (- w 4) (- h 4) "solid" (make-color 204 204 204))
                                  (rectangle w h "solid" (make-color 55 55 55))))])
        (dibujar-plataformas (rest plats)
                             (place-image bloque cx cy escena)))))

; Dibuja los bloques rojos que hacen perder si los tocas
(define (dibujar-obstaculos obs escena)
  (if (empty? obs)
      escena
      (let* ([o (first obs)]
             [x1 (first o)] [x2 (second o)] [y1 (third o)] [y2 (fourth o)]
             [w (- x2 x1)] [h (- y2 y1)]
             [cx (/ (+ x1 x2) 2)] [cy (/ (+ y1 y2) 2)])
        (dibujar-obstaculos (rest obs)
                            (place-image (overlay (rectangle (- w 4) (- h 4) "solid" (make-color 225 40 50))
                                                  (rectangle w h "solid" (make-color 45 45 45)))
                                         cx cy escena)))))

; Dibuja los puntos negros gruesos que el jugador va trazando con el mouse
(define (dibujar-trazo pts escena)
  (if (empty? pts)
      escena
      (place-image (circle 4.5 "solid" (make-color 20 20 20))
                   (first (first pts))
                   (second (first pts))
                   (dibujar-trazo (rest pts) escena))))

; Dibuja la pantalla correspondiente segun en donde este el jugador
(define (renderizar estado)
  (cond
    ; 1. Pantalla inicial TAP TO PLAY
    [(eq? (juego-pantalla estado) 'intro)
     (place-image (text/font "TAP TO PLAY" 28 (make-color 85 85 85) "Arial" 'swiss 'normal 'bold #f)
                  (/ ANCHO 2) (/ ALTO 2)
                  FONDO-CUADRICULA)]
    
    ; 2. Pantalla de seleccion de niveles (solo circulos 1, 2 y 3)
    [(eq? (juego-pantalla estado) 'niveles)
     (let* ([e1 (place-image TITULO-LEVELS (/ ANCHO 2) 95 FONDO-CUADRICULA)]
            [e2 (place-image BTN-MENU 690 35 e1)]
            [e3 (place-image (btn-sonido (juego-sonido? estado)) 732 35 e2)])
       (dibujar-fila-niveles 1 e3))]
    
    ; 3. Pantalla dentro de un nivel
    [else
     (let* ([datos (list-ref NIVELES (juego-lvl estado))]
            [meta-x (third datos)]
            [meta-y (fourth datos)]
            [punteada? (fifth datos)]
            [plats (sixth datos)]
            [obs (seventh datos)]
            [e1 (if punteada?
                    (place-image GUIA-PUNTEADA 380 242 FONDO-CUADRICULA)
                    (dibujar-plataformas plats FONDO-CUADRICULA))]
            [e2 (dibujar-obstaculos obs e1)]
            [e3 (place-image META-CUADROS meta-x (- meta-y 16) e2)]
            [e4 (dibujar-trazo (juego-camino estado) e3)]
            [e5 (place-image CARRITO (juego-cx estado) (juego-cy estado) e4)]
            [e6 (place-image (text/font (string-append "LEVEL " (number->string (+ (juego-lvl estado) 1)))
                                        22 (make-color 65 65 65) "Arial" 'swiss 'normal 'bold #f)
                             220 28 e5)]
            [e7 (place-image BTN-MENU 645 28 e6)]
            [e8 (place-image BTN-RESET 690 28 e7)]
            [e9 (place-image (btn-sonido (juego-sonido? estado)) 735 28 e8)]
            [boton-inf (case (juego-estado estado)
                         ['dibujando BOTON-START]
                         ['perdio    BOTON-RETRY]
                         ['gano      BOTON-NEXT]
                         ['victoria  BOTON-FINISH]
                         [else       empty-image])])
       (if (image=? boton-inf empty-image)
           e9
           (place-image boton-inf (/ ANCHO 2) 392 e9)))]))

; =========================================================
; 6. FISICA DEL CARRITO, GRAVEDAD Y COLISIONES
; =========================================================

; Revisa si el carrito tiene una plataforma fija justo debajo
(define (suelo-plataforma x cy plats)
  (if (empty? plats)
      9999
      (let* ([p (first plats)]
             [x1 (first p)] [x2 (second p)] [y (third p)])
        (if (and (>= x x1) (<= x x2) (<= cy (+ y 6)))
            (- y 18)
            (suelo-plataforma x cy (rest plats))))))

; Revisa si el carrito tiene un punto dibujado por nosotros justo debajo
(define (suelo-trazo x cy pts mejor-y)
  (if (empty? pts)
      mejor-y
      (let ([px (first (first pts))]
            [py (second (first pts))])
        (if (and (< (abs (- px x)) 18) (>= py (- cy 18)) (< py mejor-y))
            (suelo-trazo x cy (rest pts) (- py 18))
            (suelo-trazo x cy (rest pts) mejor-y)))))

; Comprueba si el carrito choco contra algun bloque rojo
(define (choco-obs? cx cy obs)
  (if (empty? obs)
      #f
      (let* ([o (first obs)]
             [x1 (first o)] [x2 (second o)] [y1 (third o)] [y2 (fourth o)])
        (if (and (> (+ cx 20) x1) (< (- cx 20) x2)
                 (> (+ cy 15) y1) (< (- cy 15) y2))
            #t
            (choco-obs? cx cy (rest obs))))))

; Actualiza el movimiento del carrito en cada instante cuando presiono START
(define (tick estado)
  (if (or (not (eq? (juego-pantalla estado) 'nivel))
          (not (eq? (juego-estado estado) 'jugando)))
      estado
      (let* ([datos (list-ref NIVELES (juego-lvl estado))]
             [meta-x (third datos)]
             [meta-y (fourth datos)]
             [plats (sixth datos)]
             [obs (seventh datos)]
             [nx (+ (juego-cx estado) 4)] ; Avanza hacia la derecha
             [cy (juego-cy estado)]
             [y-plat (suelo-plataforma nx cy plats)]
             [y-trazo (suelo-trazo nx cy (juego-camino estado) 9999)]
             [suelo (min y-plat y-trazo)])
        (cond
          ; Si llega a la bandera de cuadros gana el nivel (si es el 3, marca victoria total)
          [(and (>= nx (- meta-x 18)) (<= (abs (- cy (- meta-y 18))) 28))
           (if (= (juego-lvl estado) (- (length NIVELES) 1))
               (make-juego 'nivel (juego-lvl estado) nx cy (juego-camino estado) (juego-sonido? estado) 'victoria)
               (make-juego 'nivel (juego-lvl estado) nx cy (juego-camino estado) (juego-sonido? estado) 'gano))]
          ; Si se cae de la pantalla o toca un bloque rojo pierde
          [(or (> cy ALTO) (> nx ANCHO) (choco-obs? nx cy obs))
           (make-juego 'nivel (juego-lvl estado) nx cy (juego-camino estado) (juego-sonido? estado) 'perdio)]
          ; Si tiene suelo o camino dibujado rueda sobre el (permite bajar rampas suaves)
          [(<= (abs (- cy suelo)) 22)
           (make-juego 'nivel (juego-lvl estado) nx suelo (juego-camino estado) (juego-sonido? estado) 'jugando)]
          ; Si no hay nada debajo cae por gravedad
          [else
           (make-juego 'nivel (juego-lvl estado) nx (+ cy 5) (juego-camino estado) (juego-sonido? estado) 'jugando)]))))

; =========================================================
; 7. CONTROLES DEL MOUSE Y TECLADO
; =========================================================

; Sirve para saber si el clic cayo dentro del area de un boton
(define (en-area? x y bx by bw bh)
  (and (>= x (- bx (/ bw 2))) (<= x (+ bx (/ bw 2)))
       (>= y (- by (/ bh 2))) (<= y (+ by (/ bh 2)))))

; Revisa si se hizo clic en alguno de los 3 circulos de nivel (1, 2 o 3)
(define (detectar-nivel-clic x y n)
  (if (> n 3)
      #f
      (let ([bx (+ 270 (* (- n 1) 110))])
        (if (en-area? x y bx 250 64 64)
            (- n 1)
            (detectar-nivel-clic x y (+ n 1))))))

; Maneja todos los clics y el dibujo con el mouse
(define (raton estado x y evento)
  (cond
    ; Clic en TAP TO PLAY para entrar al nivel 1
    [(and (eq? (juego-pantalla estado) 'intro)
          (string=? evento "button-down"))
     (cargar-nivel 0 (juego-sonido? estado))]
    
    ; --- CLICS EN LA PANTALLA DE SELECCION DE NIVELES ---
    [(and (eq? (juego-pantalla estado) 'niveles)
          (string=? evento "button-down"))
     (cond
       ; Boton de sonido en el menu de niveles
       [(en-area? x y 732 35 34 34)
        (make-juego 'niveles (juego-lvl estado) 0 0 empty (not (juego-sonido? estado)) 'dibujando)]
       ; Boton de tres rayitas vuelve al nivel en el que estabamos
       [(en-area? x y 690 35 34 34)
        (cargar-nivel (juego-lvl estado) (juego-sonido? estado))]
       ; Clic en alguno de los 3 circulos de nivel (1, 2 o 3)
       [else
        (let ([elegido (detectar-nivel-clic x y 1)])
          (if elegido
              (cargar-nivel elegido (juego-sonido? estado))
              estado))])]
    
    ; --- CLICS DENTRO DE UN NIVEL ---
    ; Clic en los tres botones/rayitas (arriba a la derecha) abre el menu LEVELS
    [(and (eq? (juego-pantalla estado) 'nivel)
          (string=? evento "button-down")
          (en-area? x y 645 28 34 34))
     (make-juego 'niveles (juego-lvl estado) 0 0 empty (juego-sonido? estado) 'dibujando)]
    
    ; Clic en la rueda de reintentar (arriba a la derecha) reinicia el nivel actual
    [(and (eq? (juego-pantalla estado) 'nivel)
          (string=? evento "button-down")
          (en-area? x y 690 28 34 34))
     (cargar-nivel (juego-lvl estado) (juego-sonido? estado))]
    
    ; Clic en el boton de sonido (arriba a la derecha)
    [(and (eq? (juego-pantalla estado) 'nivel)
          (string=? evento "button-down")
          (en-area? x y 735 28 34 34))
     (make-juego 'nivel (juego-lvl estado) (juego-cx estado) (juego-cy estado)
                 (juego-camino estado) (not (juego-sonido? estado)) (juego-estado estado))]
    
    ; Clic en el boton inferior (START, RETRY, NEXT o FINISH)
    [(and (eq? (juego-pantalla estado) 'nivel)
          (string=? evento "button-down")
          (en-area? x y (/ ANCHO 2) 392 135 50))
     (case (juego-estado estado)
       ['dibujando (make-juego 'nivel (juego-lvl estado) (juego-cx estado) (juego-cy estado)
                               (juego-camino estado) (juego-sonido? estado) 'jugando)]
       ['perdio    (cargar-nivel (juego-lvl estado) (juego-sonido? estado))]
       ['gano      (cargar-nivel (+ (juego-lvl estado) 1) (juego-sonido? estado))]
       ['victoria  (make-juego 'niveles 0 0 0 empty (juego-sonido? estado) 'dibujando)]
       [else       estado])]
    
    ; Arrastrar el mouse dentro de la cuadricula para dibujar el puente
    [(and (eq? (juego-pantalla estado) 'nivel)
          (or (string=? evento "drag") (string=? evento "button-down"))
          (eq? (juego-estado estado) 'dibujando)
          (> y 55) (< y 355))
     (make-juego 'nivel
                 (juego-lvl estado)
                 (juego-cx estado)
                 (juego-cy estado)
                 (cons (list x y) (juego-camino estado))
                 (juego-sonido? estado)
                 'dibujando)]
    [else estado]))

; Controles por teclado (ESPACIO para arrancar, R para reiniciar)
(define (teclado estado k)
  (cond
    [(and (eq? (juego-pantalla estado) 'intro) (or (key=? k " ") (key=? k "\r")))
     (cargar-nivel 0 (juego-sonido? estado))]
    [(and (key=? k " ") (eq? (juego-estado estado) 'dibujando))
     (make-juego 'nivel (juego-lvl estado) (juego-cx estado) (juego-cy estado)
                 (juego-camino estado) (juego-sonido? estado) 'jugando)]
    [(or (key=? k "r") (key=? k "R"))
     (cargar-nivel (juego-lvl estado) (juego-sonido? estado))]
    [else estado]))

; Arranca el juego
(big-bang INICIO
  [to-draw renderizar]
  [on-tick tick 0.025]
  [on-mouse raton]
  [on-key teclado])