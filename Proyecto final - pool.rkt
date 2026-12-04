;Isabella Londoño Osorio - Pool
(require 2htdp/universe)
(require 2htdp/image)

(define R 11)

(define-struct bola (x y vx vy color))
(define-struct juego (bolas angulo fuerza puntos))
(define-struct estado (pantalla juego nivel))

;Mesa
(define mesa
  (place-image
   (rectangle 690 390 "solid" "darkgreen")
   400 250
   (place-image
    (rectangle 710 410 "solid" "goldenrod")
    400 250
    (rectangle 800 500 "solid" "saddlebrown"))))

(define agujero (circle 23 "solid" "black"))

(define (dibujar-agujeros escena)
  (place-image agujero 55 55
   (place-image agujero 400 55
    (place-image agujero 745 55
     (place-image agujero 55 445
      (place-image agujero 400 445
       (place-image agujero 745 445 escena)))))))


;Bolas iniciales
(define bolas-iniciales
  (list
   (make-bola 180 250 0 0 "white")
   (make-bola 540 250 0 0 "yellow")
   (make-bola 562 238 0 0 "blue")
   (make-bola 562 262 0 0 "red")
   (make-bola 584 226 0 0 "purple")
   (make-bola 584 250 0 0 "orange")
   (make-bola 584 274 0 0 "green")
   (make-bola 606 214 0 0 "pink")
   (make-bola 606 238 0 0 "cyan")
   (make-bola 606 262 0 0 "brown")
   (make-bola 606 286 0 0 "yellow")
   (make-bola 628 202 0 0 "red")
   (make-bola 628 226 0 0 "blue")
   (make-bola 628 250 0 0 "orange")
   (make-bola 628 274 0 0 "purple")
   (make-bola 628 298 0 0 "green")))


;Brillo de las bolas
(define (dibujar-bolas bolas escena)
  (if (empty? bolas)
      escena
      (let* ([b (car bolas)]
             [x (bola-x b)]
             [y (bola-y b)]
             [color (bola-color b)]
             [imagen
              (place-image
               (circle 3 "solid" "white")
               (- x 4) (- y 4)
               (place-image
                (circle R "outline" "black")
                x y
                (place-image
                 (circle R "solid" color)
                 x y escena)))])
        (dibujar-bolas (cdr bolas) imagen))))


;Contar bolas de colores
(define (contar-color bolas)
  (cond
    [(empty? bolas) 0]
    [(string=? (bola-color (car bolas)) "white")
     (contar-color (cdr bolas))]
    [else
     (+ 1 (contar-color (cdr bolas)))]))


;Objetivos
(define (objetivo nivel)
  (cond
    [(= nivel 1) 3]
    [(= nivel 2) 5]
    [else 15]))

(define (progreso j)
  (- 15 (contar-color (juego-bolas j))))


;Dibujar juego
(define (dibujar j nivel)
  (let* ([escena (dibujar-agujeros mesa)]
         [escena2 (dibujar-bolas (juego-bolas j) escena)]
         [b (car (juego-bolas j))]
         [linea
          (add-line escena2
                    (bola-x b)
                    (bola-y b)
                    (+ (bola-x b)
                       (* 90 (cos (juego-angulo j))))
                    (- (bola-y b)
                       (* 90 (sin (juego-angulo j))))
                    "white")]
         [panel-superior
          (place-image
           (rectangle 770 42 "solid" "black")
           400 25 linea)]
         [panel-inferior
          (place-image
           (rectangle 770 42 "solid" "black")
           400 475 panel-superior)])
    (place-image
     (text
      (string-append
       "POOL MASTER   |   NIVEL: "
       (number->string nivel)
       "   |   PUNTOS: "
       (number->string (juego-puntos j)))
      19 "gold")
     400 25
     (place-image
      (text
       (string-append
        "BOLAS RESTANTES: "
        (number->string (contar-color (juego-bolas j)))
        "   |   OBJETIVO: "
        (number->string (progreso j))
        "/"
        (number->string (objetivo nivel)))
       17 "white")
      400 475
      (place-image
       (text "FLECHAS: MOVER | ESPACIO: GOLPEAR"
             14 "white")
       400 445 panel-inferior)))))


;Mover bola
(define (mover-bola b)
  (let* ([vx (* (bola-vx b) 0.985)]
         [vy (* (bola-vy b) 0.985)]
         [x (+ (bola-x b) vx)]
         [y (+ (bola-y b) vy)])
    (make-bola
     (max 67 (min 733 x))
     (max 67 (min 433 y))
     (if (or (< x 67) (> x 733))
         (- vx) vx)
     (if (or (< y 67) (> y 433))
         (- vy) vy)
     (bola-color b))))


;Mover todas las bolas
(define (mover-todas bolas)
  (if (empty? bolas)
      empty
      (cons
       (mover-bola (car bolas))
       (mover-todas (cdr bolas)))))


;Detectar agujeros
(define (en-agujero? b)
  (or
   (and (< (bola-x b) 75)
        (< (bola-y b) 75))
   (and (> (bola-x b) 725)
        (< (bola-y b) 75))
   (and (< (bola-x b) 75)
        (> (bola-y b) 425))
   (and (> (bola-x b) 725)
        (> (bola-y b) 425))
   (and (< (abs (- (bola-x b) 400)) 22)
        (or (< (bola-y b) 75)
            (> (bola-y b) 425)))))

;Quitar bolas
(define (quitar-bolas bolas puntos)
  (cond
    [(empty? bolas)
     (list empty puntos)]

    [(en-agujero? (car bolas))
     (if (string=? (bola-color (car bolas)) "white")
         (let ([resto
                (quitar-bolas (cdr bolas) puntos)])
           (list
            (cons
             (make-bola 180 250 0 0 "white")
             (first resto))
            (second resto)))
         (quitar-bolas (cdr bolas) (+ puntos 10)))]

    [else
     (let ([resto
            (quitar-bolas (cdr bolas) puntos)])
       (list
        (cons (car bolas) (first resto))
        (second resto)))]))

;Colisiones
(define (choque b1 b2)
  (let* ([dx (- (bola-x b2) (bola-x b1))]
         [dy (- (bola-y b2) (bola-y b1))]
         [d (sqrt (+ (* dx dx) (* dy dy)))])
    (if (or (= d 0) (>= d 22))
        (list b1 b2)
        (let* ([nx (/ dx d)]
               [ny (/ dy d)]
               [separacion (/ (- 22 d) 2)]
               [producto
                (+ (* (- (bola-vx b1) (bola-vx b2)) nx)
                   (* (- (bola-vy b1) (bola-vy b2)) ny))])
          (if (> producto 0)
              (list
               (make-bola
                (- (bola-x b1) (* nx separacion))
                (- (bola-y b1) (* ny separacion))
                (- (bola-vx b1) (* producto nx))
                (- (bola-vy b1) (* producto ny))
                (bola-color b1))
               (make-bola
                (+ (bola-x b2) (* nx separacion))
                (+ (bola-y b2) (* ny separacion))
                (+ (bola-vx b2) (* producto nx))
                (+ (bola-vy b2) (* producto ny))
                (bola-color b2)))
              (list
               (make-bola
                (- (bola-x b1) (* nx separacion))
                (- (bola-y b1) (* ny separacion))
                (bola-vx b1) (bola-vy b1)
                (bola-color b1))
               (make-bola
                (+ (bola-x b2) (* nx separacion))
                (+ (bola-y b2) (* ny separacion))
                (bola-vx b2) (bola-vy b2)
                (bola-color b2))))))))

;Comparar bolas
(define (resolver-contra b otros)
  (if (empty? otros)
      (list b)
      (let* ([resultado (choque b (car otros))]
             [resto
              (resolver-contra
               (first resultado)
               (cdr otros))])
        (cons
         (first resto)
         (cons (second resultado)
               (cdr resto))))))

;Resolver colisiones
(define (resolver-colisiones bolas)
  (if (or (empty? bolas)
          (empty? (cdr bolas)))
      bolas
      (let ([resultado
             (resolver-contra
              (car bolas)
              (cdr bolas))])
        (cons
         (car resultado)
         (resolver-colisiones
          (cdr resultado))))))

;Actualizar
(define (actualizar j)
  (let* ([movidas (mover-todas (juego-bolas j))]
         [colisiones (resolver-colisiones movidas)]
         [resultado
          (quitar-bolas colisiones (juego-puntos j))])
    (make-juego
     (first resultado)
     (juego-angulo j)
     (juego-fuerza j)
     (second resultado))))

;Controles
(define (controlar j tecla)
  (cond
    [(key=? tecla "left")
     (make-juego
      (juego-bolas j)
      (+ (juego-angulo j) 0.1)
      (juego-fuerza j)
      (juego-puntos j))]

    [(key=? tecla "right")
     (make-juego
      (juego-bolas j)
      (- (juego-angulo j) 0.1)
      (juego-fuerza j)
      (juego-puntos j))]

    [(key=? tecla "up")
     (make-juego
      (juego-bolas j)
      (juego-angulo j)
      (min 50 (+ 2 (juego-fuerza j)))
      (juego-puntos j))]

    [(key=? tecla "down")
     (make-juego
      (juego-bolas j)
      (juego-angulo j)
      (max 5 (- (juego-fuerza j) 2))
      (juego-puntos j))]

    [(key=? tecla " ")
     (let ([b (car (juego-bolas j))])
       (if (and (< (abs (bola-vx b)) 0.1)
                (< (abs (bola-vy b)) 0.1))
           (make-juego
            (cons
             (make-bola
              (bola-x b)
              (bola-y b)
              (* (juego-fuerza j)
                 (cos (juego-angulo j)))
              (* -1 (juego-fuerza j)
                 (sin (juego-angulo j)))
              "white")
             (cdr (juego-bolas j)))
            (juego-angulo j)
            (juego-fuerza j)
            (juego-puntos j))
           j))]

    [else j]))

;Inicio
(define fondo-inicio
  (place-image
   (rectangle 690 390 "solid" "darkgreen")
   400 250
   (place-image
    (rectangle 710 410 "outline" "gold")
    400 250
    (rectangle 800 500 "solid" "black"))))

(define (pantalla-inicio)
  (place-image
   (text "POOL MASTER" 65 "gold")
   400 100
   (place-image
    (text "¡BIENVENIDO AL BILLAR!" 25 "white")
    400 155
    (place-image
     (circle 20 "solid" "white")
     270 250
     (place-image
      (circle 20 "solid" "red")
      320 250
      (place-image
       (circle 20 "solid" "yellow")
       370 250
       (place-image
        (circle 20 "solid" "blue")
        420 250
        (place-image
         (circle 20 "solid" "purple")
         470 250
         (place-image
          (text "[ JUGAR ]" 34 "yellow")
          400 350
          (place-image
           (text "PRESIONA J PARA COMENZAR" 17 "white")
           400 405
           (place-image
            (text "3 NIVELES DE DESAFIO" 20 "white")
            400 440 fondo-inicio)))))))))))

;Nivel completado
(define (pantalla-nivel j nivel)
  (let ([fondo
         (place-image
          (rectangle 650 300 "solid" "black")
          400 250 mesa)])
    (place-image
     (text "¡NIVEL COMPLETADO!" 43 "yellow")
     400 170
     (place-image
      (text
       (string-append
        "PUNTOS: "
        (number->string (juego-puntos j)))
       30 "white")
      400 235
      (place-image
       (text
        (string-append
         "PREPARATE PARA EL NIVEL "
         (number->string (+ nivel 1)))
        24 "white")
       400 300
       (place-image
        (text "PRESIONA J PARA CONTINUAR" 23 "yellow")
        400 370 fondo))))))

;Final
(define (pantalla-final j)
  (let ([fondo
         (place-image
          (rectangle 650 340 "solid" "black")
          400 250 mesa)])
    (place-image
     (text "¡FELICIDADES!" 55 "yellow")
     400 170
     (place-image
      (text "¡COMPLETASTE LOS 3 NIVELES!" 27 "white")
      400 240
      (place-image
       (text
        (string-append
         "PUNTUACION FINAL: "
         (number->string (juego-puntos j)))
        28 "yellow")
       400 310 fondo)))))

;Control general
(define (control-general e tecla)
  (cond
    [(eq? (estado-pantalla e) 'inicio)
     (if (key=? tecla "j")
         (make-estado
          'jugando
          (make-juego bolas-iniciales 0 20 0)
          1)
         e)]

    [(eq? (estado-pantalla e) 'nivel)
     (if (key=? tecla "j")
         (make-estado
          'jugando
          (make-juego
           bolas-iniciales
           0
           20
           (juego-puntos (estado-juego e)))
          (+ 1 (estado-nivel e)))
         e)]

    [(eq? (estado-pantalla e) 'jugando)
     (make-estado
      'jugando
      (controlar (estado-juego e) tecla)
      (estado-nivel e))]

    [else e]))

;Actualizar niveles

(define (actualizar-general e)
  (if (eq? (estado-pantalla e) 'jugando)
      (let* ([j (actualizar (estado-juego e))]
             [nivel (estado-nivel e)])
        (if (>= (progreso j) (objetivo nivel))
            (if (= nivel 3)
                (make-estado 'final j nivel)
                (make-estado 'nivel j nivel))
            (make-estado 'jugando j nivel)))
      e))

;Dibujar todas las pantallas
(define (dibujar-general e)
  (cond
    [(eq? (estado-pantalla e) 'inicio)
     (pantalla-inicio)]

    [(eq? (estado-pantalla e) 'jugando)
     (dibujar (estado-juego e) (estado-nivel e))]

    [(eq? (estado-pantalla e) 'nivel)
     (pantalla-nivel
      (estado-juego e)
      (estado-nivel e))]

    [else
     (pantalla-final (estado-juego e))]))

;Iniciar juego
(big-bang
 (make-estado
  'inicio
  (make-juego bolas-iniciales 0 20 0)
  1)
 (on-tick actualizar-general 0.03)
 (on-key control-general)
 (to-draw dibujar-general))
