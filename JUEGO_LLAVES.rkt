;; =====================================================
;;  LLENA EL VASO  -  juego de 3 niveles en DrRacket
;;  Hecho por Isabella Rios Gómez
;; =====================================================

(require (lib "graphics.ss" "graphics"))
(open-graphics)

(define ventana1 (open-viewport "Llena el vaso" 420 720))

;; colores del juego
(define amarillo (make-rgb 1 0.75 0.1))
(define azul (make-rgb 0.1 0.55 0.95))
(define gris (make-rgb 0.88 0.88 0.88))
(define barra-color (make-rgb 0.4 0.42 0.47))

;; -----------------------------------------------------
;;  FUNCIONES DE AYUDA
;; -----------------------------------------------------

;; ¿el punto (px, py) está dentro del rectángulo (x, y, ancho, alto)?
(define (dentro? px py x y ancho alto)
  (and (>= px x) (<= px (+ x ancho))
       (>= py y) (<= py (+ y alto))))

;; espera un clic y devuelve su posición (ignora clics viejos)
(define (clic)
  (begin
    (viewport-flush-input ventana1)
    (mouse-click-posn (get-mouse-click ventana1))))

;; líneas verticales de la cuadrícula
(define (lineas-v x)
  (if (> x 420)
      (void)
      (begin
        ((draw-line ventana1) (make-posn x 60) (make-posn x 660) gris)
        (lineas-v (+ x 60)))))

;; líneas horizontales de la cuadrícula
(define (lineas-h y)
  (if (> y 660)
      (void)
      (begin
        ((draw-line ventana1) (make-posn 0 y) (make-posn 420 y) gris)
        (lineas-h (+ y 60)))))

;; texto de abajo (instrucciones o resultado)
(define (mensaje texto)
  (begin
    ((clear-solid-rectangle ventana1) (make-posn 0 662) 420 58)
    ((draw-string ventana1) (make-posn 20 695) texto)))

;; limpia la ventana y dibuja la base de cada nivel
(define (pantalla titulo instruccion)
  (begin
    ((clear-viewport ventana1))
    (lineas-v 0)
    (lineas-h 60)
    ((draw-string ventana1) (make-posn 180 35) titulo)
    (mensaje instruccion)))

;; llave: cuerpo de color + boquilla gris (cx es el centro)
(define (llave cx y color)
  (begin
    ((draw-solid-rectangle ventana1) (make-posn (- cx 25) y) 50 30 color)
    ((draw-rectangle ventana1) (make-posn (- cx 25) y) 50 30 "black")
    ((draw-solid-rectangle ventana1) (make-posn (- cx 12) (+ y 30)) 24 15 "gray")
    ((draw-rectangle ventana1) (make-posn (- cx 12) (+ y 30)) 24 15 "black")))

;; vaso vacío (cx es el centro, y es el borde de arriba)
(define (vaso cx y)
  (begin
    ((draw-line ventana1) (make-posn (- cx 25) y) (make-posn (+ cx 25) y) "black")
    ((draw-line ventana1) (make-posn (- cx 25) y) (make-posn (- cx 20) (+ y 70)) "black")
    ((draw-line ventana1) (make-posn (- cx 20) (+ y 70)) (make-posn (+ cx 20) (+ y 70)) "black")
    ((draw-line ventana1) (make-posn (+ cx 20) (+ y 70)) (make-posn (+ cx 25) y) "black")))

;; chorro de agua que baja desde y hasta yfin
(define (chorro cx y yfin color)
  (if (>= y yfin)
      (void)
      (begin
        ((draw-solid-rectangle ventana1) (make-posn (- cx 4) y) 8 10 color)
        (sleep 0.02)
        (chorro cx (+ y 10) yfin color))))

;; el agua sube dentro del vaso
(define (llenar cx y nivel color)
  (if (> nivel 55)
      (void)
      (begin
        ((draw-solid-rectangle ventana1) (make-posn (- cx 19) (- (+ y 69) nivel)) 38 nivel color)
        (sleep 0.04)
        (llenar cx y (+ nivel 5) color))))

;; -----------------------------------------------------
;;  NIVEL 1: una llave encima del vaso
;; -----------------------------------------------------

(define (nivel1)
  (begin
    (pantalla "NIVEL 1" "Haz clic en la llave para llenar el vaso")
    (llave 210 180 amarillo)
    (vaso 210 480)
    (jugar1)))

(define (jugar1)
  (revisar1 (clic)))

(define (revisar1 p)
  (if (dentro? (posn-x p) (posn-y p) 185 180 50 45)
      (begin
        (chorro 210 225 540 amarillo)
        (llenar 210 480 5 amarillo)
        (mensaje "Bien! Vaso lleno")
        (sleep 1.5)
        (nivel2 0))
      (jugar1)))

;; -----------------------------------------------------
;;  NIVEL 2: hay que girar la barra para desviar el agua
;;  estado 0 = plana
;;  estado 1 = baja hacia la derecha
;;  estado 2 = baja hacia la izquierda
;; -----------------------------------------------------

;; barra gruesa: varias líneas seguidas
(define (barra x1 y1 x2 y2 k)
  (if (> k 6)
      (void)
      (begin
        ((draw-line ventana1) (make-posn x1 (+ y1 (- k 3))) (make-posn x2 (+ y2 (- k 3))) barra-color)
        (barra x1 y1 x2 y2 (+ k 1)))))

(define (dibujar-barra estado)
  (cond
    [(= estado 0) (barra 90 420 210 420 0)]
    [(= estado 1) (barra 90 385 210 455 0)]
    [else (barra 90 455 210 385 0)]))

;; el agua resbala por la barra inclinada
(define (rampa x y xfin dx color)
  (if (= x xfin)
      (void)
      (begin
        ((draw-solid-rectangle ventana1) (make-posn (- x 4) (- y 8)) 8 8 color)
        (sleep 0.03)
        (rampa (+ x dx) (+ y 3.5) xfin dx color))))

;; cada clic en la barra la pasa a la siguiente posición
(define (siguiente estado)
  (if (= estado 2)
      0
      (+ estado 1)))

(define (nivel2 estado)
  (begin
    (pantalla "NIVEL 2" "Gira la barra con clic y luego abre la llave")
    (llave 150 180 amarillo)
    (vaso 210 540)
    (dibujar-barra estado)
    (jugar2 estado)))

(define (jugar2 estado)
  (revisar2 estado (clic)))

(define (revisar2 estado p)
  (cond
    [(dentro? (posn-x p) (posn-y p) 80 375 140 90) (nivel2 (siguiente estado))]
    [(dentro? (posn-x p) (posn-y p) 125 180 50 45) (soltar2 estado)]
    [else (jugar2 estado)]))

(define (soltar2 estado)
  (cond
    [(= estado 0)
     (begin
       (chorro 150 225 415 amarillo)
       (mensaje "El agua se quedo en la barra. Clic para repetir")
       (clic)
       (nivel2 0))]
    [(= estado 1)
     (begin
       (chorro 150 225 415 amarillo)
       (rampa 150 420 210 6 amarillo)
       (chorro 210 455 600 amarillo)
       (llenar 210 540 5 amarillo)
       (mensaje "Bien! Vaso lleno")
       (sleep 1.5)
       (nivel3))]
    [else
     (begin
       (chorro 150 225 415 amarillo)
       (rampa 150 420 90 -6 amarillo)
       (chorro 90 455 655 amarillo)
       (mensaje "Se rego el agua. Clic para repetir")
       (clic)
       (nivel2 0))]))

;; -----------------------------------------------------
;;  NIVEL 3: dos llaves y dos vasos
;;  a = 1 cuando el vaso amarillo está lleno
;;  b = 1 cuando el vaso azul está lleno
;; -----------------------------------------------------

(define (nivel3)
  (begin
    (pantalla "NIVEL 3" "Llena los dos vasos")
    (llave 90 180 amarillo)
    (llave 330 180 azul)
    (vaso 90 480)
    (vaso 330 480)
    (jugar3 0 0)))

(define (jugar3 a b)
  (if (and (= a 1) (= b 1))
      (begin
        (mensaje "GANASTE! Completaste los 3 niveles")
        (display "fin"))
      (revisar3 a b (clic))))

(define (revisar3 a b p)
  (cond
    [(and (= a 0) (dentro? (posn-x p) (posn-y p) 65 180 50 45))
     (begin
       (chorro 90 225 540 amarillo)
       (llenar 90 480 5 amarillo)
       (jugar3 1 b))]
    [(and (= b 0) (dentro? (posn-x p) (posn-y p) 305 180 50 45))
     (begin
       (chorro 330 225 540 azul)
       (llenar 330 480 5 azul)
       (jugar3 a 1))]
    [else (jugar3 a b)]))

;; -----------------------------------------------------
;;  PANTALLA DE INICIO: escoger el nivel
;; -----------------------------------------------------

(define rosado (make-rgb 1 0.8 0.87))
(define morado (make-rgb 0.6 0.2 0.6))
(define morado-claro (make-rgb 0.85 0.55 0.85))

;; un botón cuadrado con el número del nivel (x es la esquina izquierda)
(define (boton x numero)
  (begin
    ((draw-solid-rectangle ventana1) (make-posn x 300) 90 90 morado)
    ((draw-rectangle ventana1) (make-posn x 300) 90 90 morado-claro)
    ((draw-rectangle ventana1) (make-posn (+ x 1) 301) 88 88 morado-claro)
    ((draw-string ventana1) (make-posn (+ x 28) 340) "NIVEL" "white")
    ((draw-string ventana1) (make-posn (+ x 42) 362) numero "white")))

(define (menu)
  (begin
    ((clear-viewport ventana1))
    ((draw-solid-rectangle ventana1) (make-posn 0 0) 420 720 rosado)
    ((draw-solid-rectangle ventana1) (make-posn 60 180) 300 50 morado)
    ((draw-string ventana1) (make-posn 145 210) "SELECCIONA EL NIVEL" "white")
    (boton 45 "1")
    (boton 165 "2")
    (boton 285 "3")
    ((draw-string ventana1) (make-posn 145 450) "Haz clic en un nivel" morado)
    (elegir)))

(define (elegir)
  (revisar-menu (clic)))

(define (revisar-menu p)
  (cond
    [(dentro? (posn-x p) (posn-y p) 45 300 90 90) (nivel1)]
    [(dentro? (posn-x p) (posn-y p) 165 300 90 90) (nivel2 0)]
    [(dentro? (posn-x p) (posn-y p) 285 300 90 90) (nivel3)]
    [else (elegir)]))

;; -----------------------------------------------------
;;  ARRANCA EL JUEGO
;; -----------------------------------------------------
(menu)