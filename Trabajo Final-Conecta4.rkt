(require (lib "graphics.ss" "graphics"))
(open-graphics)
(define ventana1 (open-viewport "Cuatro en raya" 720 800))

;-------------Posiciones-------------
(define (cx c) (+ 112 (* c 75)))
(define (cy r) (+ 212 (* r 75)))

;-------------Colores-------------
(define (color-turno turno)
  (if (= turno 1) "red" "yellow"))

;; Color del texto y de los contornos (el amarillo puro casi no se lee sobre blanco)
(define (color-texto turno)
  (if (= turno 1) (make-rgb 0.85 0 0) (make-rgb 0.8 0.6 0)))

(define (oscuro color)
  (if (string=? color "red") (make-rgb 0.65 0 0) (make-rgb 0.8 0.65 0)))

(define (claro color)
  (if (string=? color "red") (make-rgb 1 0.6 0.6) (make-rgb 1 1 0.7)))

(define (otro-turno turno)
  (if (= turno 1) 2 1))

;; En modo 2 (contra la computadora) el amarillo es la computadora
(define (nombre-turno turno modo)
  (cond ((and (= modo 2) (= turno 2)) "COMPUTADORA")
        ((= turno 1) "ROJO")
        (else "AMARILLO")))

;-------------Mesa-------------
;; Franja de madera abajo, con una línea en el borde y sombra
(define (mesa)
  ((draw-solid-rectangle ventana1) (make-posn 0 720) 720 80 (make-rgb 0.55 0.35 0.15))
  ((draw-line ventana1) (make-posn 0 720) (make-posn 720 720) "black")
  ((draw-solid-rectangle ventana1) (make-posn 80 716) 565 6 (make-rgb 0.35 0.2 0.08)))

;-------------Tablero estilo Conecta 4-------------
;; Hueco: azul, círculo blanco (se ve la pared) y aro azul oscuro como relieve
(define (hueco x y)
  ((draw-solid-rectangle ventana1) (make-posn x y) 50 50 "blue")
  ((draw-solid-ellipse ventana1) (make-posn x y) 50 50 "white")
  ((draw-ellipse ventana1) (make-posn (- x 1) (- y 1)) 52 52 (make-rgb 0 0 0.55))
  ((draw-ellipse ventana1) (make-posn (- x 2) (- y 2)) 54 54 (make-rgb 0 0 0.55)))

(define (huecos-fila c r)
  (if (<= c 6)
      (begin
        (hueco (cx c) (cy r))
        (huecos-fila (+ c 1) r))))

(define (huecos r)
  (if (<= r 5)
      (begin
        (huecos-fila 0 r)
        (huecos (+ r 1)))))

;; Patas: poste azul oscuro y base más ancha apoyada en la mesa
(define (patas)
  ((draw-solid-rectangle ventana1) (make-posn 105 660) 40 60 (make-rgb 0 0 0.55))
  ((draw-solid-rectangle ventana1) (make-posn 580 660) 40 60 (make-rgb 0 0 0.55))
  ((draw-solid-rectangle ventana1) (make-posn 85 708) 80 14 (make-rgb 0 0 0.4))
  ((draw-solid-rectangle ventana1) (make-posn 560 708) 80 14 (make-rgb 0 0 0.4)))

(define (tabla)
  (patas)
  ((draw-solid-rectangle ventana1) (make-posn 90 190) 545 470 "blue")
  ((draw-rectangle ventana1) (make-posn 90 190) 545 470 "black")
  ((draw-rectangle ventana1) (make-posn 94 194) 537 462 (make-rgb 0 0 0.55))
  ((draw-rectangle ventana1) (make-posn 95 195) 535 460 (make-rgb 0 0 0.55))
  (huecos 0))

;-------------Ficha con brillo-------------
(define (ficha x y color)
  ((draw-solid-ellipse ventana1) (make-posn x y) 50 50 (oscuro color))
  ((draw-solid-ellipse ventana1) (make-posn (+ x 3) (+ y 3)) 44 44 color)
  ((draw-solid-ellipse ventana1) (make-posn (+ x 8) (+ y 6)) 20 14 (claro color))
  ((draw-solid-ellipse ventana1) (make-posn (+ x 11) (+ y 8)) 11 7 "white"))

(define (borrar-ficha x y)
  ((clear-solid-rectangle ventana1) (make-posn x y) 50 50))

(define (altura alt c)
  (remainder (quotient alt (expt 7 c)) 7))

;-------------Vista previa de la caída-------------
;; Dibuja un contorno en el hueco donde caería la ficha
(define (vista c alt turno)
  (if (< (altura alt c) 6)
      (begin
        ((draw-ellipse ventana1)
         (make-posn (cx c) (cy (- 5 (altura alt c)))) 50 50 (color-texto turno))
        ((draw-ellipse ventana1)
         (make-posn (+ (cx c) 1) (+ (cy (- 5 (altura alt c))) 1)) 48 48 (color-texto turno)))))

(define (borrar-vista c alt)
  (if (< (altura alt c) 6)
      (hueco (cx c) (cy (- 5 (altura alt c))))))

;-------------Mensajes-------------
(define (mensaje-color texto color)
  ((clear-solid-rectangle ventana1) (make-posn 100 60) 600 50)
  ((draw-string ventana1) (make-posn 100 90) texto color))

(define (mensaje2 texto)
  ((clear-solid-rectangle ventana1) (make-posn 100 110) 600 40)
  ((draw-string ventana1) (make-posn 100 135) texto "black"))

;; Borra todo y vuelve a pintar la mesa
(define (limpiar-ventana)
  ((clear-solid-rectangle ventana1) (make-posn 0 0) 720 800)
  (mesa))

;-------------Ganar-------------
(define (bit c r) (+ (* c 6) r))

(define (tiene? tab c r)
  (and (>= c 0) (<= c 6) (>= r 0) (<= r 5)
       (odd? (quotient tab (expt 2 (bit c r))))))

(define (contar tab c r dc dr)
  (if (tiene? tab c r)
      (+ 1 (contar tab (+ c dc) (+ r dr) dc dr))
      0))

(define (linea tab c r dc dr)
  (+ 1
     (contar tab (+ c dc) (+ r dr) dc dr)
     (contar tab (- c dc) (- r dr) (- dc) (- dr))))

(define (gana? tab c r)
  (or (>= (linea tab c r 1 0) 4)
      (>= (linea tab c r 0 1) 4)
      (>= (linea tab c r 1 1) 4)
      (>= (linea tab c r 1 -1) 4)))

;-------------Resaltar las 4 fichas ganadoras-------------
(define (aro x y)
  ((draw-ellipse ventana1) (make-posn (- x 3) (- y 3)) 56 56 "black")
  ((draw-ellipse ventana1) (make-posn (- x 2) (- y 2)) 54 54 "black")
  ((draw-ellipse ventana1) (make-posn (- x 1) (- y 1)) 52 52 "black"))

(define (marcar c r k dc dr)
  (if (> k 0)
      (begin
        (aro (cx c) (cy (- 5 r)))
        (marcar (+ c dc) (+ r dr) (- k 1) dc dr))))

(define (resaltar-desde c r dc dr b)
  (marcar (- c (* b dc)) (- r (* b dr)) 4 dc dr))

(define (resaltar-dir tab c r dc dr)
  (resaltar-desde c r dc dr
                  (min 3 (contar tab (- c dc) (- r dr) (- dc) (- dr)))))

(define (resaltar tab c r)
  (cond ((>= (linea tab c r 1 0) 4) (resaltar-dir tab c r 1 0))
        ((>= (linea tab c r 0 1) 4) (resaltar-dir tab c r 0 1))
        ((>= (linea tab c r 1 1) 4) (resaltar-dir tab c r 1 1))
        (else (resaltar-dir tab c r 1 -1))))

;-------------Computadora-------------
(define (puede-ganar? tab alt c)
  (and (< (altura alt c) 6)
       (gana? (+ tab (expt 2 (bit c (altura alt c)))) c (altura alt c))))

(define (buscar tab alt c)
  (cond ((> c 6) -1)
        ((puede-ganar? tab alt c) c)
        (else (buscar tab alt (+ c 1)))))

(define (al-azar alt c)
  (if (< (altura alt c) 6)
      c
      (al-azar alt (random 7))))

(define (elegir2 gano bloqueo alt)
  (cond ((>= gano 0) gano)
        ((>= bloqueo 0) bloqueo)
        (else (al-azar alt (random 7)))))

(define (elegir-col mio otro alt)
  (elegir2 (buscar mio alt 0) (buscar otro alt 0) alt))

;-------------Caída-------------
(define (caer c r destino color)
  (ficha (cx c) (cy r) color)
  (if (< r destino)
      (begin
        (sleep 0.05)
        (hueco (cx c) (cy r))
        (caer c (+ r 1) destino color))))

;-------------Teclas-------------
(define (tecla-x? tecla)
  (or (eqv? tecla #\x) (eqv? tecla #\X)))

(define (tecla-q? tecla)
  (or (eqv? tecla #\q) (eqv? tecla #\Q)))

(define (tecla-m? tecla)
  (or (eqv? tecla #\m) (eqv? tecla #\M)))

(define (tecla-n? tecla)
  (or (eqv? tecla #\n) (eqv? tecla #\N)))

;-------------Turnos (modos normales)-------------
(define (jugar c alt turno mio otro n modo)
  (if (and (= modo 2) (= turno 2))
      (pc c alt turno mio otro n modo)
      (humano c alt turno mio otro n modo)))

(define (humano c alt turno mio otro n modo)
  (ficha (cx c) 130 (color-turno turno))
  (vista c alt turno)
  (revisar c alt turno mio otro n modo (key-value (get-key-press ventana1))))

(define (revisar c alt turno mio otro n modo tecla)
  (cond ((eq? tecla 'right)   (mover c alt turno mio otro n modo (min 6 (+ c 1))))
        ((eq? tecla 'left)    (mover c alt turno mio otro n modo (max 0 (- c 1))))
        ((eqv? tecla #\space) (soltar c alt turno mio otro n modo))
        ((tecla-q? tecla)     (nueva-partida modo))
        ((tecla-x? tecla)     (salir))
        (else (humano c alt turno mio otro n modo))))

(define (mover c alt turno mio otro n modo nc)
  (borrar-ficha (cx c) 130)
  (borrar-vista c alt)
  (humano nc alt turno mio otro n modo))

(define (soltar c alt turno mio otro n modo)
  (if (>= (altura alt c) 6)
      (humano c alt turno mio otro n modo)
      (soltar-en c alt turno mio otro n modo (altura alt c))))

(define (pc c alt turno mio otro n modo)
  (sleep 0.6)
  (pc-juega alt turno mio otro n modo (elegir-col mio otro alt)))

(define (pc-juega alt turno mio otro n modo col)
  (ficha (cx col) 130 (color-turno turno))
  (sleep 0.4)
  (soltar-en col alt turno mio otro n modo (altura alt col)))

(define (soltar-en c alt turno mio otro n modo rb)
  (borrar-ficha (cx c) 130)
  (borrar-vista c alt)
  (caer c 0 (- 5 rb) (color-turno turno))
  (despues c (+ alt (expt 7 c)) turno modo
           (+ mio (expt 2 (bit c rb)))
           otro n rb))

(define (despues c alt turno modo nuevo otro n rb)
  (cond ((gana? nuevo c rb)
         (resaltar nuevo c rb)
         (fin-partida (string-append "GANA: " (nombre-turno turno modo) "!")
                      (color-texto turno) modo))
        ((= (+ n 1) 42)
         (fin-partida "EMPATE: el tablero esta lleno" "black" modo))
        (else
         (mensaje-color (string-append "Turno: " (nombre-turno (otro-turno turno) modo))
                        (color-texto (otro-turno turno)))
         (jugar c alt (otro-turno turno) otro nuevo (+ n 1) modo))))

;-------------Fin de la partida-------------
(define (fin-partida texto color modo)
  (mensaje-color texto color)
  (mensaje2 "Q = otra partida  |  M = menu  |  X = salir")
  (esperar-fin modo (key-value (get-key-press ventana1))))

(define (esperar-fin modo tecla)
  (cond ((or (tecla-q? tecla) (eqv? tecla #\2)) (nueva-partida modo))
        ((tecla-m? tecla) (menu))
        ((tecla-x? tecla) (salir))
        (else (esperar-fin modo (key-value (get-key-press ventana1))))))

;-------------Partida nueva-------------
(define (nueva-partida modo)
  (limpiar-ventana)
  (tabla)
  (mensaje-color "Turno: ROJO  (Q = reiniciar, X = salir)" (color-texto 1))
  (jugar 0 0 1 0 0 0 modo))

;-------------Puzzles (3 niveles)-------------
;; Cada nivel es una lista de 7 columnas. Cada columna va de abajo hacia arriba:
;; 1 = ficha roja, 2 = ficha amarilla. Siempre juega ROJO y gana en 1 jugada.
;; Nivel 1: horizontal      -> columna 4 (0-6), o sea la 5 contando desde 1
;; Nivel 2: diagonal sube   -> columna 3 (0-6), o sea la 4
;; Nivel 3: diagonal baja   -> columna 0 (0-6), o sea la 1
(define nivel1 (list '(2) '(1) '(1) '(1) '() '(2) '(2)))
(define nivel2 (list '(1) '(2 1) '(1 2 1) '(2 1 2) '() '() '(2)))
(define nivel3 (list '(2 1 2) '(1 2 1) '(2 1) '(1) '() '(2) '()))

(define niveles (list nivel1 nivel2 nivel3))
(define total-niveles 3)

(define (nivel-n n) (list-ref niveles (- n 1)))

;; bits-tab: máscara de bits de las fichas del jugador "valor" (mismo formato que "mio")
(define (bits-col c lista r valor)
  (cond ((null? lista) 0)
        ((= (car lista) valor)
         (+ (expt 2 (bit c r)) (bits-col c (cdr lista) (+ r 1) valor)))
        (else (bits-col c (cdr lista) (+ r 1) valor))))

(define (bits-tab cols c valor)
  (if (null? cols)
      0
      (+ (bits-col c (car cols) 0 valor)
         (bits-tab (cdr cols) (+ c 1) valor))))

;; alt-tab: alturas de todas las columnas en base 7 (mismo formato que "alt")
(define (alt-tab cols c)
  (if (null? cols)
      0
      (+ (* (length (car cols)) (expt 7 c))
         (alt-tab (cdr cols) (+ c 1)))))

;; Dibujo del nivel
(define (dibujar-col c lista r)
  (if (not (null? lista))
      (begin
        (ficha (cx c) (cy (- 5 r)) (color-turno (car lista)))
        (dibujar-col c (cdr lista) (+ r 1)))))

(define (dibujar-tab cols c)
  (if (not (null? cols))
      (begin
        (dibujar-col c (car cols) 0)
        (dibujar-tab (cdr cols) (+ c 1)))))

;; Texto de ayuda sobre la mesa (tapa el texto anterior con madera)
(define (ayuda texto)
  ((draw-solid-rectangle ventana1) (make-posn 0 740) 720 60 (make-rgb 0.55 0.35 0.15))
  ((draw-string ventana1) (make-posn 100 775) texto "white"))

;; Arranque de un nivel
(define (arrancar-puzzle n)
  (limpiar-ventana)
  (tabla)
  (dibujar-tab (nivel-n n) 0)
  (mensaje-color (string-append "PUZZLE " (number->string n)
                                " de " (number->string total-niveles)
                                ": Rojo juega y gana en 1 jugada")
                 (color-texto 1))
  (ayuda "Flechas = mover | ESPACIO = soltar | Q = reiniciar | M = menu")
  (puzzle-humano n 0
                 (bits-tab (nivel-n n) 0 1)
                 (alt-tab (nivel-n n) 0)))

;; Selector de columna
(define (puzzle-humano n c mio alt)
  (ficha (cx c) 130 (color-turno 1))
  (vista c alt 1)
  (puzzle-revisar n c mio alt (key-value (get-key-press ventana1))))

(define (puzzle-revisar n c mio alt tecla)
  (cond ((eq? tecla 'right)   (puzzle-mover n c mio alt (min 6 (+ c 1))))
        ((eq? tecla 'left)    (puzzle-mover n c mio alt (max 0 (- c 1))))
        ((eqv? tecla #\space) (puzzle-soltar n c mio alt))
        ((tecla-q? tecla)     (arrancar-puzzle n))
        ((tecla-m? tecla)     (menu))
        ((tecla-x? tecla)     (salir))
        (else (puzzle-humano n c mio alt))))

(define (puzzle-mover n c mio alt nc)
  (borrar-ficha (cx c) 130)
  (borrar-vista c alt)
  (puzzle-humano n nc mio alt))

;; Comprueba si la columna elegida completa el Conecta 4
(define (puzzle-soltar n c mio alt)
  (cond ((>= (altura alt c) 6)
         (puzzle-humano n c mio alt))
        ((puede-ganar? mio alt c)
         (puzzle-acierto n c mio alt (altura alt c)))
        (else
         (mensaje-color "Esa no es la jugada ganadora. Prueba otra columna" "black")
         (puzzle-humano n c mio alt))))

(define (puzzle-acierto n c mio alt rb)
  (borrar-ficha (cx c) 130)
  (borrar-vista c alt)
  (caer c 0 (- 5 rb) (color-turno 1))
  (resaltar (+ mio (expt 2 (bit c rb))) c rb)
  (puzzle-fin n))

;; Fin de nivel
(define (puzzle-fin n)
  (if (< n total-niveles)
      (begin
        (mensaje-color (string-append "CORRECTO! Nivel " (number->string n) " superado")
                       (color-texto 1))
        (ayuda "N = siguiente nivel | Q = repetir | M = menu | X = salir"))
      (begin
        (mensaje-color "FELICIDADES! Completaste los 3 niveles" (color-texto 1))
        (ayuda "Q = repetir nivel 3 | M = menu | X = salir")))
  (puzzle-espera n (key-value (get-key-press ventana1))))

(define (puzzle-espera n tecla)
  (cond ((and (< n total-niveles) (tecla-n? tecla))
         (arrancar-puzzle (+ n 1)))
        ((tecla-q? tecla) (arrancar-puzzle n))
        ((tecla-m? tecla) (menu))
        ((tecla-x? tecla) (salir))
        (else (puzzle-espera n (key-value (get-key-press ventana1))))))

;-------------Salir-------------
(define (salir)
  (limpiar-ventana)
  ((draw-string ventana1) (make-posn 297 400) "Gracias por jugar!" "black")
  (sleep 1.5)
  (close-viewport ventana1))

;-------------Menú-------------
(define (menu)
  (limpiar-ventana)
  ((draw-string ventana1) (make-posn 310 300) "CONECTA 4" "black")
  (ficha 222 340 "red")
  (ficha 297 340 "yellow")
  (ficha 372 340 "red")
  (ficha 447 340 "yellow")
  ((draw-string ventana1) (make-posn 265 450) "1 = Contra la computadora" "black")
  ((draw-string ventana1) (make-posn 265 480) "2 = 2  jugadores" "black")
  ((draw-string ventana1) (make-posn 265 510) "3 = Puzzles (3 niveles)" "black")
  ((draw-string ventana1) (make-posn 265 540) "X = Salir" "black")
  (esperar-menu (key-value (get-key-press ventana1))))

(define (esperar-menu tecla)
  (cond ((eqv? tecla #\1) (nueva-partida 2))
        ((eqv? tecla #\2) (nueva-partida 1))
        ((eqv? tecla #\3) (arrancar-puzzle 1))
        ((tecla-x? tecla) (salir))
        (else (esperar-menu (key-value (get-key-press ventana1))))))
(menu)