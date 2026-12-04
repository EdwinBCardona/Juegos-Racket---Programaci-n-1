;  TAP TO DUNK - Proyecto final de Programación 1

;  Controles: clic del mouse (o cualquier tecla) = impulso hacia arriba

(require (lib "graphics.ss" "graphics"))

;; ---------- 1. CONSTANTES ----------
(define ANCHO-V 600)          ; ancho de la ventana
(define ALTO-V 520)           ; alto de la ventana
(define SUELO 440)            ; y donde empieza el piso
(define RADIO 14)             ; radio del balón (dibujo)
(define RADIO-HIT 12)         ; radio usado para choques
(define GRAVEDAD 0.4)         ; cuánto aumenta vy en cada fotograma
(define IMPULSO -8)           ; vy que recibe el balón al dar un toque (negativo = sube)
(define TECHO 70)             ; el balón no sube más arriba de este y
(define ESPERA 0.01)          ; pausa entre fotogramas (segundos)

(define BOLA-X0 70)           ; posición inicial del balón
(define BOLA-Y0 220)

(define ARO-X 440)            ; x del borde delantero del aro
(define ARO-ANCHO 70)         ; ancho de la boca del aro
(define ARO-Y0 230)           ; altura inicial del aro
(define RED-ALTO 40)          ; alto de la malla

(define TABLERO-X 520)        ; x del tablero
(define TABLERO-ARRIBA 100)
(define TABLERO-ABAJO 340)

(define PILAR-X 250)          ; obstáculo del nivel 3
(define PILAR-ANCHO 28)
(define PILAR-ARRIBA 260)

;; ---------- 2. VENTANA ----------
(open-graphics)
(define ventana (open-viewport "Tap To Dunk" ANCHO-V ALTO-V))

;; ---------- 3. HERRAMIENTAS DE DIBUJO ----------
(define (entero n) (inexact->exact (round n)))

(define (rgb rojo verde azul)
  (make-rgb (exact->inexact (/ rojo 255))
            (exact->inexact (/ verde 255))
            (exact->inexact (/ azul 255))))

(define BLANCO (rgb 255 255 255))
(define NEGRO (rgb 25 25 25))
(define NARANJA (rgb 232 119 34))
(define NARANJA-CLARO (rgb 255 170 90))
(define ROJO-ARO (rgb 225 50 30))
(define ROJO-OSC (rgb 170 35 35))
(define GRIS (rgb 130 130 140))
(define GRIS-OSC (rgb 70 70 80))
(define GRIS-CLARO (rgb 200 200 210))
(define MADERA-1 (rgb 205 145 75))
(define MADERA-2 (rgb 188 128 62))
(define CREMA (rgb 255 244 214))
(define AMARILLO (rgb 255 214 60))
(define PANEL-OSC (rgb 30 30 45))

(define (rect x y w h color)
  ((draw-solid-rectangle ventana)
   (make-posn (entero x) (entero y)) (entero w) (entero h) color))

(define (elipse x y w h color)
  ((draw-solid-ellipse ventana)
   (make-posn (entero x) (entero y)) (entero w) (entero h) color))

(define (contorno x y w h color)
  ((draw-ellipse ventana)
   (make-posn (entero x) (entero y)) (entero w) (entero h) color))

(define (linea x1 y1 x2 y2 color)
  ((draw-line ventana)
   (make-posn (entero x1) (entero y1))
   (make-posn (entero x2) (entero y2)) color))

(define (texto x y s color)
  ((draw-string ventana) (make-posn (entero x) (entero y)) s color))

(define (negrita x y s color)
  (begin (texto x y s color)
         (texto (+ x 1) y s color)))

(define (x-centrado s)
  (- 300 (* 3.5 (string-length s))))

;; ---------- 4. FONDO Y CANCHA ----------
(define (color-banda k)
  (rgb (+ 40 (* 5 k)) (+ 100 (* 5 k)) (+ 200 (* 2 k))))

(define (bandas k)
  (cond ((>= k 22) 'listo)
        (else (begin
                (rect 0 (* 20 k) ANCHO-V 20 (color-banda k))
                (bandas (+ k 1))))))

(define (tablas k)
  (cond ((>= k 5) 'listo)
        (else (begin
                (rect 0 (+ SUELO (* 16 k)) ANCHO-V 16
                      (if (= (remainder k 2) 0) MADERA-1 MADERA-2))
                (tablas (+ k 1))))))

(define (nube x y)
  (begin
    (elipse x (+ y 10) 64 22 BLANCO)
    (elipse (+ x 12) y 40 28 BLANCO)
    (elipse (+ x 36) (+ y 8) 36 20 BLANCO)))

(define (decoracion)
  (begin
    (elipse 500 8 44 44 AMARILLO)
    (nube 60 14)
    (nube 290 20)))

(define (cancha)
  (begin
    (bandas 0)
    (decoracion)
    (tablas 0)
    (rect 0 SUELO ANCHO-V 4 BLANCO)))

;; Borra un rectángulo repintando SOLO esa zona con las bandas del cielo
(define (borrar-bandas x y w h k)
  (cond ((or (>= k 22) (>= (* 20 k) (+ y h))) 'listo)
        (else (begin
                (rect x (max y (* 20 k)) w
                      (- (min (+ y h) (+ (* 20 k) 20)) (max y (* 20 k)))
                      (color-banda k))
                (borrar-bandas x y w h (+ k 1))))))

(define (borrar-area x y w h)
  (borrar-bandas (entero x) (entero y) (entero w) (entero h)
                 (quotient (max 0 (entero y)) 20)))

;; ---------- 5. TABLERO, ARO, OBSTÁCULO Y BALÓN ----------
(define (dibujar-tablero)
  (begin
    (rect (+ TABLERO-X 12) (- TABLERO-ABAJO 30) 22 8 GRIS-OSC)
    (rect (+ TABLERO-X 34) (- TABLERO-ABAJO 30) 10
          (- SUELO (- TABLERO-ABAJO 30)) GRIS)
    (rect (+ TABLERO-X 26) (- SUELO 8) 26 8 GRIS-OSC)
    (rect (- TABLERO-X 3) (- TABLERO-ARRIBA 3) 18
          (+ (- TABLERO-ABAJO TABLERO-ARRIBA) 6) GRIS-OSC)
    (rect TABLERO-X TABLERO-ARRIBA 12
          (- TABLERO-ABAJO TABLERO-ARRIBA) BLANCO)))

(define (red-hilos hy i)
  (cond ((> i 6) 'listo)
        (else (begin
                (linea (+ ARO-X 5 (* 10 i)) (+ hy 5)
                       (+ ARO-X 17 (* 6 i)) (+ hy RED-ALTO) BLANCO)
                (if (< i 6)
                    (begin
                      (linea (+ ARO-X 5 (* 10 i)) (+ hy 5)
                             (+ ARO-X 23 (* 6 i)) (+ hy RED-ALTO) BLANCO)
                      (linea (+ ARO-X 15 (* 10 i)) (+ hy 5)
                             (+ ARO-X 17 (* 6 i)) (+ hy RED-ALTO) BLANCO))
                    'listo)
                (red-hilos hy (+ i 1))))))

(define (dibujar-aro hy)
  (begin
    (red-hilos hy 0)
    (linea (+ ARO-X 11) (+ hy 22) (+ ARO-X 59) (+ hy 22) BLANCO)
    (linea (+ ARO-X 17) (+ hy RED-ALTO) (+ ARO-X 53) (+ hy RED-ALTO) BLANCO)
    (rect ARO-X hy (- TABLERO-X 3 ARO-X) 5 ROJO-ARO)
    (elipse (- ARO-X 2) (- hy 1) 8 8 ROJO-ARO)))

(define (borrar-aro hy nivel)
  (if (> (vel-aro nivel) 0)
      (borrar-area (- ARO-X 6) (- hy 6)
                   (- TABLERO-X 3 (- ARO-X 6)) (+ RED-ALTO 14))
      'listo))

(define (dibujar-pilar nivel)
  (if (= nivel 3)
      (begin
        (rect PILAR-X (+ PILAR-ARRIBA 8) PILAR-ANCHO
              (- SUELO (+ PILAR-ARRIBA 8)) ROJO-OSC)
        (rect PILAR-X (+ PILAR-ARRIBA 30) PILAR-ANCHO 14 BLANCO)
        (rect PILAR-X (+ PILAR-ARRIBA 80) PILAR-ANCHO 14 BLANCO)
        (rect (- PILAR-X 4) PILAR-ARRIBA (+ PILAR-ANCHO 8) 8 NEGRO))
      'listo))

(define (dibujar-bola x y)
  (begin
    (elipse (- x RADIO) (- y RADIO) (* 2 RADIO) (* 2 RADIO) NARANJA)
    (elipse (- x 9) (- y 11) 8 6 NARANJA-CLARO)
    (contorno (- x RADIO) (- y RADIO) (* 2 RADIO) (* 2 RADIO) NEGRO)
    (linea x (- y RADIO) x (+ y RADIO) NEGRO)
    (linea (- x RADIO) y (+ x RADIO) y NEGRO)
    (linea (- x 10) (- y 9) (- x 5) y NEGRO)
    (linea (- x 5) y (- x 10) (+ y 9) NEGRO)
    (linea (+ x 10) (- y 9) (+ x 5) y NEGRO)
    (linea (+ x 5) y (+ x 10) (+ y 9) NEGRO)))

(define (borrar-bola x y)
  (borrar-area (- x RADIO 3) (- y RADIO 3)
               (+ (* 2 RADIO) 6) (+ (* 2 RADIO) 6)))

;; Repinta aro y obstáculo solo cuando el balón pasa cerca de ellos
(define (redibujar-fijos nivel nx hy)
  (begin
    (if (or (> (vel-aro nivel) 0) (> nx (- ARO-X 40)))
        (dibujar-aro hy)
        'listo)
    (if (and (= nivel 3) (> nx (- PILAR-X 40)) (< nx (+ PILAR-X 70)))
        (dibujar-pilar nivel)
        'listo)))

;; ---------- 6. PANELES, HUD Y MENSAJES ----------
(define (panel titulo l1 l2 l3)
  (begin
    (rect 140 150 320 170 NEGRO)
    (rect 146 156 308 158 CREMA)
    (rect 146 156 308 8 NARANJA)
    (negrita (x-centrado titulo) 190 titulo NEGRO)
    (texto (x-centrado l1) 225 l1 GRIS-OSC)
    (texto (x-centrado l2) 250 l2 GRIS-OSC)
    (negrita (x-centrado l3) 290 l3 ROJO-OSC)))

(define (dibujar-hud nivel enc)
  (begin
    (rect 0 480 ANCHO-V 40 PANEL-OSC)
    (negrita 15 502 (string-append "NIVEL " (number->string nivel)) AMARILLO)
    (texto 130 502
           (string-append "ENCESTES: " (number->string enc)
                          " / " (number->string (meta-nivel nivel)))
           BLANCO)
    (texto 360 502 "Clic o tecla = impulso" GRIS-CLARO)))

(define (mensaje s color)
  (begin
    (rect 210 98 180 40 NEGRO)
    (rect 213 101 174 34 color)
    (negrita (x-centrado s) 120 s NEGRO)))

(define (borrar-mensaje)
  (borrar-area 210 98 180 40))

;; ---------- 7. ENTRADA DEL JUGADOR ----------
(define (hay-toque?)
  (cond ((ready-mouse-click ventana) (begin (get-mouse-click ventana) #t))
        ((ready-key-press ventana) (begin (get-key-press ventana) #t))
        (else #f)))

(define (vaciar)
  (if (hay-toque?) (vaciar) 'listo))

(define (esperar-toque)
  (cond ((hay-toque?) 'listo)
        (else (begin (sleep 0.05) (esperar-toque)))))

(define (pausa-hasta-toque)
  (begin (vaciar) (esperar-toque)))

;; ---------- 8. DATOS DE CADA NIVEL ----------
(define (meta-nivel nivel)
  (cond ((= nivel 1) 3) ((= nivel 2) 4) (else 5)))

(define (vx nivel)
  (cond ((= nivel 1) 3) ((= nivel 2) 3.5) (else 4)))

(define (vel-aro nivel)
  (cond ((= nivel 1) 0) ((= nivel 2) 1.3) (else 2.4)))

(define (aro-min nivel)
  (cond ((= nivel 1) 230) ((= nivel 2) 175) (else 165)))

(define (aro-max nivel)
  (cond ((= nivel 1) 230) ((= nivel 2) 285) (else 300)))

(define (siguiente-dy hy dy nivel)
  (cond ((<= hy (aro-min nivel)) (abs dy))
        ((>= hy (aro-max nivel)) (- (abs dy)))
        (else dy)))

;; ---------- 9. REGLAS DEL JUEGO ----------
(define (encesto? nx ny yant nhy)
  (and (< yant nhy)
       (>= ny nhy)
       (>= nx (+ ARO-X 10))
       (<= nx (+ ARO-X ARO-ANCHO -10))))

(define (choca-pilar? nivel nx ny)
  (and (= nivel 3)
       (> (+ nx RADIO-HIT) (- PILAR-X 4))
       (< (- nx RADIO-HIT) (+ PILAR-X PILAR-ANCHO 4))
       (> (+ ny RADIO-HIT) PILAR-ARRIBA)))

(define (fallo? nivel nx ny)
  (or (>= (+ ny RADIO 4) SUELO)
      (>= (+ nx RADIO 4) TABLERO-X)
      (choca-pilar? nivel nx ny)))

;; ---------- 10. CICLO PRINCIPAL (recursión de cola) ----------
(define (vy-con-toque vy)
  (if (hay-toque?) IMPULSO vy))

(define (ciclo nivel enc x y vy hy dy)
  (begin
    (borrar-bola x y)
    (borrar-aro hy nivel)
    (avanzar nivel enc x y (vy-con-toque vy) hy dy)))

(define (avanzar nivel enc x y vyt hy dy)
  (decidir nivel enc
           (+ x (vx nivel))
           (max TECHO (+ y vyt))
           (+ vyt GRAVEDAD)
           y
           (+ hy (siguiente-dy hy dy nivel))
           (siguiente-dy hy dy nivel)))

(define (decidir nivel enc nx ny nvy yant nhy ndy)
  (cond
    ((encesto? nx ny yant nhy)
     (canasta nivel enc nhy ndy))
    ((fallo? nivel nx ny)
     (fallar nivel enc nhy ndy))
    (else
     (begin
       (dibujar-bola nx ny)
       (redibujar-fijos nivel nx nhy)
       (sleep ESPERA)
       (ciclo nivel enc nx ny nvy nhy ndy)))))

(define (canasta nivel enc nhy ndy)
  (begin
    (dibujar-aro nhy)
    (dibujar-pilar nivel)
    (mensaje "¡CANASTA!" AMARILLO)
    (sleep 0.8)
    (borrar-mensaje)
    (if (= (+ enc 1) (meta-nivel nivel))
        (nivel-completado nivel)
        (reiniciar nivel (+ enc 1) nhy ndy))))

(define (fallar nivel enc nhy ndy)
  (begin
    (dibujar-aro nhy)
    (dibujar-pilar nivel)
    (mensaje "¡FALLASTE!" (rgb 255 120 110))
    (sleep 0.8)
    (borrar-mensaje)
    (reiniciar nivel enc nhy ndy)))

(define (reiniciar nivel enc hy dy)
  (begin
    (dibujar-hud nivel enc)
    (dibujar-bola BOLA-X0 BOLA-Y0)
    (vaciar)
    (ciclo nivel enc BOLA-X0 BOLA-Y0 0 hy dy)))

;; ---------- 11. PANTALLAS Y NIVELES ----------
(define (escena nivel hy)
  (begin
    (cancha)
    (dibujar-tablero)
    (dibujar-pilar nivel)
    (dibujar-aro hy)))

(define (descripcion nivel)
  (cond ((= nivel 1) "Aro fijo y sin obstáculos")
        ((= nivel 2) "El aro sube y baja")
        (else "Aro veloz y un obstáculo")))

(define (jugar-nivel nivel)
  (begin
    (escena nivel ARO-Y0)
    (dibujar-hud nivel 0)
    (panel (string-append "NIVEL " (number->string nivel))
           (descripcion nivel)
           (string-append "Meta: " (number->string (meta-nivel nivel)) " encestes")
           "Haz clic para jugar")
    (pausa-hasta-toque)
    (escena nivel ARO-Y0)
    (dibujar-bola BOLA-X0 BOLA-Y0)
    (ciclo nivel 0 BOLA-X0 BOLA-Y0 0 ARO-Y0 (vel-aro nivel))))

(define (nivel-completado nivel)
  (begin
    (dibujar-hud nivel (meta-nivel nivel))
    (panel (string-append "¡NIVEL " (number->string nivel) " COMPLETADO!")
           "¡Excelente puntería!"
           (if (= nivel 3) "Superaste los 3 niveles" "Prepárate: sube la dificultad")
           "Haz clic para continuar")
    (pausa-hasta-toque)
    (if (= nivel 3)
        (pantalla-final)
        (jugar-nivel (+ nivel 1)))))

(define (pantalla-final)
  (begin
    (escena 1 ARO-Y0)
    (dibujar-bola 110 330)
    (panel "¡GANASTE!"
           "Completaste los 3 niveles"
           "Eres muy pro del baloncesto :v"
           "Haz clic para volver al inicio")
    (pausa-hasta-toque)
    (pantalla-inicio)))

(define (pantalla-inicio)
  (begin
    (escena 1 ARO-Y0)
    (dibujar-bola 110 330)
    (panel "TAP TO DUNK"
           "Encesta el balón en el aro"
           "Clic o tecla = impulso hacia arriba"
           "Haz clic para comenzar")
    (pausa-hasta-toque)
    (jugar-nivel 1)))

;; ---------- 12. ¡A JUGAR! ----------
(pantalla-inicio)