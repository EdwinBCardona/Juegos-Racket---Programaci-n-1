
;***************************************************************************
; Proyecto Final: Bad Ice Cream 
; Librería: graphics.ss
;Programación 1
;diego felipe suarez franco

;***************************************************************************
(require (lib "graphics.ss" "graphics"))
(open-graphics)

; ==========================================================================
; 1. VENTANA, DOBLE BÚFER Y PALETA DE COLORES
; ==========================================================================
(define FILAS 11)
(define COLUMNAS 13)
(define TAM 45) ; 45x45 px por casilla (5 pasos de 9 px)
(define ANCHO (* COLUMNAS TAM))        ; 585 px
(define ALTO (+ (* FILAS TAM) 65))     ; 560 px

(define ventana (open-viewport "Bad Ice Cream" ANCHO ALTO))
(define buffer  (open-pixmap   "Bad Ice Cream" ANCHO ALTO))
;colores 
; Colores del escenario nevado
(define c_nieve1       (make-rgb (/ 232 255.0) (/ 246 255.0) (/ 255 255.0)))
(define c_nieve2       (make-rgb (/ 216 255.0) (/ 237 255.0) (/ 252 255.0)))
(define c_sombra       (make-rgb (/ 170 255.0) (/ 202 255.0) (/ 228 255.0)))
(define c_muro_base    (make-rgb (/ 52  255.0) (/ 78  255.0) (/ 115 255.0)))
(define c_muro_tope    (make-rgb (/ 82  255.0) (/ 118 255.0) (/ 165 255.0)))
(define c_hielo_cuerpo (make-rgb (/ 85  255.0) (/ 205 255.0) (/ 255 255.0)))
(define c_hielo_borde  (make-rgb (/ 40  255.0) (/ 155 255.0) (/ 225 255.0)))
(define c_hielo_luz    (make-rgb (/ 215 255.0) (/ 248 255.0) (/ 255 255.0)))
(define c_soplo        (make-rgb (/ 180 255.0) (/ 240 255.0) (/ 255 255.0)))
(define c_cono         (make-rgb (/ 218 255.0) (/ 154 255.0) (/ 74  255.0)))
(define c_cono_oscuro  (make-rgb (/ 175 255.0) (/ 115 255.0) (/ 45  255.0)))
(define c_hud          (make-rgb (/ 22  255.0) (/ 34  255.0) (/ 54  255.0)))

; Helpers para coordenadas y dimensiones enteras >= 1
(define (ent x) (inexact->exact (round x)))
(define (dim x) (max 1 (inexact->exact (round x))))

; ==========================================================================
; 2. MAPAS DE LOS 3 NIVELES Y SUS OLEADAS DE FRUTAS
; Códigos: 0=Suelo | 1=Muro | 2=Hielo | 3=Fruta | 4=Fruta Congelada
; ==========================================================================
(define MAPA_1_OLEADA_1
  '((1 1 1 1 1 1 1 1 1 1 1 1 1)
    (1 0 0 0 2 0 3 0 2 0 0 0 1)
    (1 0 1 0 2 0 1 0 2 0 1 0 1)
    (1 3 0 0 0 0 0 0 0 0 0 3 1)
    (1 0 2 2 1 0 2 0 1 2 2 0 1)
    (1 3 0 0 0 0 0 0 0 0 0 3 1)
    (1 0 2 2 1 0 2 0 1 2 2 0 1)
    (1 3 0 0 0 0 0 0 0 0 0 3 1)
    (1 0 1 0 2 0 1 0 2 0 1 0 1)
    (1 0 0 0 2 0 3 0 2 0 0 0 1)
    (1 1 1 1 1 1 1 1 1 1 1 1 1)))

(define FRUTAS_1_OLEADA_2 '((2 . 1) (10 . 1) (6 . 3) (3 . 5) (9 . 5) (6 . 7) (2 . 9) (10 . 9)))

(define MAPA_2_OLEADA_1
  '((1 1 1 1 1 1 1 1 1 1 1 1 1)
    (1 4 0 2 0 0 3 0 0 2 0 4 1)
    (1 0 1 2 1 0 2 0 1 2 1 0 1)
    (1 0 0 0 0 0 4 0 0 0 0 0 1)
    (1 2 1 0 1 2 1 2 1 0 1 2 1)
    (1 3 0 0 2 0 0 0 2 0 0 3 1)
    (1 2 1 0 1 2 1 2 1 0 1 2 1)
    (1 0 0 0 0 0 4 0 0 0 0 0 1)
    (1 0 1 2 1 0 2 0 1 2 1 0 1)
    (1 4 0 2 0 0 3 0 0 2 0 4 1)
    (1 1 1 1 1 1 1 1 1 1 1 1 1)))

(define FRUTAS_2_OLEADA_2 '((2 . 2) (10 . 2) (4 . 3) (8 . 3) (4 . 7) (8 . 7) (2 . 8) (10 . 8)))

(define MAPA_3_OLEADA_1
  '((1 1 1 1 1 1 1 1 1 1 1 1 1)
    (1 4 2 3 0 2 4 2 0 3 2 4 1)
    (1 2 1 0 1 0 2 0 1 0 1 2 1)
    (1 3 0 0 2 0 3 0 2 0 0 3 1)
    (1 0 1 2 1 0 1 0 1 2 1 0 1)
    (1 4 2 0 0 0 0 0 0 0 2 4 1)
    (1 0 1 2 1 0 1 0 1 2 1 0 1)
    (1 3 0 0 2 0 3 0 2 0 0 3 1)
    (1 2 1 0 1 0 2 0 1 0 1 2 1)
    (1 4 2 3 0 2 4 2 0 3 2 4 1)
    (1 1 1 1 1 1 1 1 1 1 1 1 1)))

(define FRUTAS_3_OLEADA_2 '((4 . 1) (8 . 1) (3 . 3) (9 . 3) (3 . 5) (9 . 5) (3 . 7) (9 . 7) (4 . 9) (8 . 9)))

; ==========================================================================
; 3. ESTADO DEL JUEGO, PARTÍCULAS Y ENTIDADES
; ==========================================================================
(define sabor_elegido 'vainilla)
(define nivel_elegido 1)
(define niveles_completados (vector #f #f #f))

(define nivel_actual 1)
(define oleada_actual 1)
(define puntaje 0)
(define puntaje_inicio_nivel 0)
(define tiempo_inicial (current-seconds))
(define tiempo_nivel 110)
(define estado_juego 'jugando)  ; 'jugando, 'perdiste, 'ganaste

; Animación activa del jugador: 'normal, 'soplar, 'patear
(define accion_jugador 'normal)
(define timer_accion 0)
(define nivel_derretido 0)

(define mapa_actual (make-vector FILAS))

; Vector jugador: #(grid-x grid-y pixel-x pixel-y dir pasos-restantes)
(define jugador (vector 6 5 (* 6 TAM) (* 5 TAM) 'down 0))

; Vector enemigo: #(grid-x grid-y pixel-x pixel-y dir pasos-restantes tipo pausa)
(define enemigos null)

; Lista de partículas visuales: #(x y vx vy vida color tam)
(define particulas null)

; Lista de textos flotantes "+100": #(x y vida texto)
(define textos_flotantes null)

(define (marcar_nivel_completado! n)
  (when (and (>= n 1) (<= n 3))
    (vector-set! niveles_completados (- n 1) #t)))

(define (clonar_mapa lista)
  (list->vector (map list->vector lista)))

(define (obtener_celda x y)
  (if (and (>= x 0) (< x COLUMNAS) (>= y 0) (< y FILAS))
      (vector-ref (vector-ref mapa_actual y) x)
      1))

(define (cambiar_celda! x y valor)
  (vector-set! (vector-ref mapa_actual y) x valor))

(define (contar_frutas)
  (define (recorrer f c total)
    (cond
      [(>= f FILAS) total]
      [(>= c COLUMNAS) (recorrer (+ f 1) 0 total)]
      [(or (= (obtener_celda c f) 3) (= (obtener_celda c f) 4))
       (recorrer f (+ c 1) (+ total 1))]
      [else (recorrer f (+ c 1) total)]))
  (recorrer 0 0 0))

; Generadores de partículas de animación
(define (emitir_fragmentos_hielo! gx gy)
  (define cx (+ (* gx TAM) 20))
  (define cy (+ (* gy TAM) 20))
  (set! particulas
        (append
         (list (vector cx cy -4 -5 8 c_hielo_luz 7)
               (vector cx cy  4 -5 8 "white"     7)
               (vector cx cy -5  3 8 c_hielo_cuerpo 6)
               (vector cx cy  5  3 8 c_hielo_luz 6))
         particulas)))

(define (emitir_chispas_frio! gx gy color)
  (define cx (+ (* gx TAM) 22))
  (define cy (+ (* gy TAM) 22))
  (set! particulas
        (append
         (list (vector (- cx 10) (- cy 10) -2 -2 7 color 5)
               (vector (+ cx 10) (- cy 10)  2 -2 7 "white" 5)
               (vector (- cx 10) (+ cy 10) -2  2 7 "white" 5)
               (vector (+ cx 10) (+ cy 10)  2  2 7 color 5))
         particulas)))

(define (emitir_pisada_nieve! px py)
  (set! particulas
        (cons (vector (+ px 18 (random 9)) (+ py 36) 0 -1 5 "white" 4)
              particulas)))

(define (agregar_texto_flotante! gx gy txt)
  (set! textos_flotantes
        (cons (vector (+ (* gx TAM) 10) (+ (* gy TAM) 10) 14 txt)
              textos_flotantes)))

(define (actualizar_efectos!)
  (when (> timer_accion 0)
    (set! timer_accion (- timer_accion 1))
    (when (= timer_accion 0)
      (set! accion_jugador 'normal)))

  (set! particulas
        (filter (lambda (p) (> (vector-ref p 4) 0))
                (map (lambda (p)
                       (vector (+ (vector-ref p 0) (vector-ref p 2))
                               (+ (vector-ref p 1) (vector-ref p 3))
                               (vector-ref p 2)
                               (+ (vector-ref p 3) 1)
                               (- (vector-ref p 4) 1)
                               (vector-ref p 5)
                               (vector-ref p 6)))
                     particulas)))

  (set! textos_flotantes
        (filter (lambda (t) (> (vector-ref t 2) 0))
                (map (lambda (t)
                       (vector (vector-ref t 0)
                               (- (vector-ref t 1) 2)
                               (- (vector-ref t 2) 1)
                               (vector-ref t 3)))
                     textos_flotantes))))

(define (activar_segunda_oleada!)
  (set! oleada_actual 2)
  (define coords (cond [(= nivel_actual 1) FRUTAS_1_OLEADA_2]
                       [(= nivel_actual 2) FRUTAS_2_OLEADA_2]
                       [else FRUTAS_3_OLEADA_2]))
  (for-each (lambda (par)
              (define fx (car par))
              (define fy (cdr par))
              (define actual (obtener_celda fx fy))
              (cambiar_celda! fx fy (if (= actual 2) 4 3))
              (emitir_chispas_frio! fx fy "gold"))
            coords))

(define (crear_enemigo x y dir tipo pausa)
  (vector x y (* x TAM) (* y TAM) dir 0 tipo pausa))

; Carga el nivel n (si es nuevo nivel guarda puntaje_inicio_nivel; si se reinicia lo restaura)
(define (cargar_nivel n conservar_inicio?)
  (set! estado_juego 'jugando)
  (set! accion_jugador 'normal)
  (set! timer_accion 0)
  (set! nivel_derretido 0)
  (set! particulas null)
  (set! textos_flotantes null)
  (set! nivel_actual n)
  (set! oleada_actual 1)
  (if conservar_inicio?
      (set! puntaje_inicio_nivel puntaje)
      (set! puntaje puntaje_inicio_nivel))
  (set! tiempo_inicial (current-seconds))
  (set! jugador (vector 6 5 (* 6 TAM) (* 5 TAM) 'down 0))
  (cond
    [(= n 1)
     (set! mapa_actual (clonar_mapa MAPA_1_OLEADA_1))
     (set! enemigos (list (crear_enemigo 1 1 'right 'troll 2)
                          (crear_enemigo 11 9 'left 'troll 2)))]
    [(= n 2)
     (set! mapa_actual (clonar_mapa MAPA_2_OLEADA_1))
     (set! enemigos (list (crear_enemigo 1 5 'right 'toro 2)
                          (crear_enemigo 11 5 'left 'troll 2)
                          (crear_enemigo 6 1 'down 'troll 2)))]
    [(= n 3)
     (set! mapa_actual (clonar_mapa MAPA_3_OLEADA_1))
     (set! enemigos (list (crear_enemigo 1 1 'right 'toro 1)
                          (crear_enemigo 11 1 'left 'toro 1)
                          (crear_enemigo 1 9 'right 'troll 1)
                          (crear_enemigo 11 9 'left 'troll 1)))]))

; ==========================================================================
; 4. RENDERIZADO Y ANIMACIONES ESTILO BAD ICE CREAM
; ==========================================================================
(define (onda_suave velocidad amplitud)
  (ent (* (sin (/ (current-milliseconds) velocidad)) amplitud)))

(define (dibujar_hielo_base px py escala destello?)
  (define margen (cond [(= escala 1) 14] [(= escala 2) 8] [else 2]))
  (define w (dim (- TAM (* margen 2))))
  (define h (dim (- TAM (* margen 2))))
  ((draw-solid-rectangle buffer) (make-posn (+ px margen) (+ py margen 2)) w h c_hielo_borde)
  ((draw-solid-rectangle buffer) (make-posn (+ px margen) (+ py margen)) w (dim (- h 2))
                                 (if destello? "white" c_hielo_cuerpo))
  ((draw-solid-rectangle buffer) (make-posn (+ px margen 2) (+ py margen 2))
                                 (dim (- w 4)) (dim (quotient h 4)) c_hielo_luz))
;color hielo
(define (dibujar_hielo_frente px py)
  ((draw-rectangle buffer) (make-posn (+ px 2) (+ py 1)) (- TAM 4) (- TAM 4) c_hielo_borde)
  ((draw-rectangle buffer) (make-posn (+ px 3) (+ py 2)) (- TAM 6) (- TAM 6) "white")
  ((draw-line buffer) (make-posn (+ px 7) (+ py 7)) (make-posn (+ px 16) (+ py 16)) "white")
  ((draw-line buffer) (make-posn (+ px 8) (+ py 7)) (make-posn (+ px 17) (+ py 16)) "white"))
;cambio de colores frutas
; Dibuja cada tipo de fruta (también usado en las tarjetas del menú de niveles)
(define (dibujar_icono_fruta px py tipo_fruta fondo_color flotar sombra?)
  (define fy (+ py flotar))
  (when sombra?
    ((draw-solid-ellipse buffer) (make-posn (+ px 13) (+ py 36)) 19 6 c_sombra))
  (cond
    [(eq? tipo_fruta 'platano)
     ((draw-solid-ellipse buffer) (make-posn (+ px 11) (+ fy 14)) 22 18 "gold")
     ((draw-solid-ellipse buffer) (make-posn (+ px 16) (+ fy 12)) 18 14 fondo_color)
     ((draw-solid-rectangle buffer) (make-posn (+ px 11) (+ fy 13)) 4 4 "saddlebrown")]
    [(eq? tipo_fruta 'uvas)
     ((draw-solid-rectangle buffer) (make-posn (+ px 21) (+ fy 8)) 3 6 "forestgreen")
     ((draw-solid-ellipse buffer) (make-posn (+ px 13) (+ fy 14)) 10 10 "darkorchid")
     ((draw-solid-ellipse buffer) (make-posn (+ px 22) (+ fy 14)) 10 10 "darkorchid")
     ((draw-solid-ellipse buffer) (make-posn (+ px 17) (+ fy 22)) 10 10 "mediumorchid")]
    [(eq? tipo_fruta 'sandia)
     ((draw-solid-ellipse buffer) (make-posn (+ px 10) (+ fy 12)) 25 23 "forestgreen")
     ((draw-solid-ellipse buffer) (make-posn (+ px 13) (+ fy 15)) 19 17 "crimson")
     ((draw-solid-ellipse buffer) (make-posn (+ px 18) (+ fy 20)) 3 3 "black")
     ((draw-solid-ellipse buffer) (make-posn (+ px 24) (+ fy 22)) 3 3 "black")]
    [else ; Naranja
     ((draw-solid-rectangle buffer) (make-posn (+ px 21) (+ fy 8)) 3 7 "forestgreen")
     ((draw-solid-ellipse buffer) (make-posn (+ px 11) (+ fy 13)) 23 22 "darkorange")
     ((draw-solid-ellipse buffer) (make-posn (+ px 15) (+ fy 17)) 6 6 "white")]))

(define (dibujar_fruta_detallada px py flotar congelada?)
  (define tipo (cond [(and (= nivel_actual 1) (= oleada_actual 1)) 'platano]
                     [(and (= nivel_actual 1) (= oleada_actual 2)) 'uvas]
                     [(and (= nivel_actual 2) (= oleada_actual 1)) 'sandia]
                     [else 'naranja]))
  (define fondo (if congelada? c_hielo_cuerpo c_nieve1))
  (dibujar_icono_fruta px py tipo fondo (if congelada? 0 flotar) (not congelada?))
  (when (and (not congelada?) (= (modulo (quotient (current-milliseconds) 180) 6) 0))
    (define fy (+ py flotar))
    ((draw-line buffer) (make-posn (+ px 29) (+ fy 12)) (make-posn (+ px 35) (+ fy 12)) "white")
    ((draw-line buffer) (make-posn (+ px 32) (+ fy 9))  (make-posn (+ px 32) (+ fy 15)) "white")))

(define (dibujar_helado px py dir sabor caminando? altura_extra)
  (define color_bola (cond [(eq? sabor 'fresa) "hotpink"]
                           [(eq? sabor 'chocolate) "saddlebrown"]
                           [else "ivory"]));color del helado
  ((draw-solid-ellipse buffer) (make-posn (+ px 10) (+ py 37)) 25 7 c_sombra)

  (cond
    [(> nivel_derretido 0)
     (define d nivel_derretido)
     (define ancho_charco (dim (+ 24 (* d 2))))
     (define alto_charco  (dim (+ 6 d)))
     ((draw-solid-ellipse buffer)
      (make-posn (ent (- (+ px 22) (/ ancho_charco 2))) (ent (- (+ py 40) alto_charco)))
      ancho_charco alto_charco color_bola)
     (when (< d 8)
       (define h_bola (dim (- 20 (* d 2))))
       ((draw-solid-ellipse buffer)
        (make-posn (+ px 10) (ent (+ py 10 (* d 2)))) 25 h_bola color_bola))
     ((draw-solid-polygon buffer)
      (list (make-posn (+ px 13) (+ py 24 d))
            (make-posn (+ px 32) (+ py 21 d))
            (make-posn (+ px 21) (+ py 10 (* d 2))))
      (make-posn 0 0) c_cono)]

    [else
     (define balanceo (if caminando? (onda_suave 55 3) 0))
     (define rebote   (+ altura_extra (if caminando? (abs (onda_suave 55 3)) (onda_suave 160 2))))
     (define impulso_x (if (eq? accion_jugador 'patear)
                           (cond [(eq? dir 'left) -5] [(eq? dir 'right) 5] [else 0])
                           0))
     (define impulso_y (if (eq? accion_jugador 'patear)
                           (cond [(eq? dir 'up) -5] [(eq? dir 'down) 5] [else 0])
                           0))
     (define bx (+ px balanceo impulso_x))
     (define by (+ py impulso_y))

     ((draw-solid-polygon buffer)
      (list (make-posn (+ bx 11) (+ by 22))
            (make-posn (+ bx 34) (+ by 22))
            (make-posn (+ bx 22) (+ by 41)))
      (make-posn 0 0) c_cono)
     ((draw-line buffer) (make-posn (+ bx 15) (+ by 26)) (make-posn (+ bx 27) (+ by 31)) c_cono_oscuro)
     ((draw-line buffer) (make-posn (+ bx 29) (+ by 26)) (make-posn (+ bx 18) (+ by 32)) c_cono_oscuro)

     ((draw-solid-ellipse buffer) (make-posn (+ bx 7)  (ent (- (+ by 15) rebote))) 12 10 color_bola)
     ((draw-solid-ellipse buffer) (make-posn (+ bx 16) (ent (- (+ by 16) rebote))) 13 10 color_bola)
     ((draw-solid-ellipse buffer) (make-posn (+ bx 26) (ent (- (+ by 15) rebote))) 12 10 color_bola)
     ((draw-solid-ellipse buffer) (make-posn (+ bx 9)  (ent (- (+ by 6)  rebote))) 27 20 color_bola)
     ((draw-solid-ellipse buffer) (make-posn (+ bx 17) (ent (- (+ by 2)  rebote))) 11 8  color_bola)
;colores personaje
     (define dx (cond [(eq? dir 'left) -4] [(eq? dir 'right) 4] [else 0]))
     (define dy (cond [(eq? dir 'up) -2] [(eq? dir 'down) 2] [else 0]))
     ((draw-solid-ellipse buffer) (make-posn (+ bx 14 dx) (ent (- (+ by 12 dy) rebote))) 6 7 "white")
     ((draw-solid-ellipse buffer) (make-posn (+ bx 24 dx) (ent (- (+ by 12 dy) rebote))) 6 7 "white")
     ((draw-solid-ellipse buffer) (make-posn (+ bx 16 dx) (ent (- (+ by 14 dy) rebote))) 3 4 "black")
     ((draw-solid-ellipse buffer) (make-posn (+ bx 26 dx) (ent (- (+ by 14 dy) rebote))) 3 4 "black")

     (when (eq? accion_jugador 'soplar)
       ((draw-solid-ellipse buffer) (make-posn (+ bx 19 dx) (ent (- (+ by 19 dy) rebote))) 7 7 "deeppink")
       (cond
         [(eq? dir 'right)
          ((draw-solid-polygon buffer)
           (list (make-posn (+ bx 32) (+ by 18)) (make-posn (+ bx 62) (+ by 8)) (make-posn (+ bx 62) (+ by 32)))
           (make-posn 0 0) c_soplo)]
         [(eq? dir 'left)
          ((draw-solid-polygon buffer)
           (list (make-posn (+ bx 12) (+ by 18)) (make-posn (- bx 18) (+ by 8)) (make-posn (- bx 18) (+ by 32)))
           (make-posn 0 0) c_soplo)]
         [(eq? dir 'down)
          ((draw-solid-polygon buffer)
           (list (make-posn (+ bx 22) (+ by 24)) (make-posn (+ bx 10) (+ by 56)) (make-posn (+ bx 34) (+ by 56)))
           (make-posn 0 0) c_soplo)]
         [(eq? dir 'up)
          ((draw-solid-polygon buffer)
           (list (make-posn (+ bx 22) (+ by 10)) (make-posn (+ bx 10) (- by 22)) (make-posn (+ bx 34) (- by 22)))
           (make-posn 0 0) c_soplo)]))]))

; Dibuja el sprite visual de un enemigo en (px, py) (usado en partida y menú)
(define (dibujar_icono_enemigo px py dir tipo sombra?)
  (define paso (abs (onda_suave 110 3)))
  (when sombra?
    ((draw-solid-ellipse buffer) (make-posn (+ px 9) (+ py 37)) 27 7 c_sombra))
  (cond
    [(eq? tipo 'toro)
     ((draw-solid-polygon buffer)
      (list (make-posn (+ px 6) (+ py 14)) (make-posn (+ px 13) (+ py 18)) (make-posn (+ px 10) (+ py 6)))
      (make-posn 0 0) "khaki")
     ((draw-solid-polygon buffer)
      (list (make-posn (+ px 39) (+ py 14)) (make-posn (+ px 32) (+ py 18)) (make-posn (+ px 35) (+ py 6)))
      (make-posn 0 0) "khaki")
     ((draw-solid-ellipse buffer) (make-posn (+ px 7) (ent (- (+ py 11) paso))) 31 28 "firebrick");color enemigo
     ((draw-solid-ellipse buffer) (make-posn (+ px 13) (ent (- (+ py 23) paso))) 19 11 "salmon")
     ((draw-solid-ellipse buffer) (make-posn (+ px 13) (ent (- (+ py 15) paso))) 6 6 "yellow")
     ((draw-solid-ellipse buffer) (make-posn (+ px 26) (ent (- (+ py 15) paso))) 6 6 "yellow")]
    [else
     ((draw-solid-ellipse buffer) (make-posn (+ px 8) (ent (- (+ py 9) paso))) 29 30 "mediumseagreen")
     ((draw-solid-ellipse buffer) (make-posn (+ px 13) (ent (- (+ py 15) paso))) 7 7 "white")
     ((draw-solid-ellipse buffer) (make-posn (+ px 25) (ent (- (+ py 15) paso))) 7 7 "white")
     (define ox (cond [(eq? dir 'left) -2] [(eq? dir 'right) 2] [else 0]))
     ((draw-solid-ellipse buffer) (make-posn (+ px 15 ox) (ent (- (+ py 17) paso))) 3 3 "black")
     ((draw-solid-ellipse buffer) (make-posn (+ px 27 ox) (ent (- (+ py 17) paso))) 3 3 "black")
     ((draw-solid-ellipse buffer) (make-posn (+ px 17) (ent (- (+ py 27) paso))) 11 (dim (+ 2 paso)) "darkgreen")]))

(define (dibujar_enemigo e)
  (dibujar_icono_enemigo (vector-ref e 2) (vector-ref e 3)
                         (vector-ref e 4) (vector-ref e 6) #t))

(define (dibujar_efectos)
  (for-each
   (lambda (p)
     (define s (dim (vector-ref p 6)))
     ((draw-solid-rectangle buffer)
      (make-posn (ent (vector-ref p 0)) (ent (vector-ref p 1))) s s (vector-ref p 5)))
   particulas)
  (for-each
   (lambda (t)
     ((draw-string buffer)
      (make-posn (ent (vector-ref t 0)) (ent (vector-ref t 1))) (vector-ref t 3) "gold"))
   textos_flotantes))

; Prepara la escena completa en el pixmap buffer sin volcar aún a la ventana
(define (dibujar_escena_con_offset altura_jugador)
  (define flotar (onda_suave 170 3))
  (define (dibujar_matriz f c)
    (cond
      [(>= f FILAS) (void)]
      [(>= c COLUMNAS) (dibujar_matriz (+ f 1) 0)]
      [else
       (define px (* c TAM))
       (define py (* f TAM))
       (define celda (obtener_celda c f))
       ((draw-solid-rectangle buffer) (make-posn px py) TAM TAM
                                      (if (even? (+ f c)) c_nieve1 c_nieve2))
       (cond
         [(= celda 1)
          ((draw-solid-rectangle buffer) (make-posn px py) TAM TAM c_muro_base)
          ((draw-solid-rectangle buffer) (make-posn (+ px 3) (+ py 3)) (- TAM 6) (- TAM 10) c_muro_tope)]
         [(= celda 2)
          (dibujar_hielo_base px py 3 #f)]
         [(= celda 3)
          (dibujar_fruta_detallada px py flotar #f)]
         [(= celda 4)
          (dibujar_hielo_base px py 3 #f)
          (dibujar_fruta_detallada px py 0 #t)
          (dibujar_hielo_frente px py)])
       (dibujar_matriz f (+ c 1))]))

  (dibujar_matriz 0 0)
  (for-each dibujar_enemigo enemigos)
  (dibujar_helado (vector-ref jugador 2) (vector-ref jugador 3)
                  (vector-ref jugador 4) sabor_elegido
                  (> (vector-ref jugador 5) 0) altura_jugador)
  (dibujar_efectos)
;colores fondo
  ; Barra inferior (HUD)
  (define y_hud (* FILAS TAM))
  (define restante (max 0 (- tiempo_nivel (- (current-seconds) tiempo_inicial))))
  ((draw-solid-rectangle buffer) (make-posn 0 y_hud) ANCHO 65 c_hud)
  ((draw-string buffer) (make-posn 15 (+ y_hud 24))
                        (format "NIVEL ~a/3  (Oleada ~a/2)" nivel_actual oleada_actual) "cyan")
  ((draw-string buffer) (make-posn 215 (+ y_hud 24))
                        (format "FRUTAS: ~a" (contar_frutas)) "yellow")
  ((draw-string buffer) (make-posn 330 (+ y_hud 24))
                        (format "PUNTOS: ~a" puntaje) "lightgreen")
  ((draw-string buffer) (make-posn 465 (+ y_hud 24))
                        (format "TIEMPO: ~as" restante)
                        (if (<= restante 15) "tomato" "white"))
  ((draw-string buffer) (make-posn 15 (+ y_hud 48))
                        "Flechas: Mover  |  Espacio: Hielo  |  R: Reiniciar Nivel  |  M: Menú" "lightgray"))

(define (dibujar_escena)
  (dibujar_escena_con_offset 0)
  (copy-viewport buffer ventana))

(define (animar_aparicion!)
  (emitir_chispas_frio! (vector-ref jugador 0) (vector-ref jugador 1) "cyan")
  (for-each (lambda (altura)
              (actualizar_efectos!)
              (dibujar_escena_con_offset altura)
              (copy-viewport buffer ventana)
              (sleep 0.035))
            '(45 32 20 10 3 0)))

(define (animar_derretirse!)
  (for-each (lambda (paso)
              (set! nivel_derretido paso)
              (dibujar_escena)
              (sleep 0.055))
            '(1 2 3 4 5 6 7 8 9 10)))

; ==========================================================================
; 5. MENÚ DE SABORES Y MENÚ DE SELECCIÓN DE LOS 3 NIVELES
; ==========================================================================
(define (menu_seleccion_sabor)
  (set! estado_juego 'jugando)
  (set! nivel_derretido 0)
  (set! accion_jugador 'normal)

  (define (dibujar_tarjeta x nombre color_borde sabor)
    ((draw-solid-rectangle buffer) (make-posn x 185) 135 180 c_muro_base)
    ((draw-rectangle buffer) (make-posn x 185) 135 180 color_borde)
    (dibujar_helado (+ x 45) 225 'down sabor #f 0)
    ((draw-string buffer) (make-posn (+ x 35) 330) nombre "white"))

  (define (bucle_sabor)
    ((draw-solid-rectangle buffer) (make-posn 0 0) ANCHO ALTO c_hud)
    ((draw-rectangle buffer) (make-posn 20 20) (- ANCHO 40) (- ALTO 40) "cyan")
    ((draw-string buffer) (make-posn 215 85)  "B A D   I C E   C R E A M" "cyan")
    ((draw-string buffer) (make-posn 165 130) "PASO 1: Elige tu sabor de helado" "white")

    (dibujar_tarjeta 65  "VAINILLA"  "ivory"      'vainilla)
    (dibujar_tarjeta 225 "FRESA"     "hotpink"    'fresa)
    (dibujar_tarjeta 385 "CHOCOLATE" "sandybrown" 'chocolate)

    ((draw-string buffer) (make-posn 155 425)
                          "Haz CLIC en una tarjeta o pulsa 1, 2 o 3" "lightgray")
    (copy-viewport buffer ventana)

    (define clic (ready-mouse-click ventana))
    (define tecla (ready-key-press ventana))
    (cond
      [clic
       (define cx (posn-x (mouse-click-posn clic)))
       (define cy (posn-y (mouse-click-posn clic)))
       (cond
         [(and (>= cy 185) (<= cy 365) (>= cx 65)  (<= cx 200)) (set! sabor_elegido 'vainilla)]
         [(and (>= cy 185) (<= cy 365) (>= cx 225) (<= cx 360)) (set! sabor_elegido 'fresa)]
         [(and (>= cy 185) (<= cy 365) (>= cx 385) (<= cx 520)) (set! sabor_elegido 'chocolate)]
         [else (sleep 0.04) (bucle_sabor)])]
      [tecla
       (define k (key-value tecla))
       (cond
         [(eq? k #\1) (set! sabor_elegido 'vainilla)]
         [(eq? k #\2) (set! sabor_elegido 'fresa)]
         [(eq? k #\3) (set! sabor_elegido 'chocolate)]
         [else (sleep 0.04) (bucle_sabor)])]
      [else
       (sleep 0.04)
       (bucle_sabor)]))

  (bucle_sabor))

(define (menu_seleccion_nivel)
  (define flotar (onda_suave 170 3))

  (define (dibujar_tarjeta_nivel x num titulo dificultad color_borde tipo_fruta tipo_enemigo congelada?)
    (define completado? (vector-ref niveles_completados (- num 1)))
    ((draw-solid-rectangle buffer) (make-posn x 175) 135 215 c_muro_base)
    ((draw-rectangle buffer) (make-posn x 175) 135 215 (if completado? "gold" color_borde))

    ((draw-string buffer) (make-posn (+ x 38) 202) titulo "white")
    ((draw-string buffer) (make-posn (+ x 42) 222) dificultad color_borde)

    (cond
      [congelada?
       (dibujar_hielo_base (+ x 20) 245 3 #f)
       (dibujar_icono_fruta (+ x 20) 245 tipo_fruta c_hielo_cuerpo 0 #f)
       (dibujar_hielo_frente (+ x 20) 245)]
      [else
       (dibujar_icono_fruta (+ x 20) 245 tipo_fruta c_muro_base flotar #f)])
    (dibujar_icono_enemigo (+ x 72) 245 'left tipo_enemigo #f)

    (if completado?
        ((draw-string buffer) (make-posn (+ x 18) 365) "★ COMPLETADO" "gold")
        ((draw-string buffer) (make-posn (+ x 32) 365) "2 Oleadas" "lightgray")))

  (define (bucle_nivel)
    (set! flotar (onda_suave 170 3))
    ((draw-solid-rectangle buffer) (make-posn 0 0) ANCHO ALTO c_hud)
    ((draw-rectangle buffer) (make-posn 20 20) (- ANCHO 40) (- ALTO 40) "cyan")

    (dibujar_helado 48 42 'down sabor_elegido #f 0)
    ((draw-string buffer) (make-posn 165 75)  "SELECCIONA EL NIVEL DE JUEGO" "cyan")
    ((draw-string buffer) (make-posn 165 105) "Haz CLIC en un nivel o pulsa 1, 2 o 3" "white")

    (dibujar_tarjeta_nivel 65  1 "NIVEL 1" "Fácil"   "lightgreen" 'platano 'troll #f)
    (dibujar_tarjeta_nivel 225 2 "NIVEL 2" "Medio"   "gold"       'sandia  'toro  #f)
    (dibujar_tarjeta_nivel 385 3 "NIVEL 3" "Difícil" "tomato"     'naranja 'toro  #t)

    ((draw-solid-rectangle buffer) (make-posn 185 430) 215 36 c_muro_tope)
    ((draw-rectangle buffer) (make-posn 185 430) 215 36 "cyan")
    ((draw-string buffer) (make-posn 225 453) "<- Cambiar Sabor" "white")

    (copy-viewport buffer ventana)

    (define clic (ready-mouse-click ventana))
    (define tecla (ready-key-press ventana))
    (cond
      [clic
       (define cx (posn-x (mouse-click-posn clic)))
       (define cy (posn-y (mouse-click-posn clic)))
       (cond
         [(and (>= cy 175) (<= cy 390) (>= cx 65)  (<= cx 200)) (set! nivel_elegido 1)]
         [(and (>= cy 175) (<= cy 390) (>= cx 225) (<= cx 360)) (set! nivel_elegido 2)]
         [(and (>= cy 175) (<= cy 390) (>= cx 385) (<= cx 520)) (set! nivel_elegido 3)]
         [(and (>= cy 430) (<= cy 466) (>= cx 185) (<= cx 400))
          (menu_seleccion_sabor)
          (bucle_nivel)]
         [else (sleep 0.04) (bucle_nivel)])]
      [tecla
       (define k (key-value tecla))
       (cond
         [(eq? k #\1) (set! nivel_elegido 1)]
         [(eq? k #\2) (set! nivel_elegido 2)]
         [(eq? k #\3) (set! nivel_elegido 3)]
         [else (sleep 0.04) (bucle_nivel)])]
      [else
       (sleep 0.04)
       (bucle_nivel)]))

  (bucle_nivel))

(define (iniciar_menus!)
  (menu_seleccion_sabor)
  (menu_seleccion_nivel))

; ==========================================================================
; 6. MOVIMIENTO SUAVE, INTERACCIÓN CON HIELO Y COMPORTAMIENTO DE ENEMIGOS
; ==========================================================================
(define (hay_enemigo_en_celda? gx gy)
  (ormap (lambda (e)
           (define ex (vector-ref e 0))
           (define ey (vector-ref e 1))
           (define px_celda (quotient (+ (vector-ref e 2) 22) TAM))
           (define py_celda (quotient (+ (vector-ref e 3) 22) TAM))
           (or (and (= ex gx) (= ey gy))
               (and (= px_celda gx) (= py_celda gy))))
         enemigos))

(define (iniciar_movimiento_jugador! dir)
  (when (= (vector-ref jugador 5) 0)
    (vector-set! jugador 4 dir)
    (define dx (cond [(eq? dir 'left) -1] [(eq? dir 'right) 1] [else 0]))
    (define dy (cond [(eq? dir 'up) -1]   [(eq? dir 'down) 1]  [else 0]))
    (define nx (+ (vector-ref jugador 0) dx))
    (define ny (+ (vector-ref jugador 1) dy))
    (define destino (obtener_celda nx ny))
    (when (or (= destino 0) (= destino 3))
      (emitir_pisada_nieve! (vector-ref jugador 2) (vector-ref jugador 3))
      (vector-set! jugador 0 nx)
      (vector-set! jugador 1 ny)
      (vector-set! jugador 5 5))))

(define (actualizar_paso_jugador!)
  (define pasos (vector-ref jugador 5))
  (when (> pasos 0)
    (define dir (vector-ref jugador 4))
    (define dx (cond [(eq? dir 'left) -9] [(eq? dir 'right) 9] [else 0]))
    (define dy (cond [(eq? dir 'up) -9]   [(eq? dir 'down) 9]  [else 0]))
    (vector-set! jugador 2 (+ (vector-ref jugador 2) dx))
    (vector-set! jugador 3 (+ (vector-ref jugador 3) dy))
    (vector-set! jugador 5 (- pasos 1))
    (when (= (- pasos 1) 0)
      (define gx (vector-ref jugador 0))
      (define gy (vector-ref jugador 1))
      (when (= (obtener_celda gx gy) 3)
        (cambiar_celda! gx gy 0)
        (set! puntaje (+ puntaje 100))
        (emitir_chispas_frio! gx gy "gold")
        (agregar_texto_flotante! gx gy "+100")))))

(define (lanzar_hielo!)
  (when (> (vector-ref jugador 5) 0)
    (vector-set! jugador 2 (* (vector-ref jugador 0) TAM))
    (vector-set! jugador 3 (* (vector-ref jugador 1) TAM))
    (vector-set! jugador 5 0))

  (define dir (vector-ref jugador 4))
  (define dx (cond [(eq? dir 'left) -1] [(eq? dir 'right) 1] [else 0]))
  (define dy (cond [(eq? dir 'up) -1]   [(eq? dir 'down) 1]  [else 0]))
  (define fx (+ (vector-ref jugador 0) dx))
  (define fy (+ (vector-ref jugador 1) dy))
  (define frente (obtener_celda fx fy))

  (cond
    [(or (= frente 2) (= frente 4))
     (set! accion_jugador 'patear)
     (set! timer_accion 5)
     (define (romper cx cy)
       (define c (obtener_celda cx cy))
       (when (or (= c 2) (= c 4))
         (emitir_fragmentos_hielo! cx cy)
         (actualizar_efectos!)
         (dibujar_escena_con_offset 0)
         (dibujar_hielo_base (* cx TAM) (* cy TAM) 2 #t)
         (copy-viewport buffer ventana)
         (sleep 0.022)
         (cambiar_celda! cx cy (if (= c 4) 3 0))
         (dibujar_escena)
         (romper (+ cx dx) (+ cy dy))))
     (romper fx fy)]

    [(and (or (= frente 0) (= frente 3)) (not (hay_enemigo_en_celda? fx fy)))
     (set! accion_jugador 'soplar)
     (set! timer_accion 6)
     (define (congelar cx cy)
       (define c (obtener_celda cx cy))
       (when (and (or (= c 0) (= c 3)) (not (hay_enemigo_en_celda? cx cy)))
         (define px (* cx TAM))
         (define py (* cy TAM))
         (dibujar_escena_con_offset 0)
         (dibujar_hielo_base px py 1 #t)
         (copy-viewport buffer ventana)
         (sleep 0.015)
         (cambiar_celda! cx cy (if (= c 3) 4 2))
         (emitir_chispas_frio! cx cy c_hielo_luz)
         (actualizar_efectos!)
         (dibujar_escena)
         (sleep 0.015)
         (congelar (+ cx dx) (+ cy dy))))
     (congelar fx fy)]

    [else
     (set! accion_jugador 'soplar)
     (set! timer_accion 5)]))

(define (actualizar_enemigos! tick)
  (for-each
   (lambda (e)
     (define pasos (vector-ref e 5))
     (cond
       [(> pasos 0)
        (define dir (vector-ref e 4))
        (define dx (cond [(eq? dir 'left) -9] [(eq? dir 'right) 9] [else 0]))
        (define dy (cond [(eq? dir 'up) -9]   [(eq? dir 'down) 9]  [else 0]))
        (vector-set! e 2 (+ (vector-ref e 2) dx))
        (vector-set! e 3 (+ (vector-ref e 3) dy))
        (vector-set! e 5 (- pasos 1))]
       [(= (modulo tick (vector-ref e 7)) 0)
        (define dir (vector-ref e 4))
        (define tipo (vector-ref e 6))
        (define dx (cond [(eq? dir 'left) -1] [(eq? dir 'right) 1] [else 0]))
        (define dy (cond [(eq? dir 'up) -1]   [(eq? dir 'down) 1]  [else 0]))
        (define nx (+ (vector-ref e 0) dx))
        (define ny (+ (vector-ref e 1) dy))
        (define celda_frente (obtener_celda nx ny))
        (cond
          [(or (= celda_frente 0) (= celda_frente 3))
           (vector-set! e 0 nx)
           (vector-set! e 1 ny)
           (vector-set! e 5 5)]
          [(and (eq? tipo 'toro) (or (= celda_frente 2) (= celda_frente 4)))
           (emitir_fragmentos_hielo! nx ny)
           (cambiar_celda! nx ny (if (= celda_frente 4) 3 0))]
          [else
           (let ([dirs (list 'up 'down 'left 'right)])
             (vector-set! e 4 (list-ref dirs (random 4))))])]))
   enemigos))

(define (colision_jugador_enemigo?)
  (define jx (vector-ref jugador 2))
  (define jy (vector-ref jugador 3))
  (ormap (lambda (e)
           (and (< (abs (- jx (vector-ref e 2))) 26)
                (< (abs (- jy (vector-ref e 3))) 26)))
         enemigos))

(define (leer_teclado!)
  (define tecla (ready-key-press ventana))
  (when tecla
    (define k (key-value tecla))
    (cond
      [(and (eq? estado_juego 'jugando) (eq? k 'up))    (iniciar_movimiento_jugador! 'up)]
      [(and (eq? estado_juego 'jugando) (eq? k 'down))  (iniciar_movimiento_jugador! 'down)]
      [(and (eq? estado_juego 'jugando) (eq? k 'left))  (iniciar_movimiento_jugador! 'left)]
      [(and (eq? estado_juego 'jugando) (eq? k 'right)) (iniciar_movimiento_jugador! 'right)]
      [(and (eq? estado_juego 'jugando) (eq? k #\space)) (lanzar_hielo!)]
      ; Tecla R: Reinicia SOLO el nivel actual
      [(or (eq? k #\r) (eq? k #\R))
       (cond
         [(eq? estado_juego 'ganaste)
          (set! puntaje 0)
          (cargar_nivel 1 #t)
          (animar_aparicion!)]
         [else
          (cargar_nivel nivel_actual #f)
          (animar_aparicion!)])]
      ; Tecla M: Vuelve al menú de sabores y selección de los 3 niveles
      [(or (eq? k #\m) (eq? k #\M))
       (set! puntaje 0)
       (iniciar_menus!)
       (cargar_nivel nivel_elegido #t)
       (animar_aparicion!)])
    (leer_teclado!)))

; Dibuja el cartel encima de la escena en buffer y copia a ventana una sola vez (sin parpadeo)
(define (mostrar_banner titulo subtitulo color pausa)
  (dibujar_escena_con_offset 0)
  ((draw-solid-rectangle buffer) (make-posn 65 185) (- ANCHO 130) 120 "black")
  ((draw-rectangle buffer) (make-posn 65 185) (- ANCHO 130) 120 color)
  ((draw-string buffer) (make-posn 170 230) titulo color)
  ((draw-string buffer) (make-posn 120 270) subtitulo "white")
  (copy-viewport buffer ventana)
  (sleep pausa))

; ==========================================================================
; 7. BUCLE PRINCIPAL DEL JUEGO
; ==========================================================================
(define (juego tick)
  (leer_teclado!)

  (cond
    [(eq? estado_juego 'perdiste)
     (mostrar_banner (format "¡TE ATRAPARON EN NIVEL ~a!" nivel_actual)
                     "R: Reintentar nivel  |  M: Menú de niveles" "tomato" 0.05)
     (juego (+ tick 1))]

    [(eq? estado_juego 'ganaste)
     (mostrar_banner "¡VICTORIA TOTAL!"
                     (format "Puntaje: ~a  |  M: Menú de niveles" puntaje)
                     "gold" 0.05)
     (juego (+ tick 1))]

    [else
     (actualizar_paso_jugador!)
     (actualizar_enemigos! tick)
     (actualizar_efectos!)
     (define restante (- tiempo_nivel (- (current-seconds) tiempo_inicial)))

     (cond
       [(or (colision_jugador_enemigo?) (<= restante 0))
        (set! estado_juego 'perdiste)
        (animar_derretirse!)
        (juego (+ tick 1))]

       [(= (contar_frutas) 0)
        (cond
          [(= oleada_actual 1)
           (activar_segunda_oleada!)
           (mostrar_banner (format "NIVEL ~a - OLEADA FINAL" nivel_actual)
                           "¡Nuevas frutas aparecieron!" "gold" 1.0)
           (juego (+ tick 1))]
          [(< nivel_actual 3)
           (marcar_nivel_completado! nivel_actual)
           (set! puntaje (+ puntaje (* restante 10)))
           (mostrar_banner (format "¡NIVEL ~a SUPERADO!" nivel_actual)
                           "Cargando siguiente nivel..." "lightgreen" 1.4)
           (cargar_nivel (+ nivel_actual 1) #t)
           (animar_aparicion!)
           (juego 0)]
          [else
           (marcar_nivel_completado! nivel_actual)
           (set! estado_juego 'ganaste)
           (juego (+ tick 1))])]

       [else
        (dibujar_escena)
        (sleep 0.035)
        (juego (+ tick 1))])]))

; Arranque del programa con menú de sabor + menú de niveles
(iniciar_menus!)
(cargar_nivel nivel_elegido #t)
(animar_aparicion!)
(mostrar_banner (format "NIVEL ~a - OLEADA 1" nivel_elegido)
                "¡Recoge todas las frutas!" "cyan" 1.0)
(juego 0)
