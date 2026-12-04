; Gato culebra: puzzle de cuadrícula (gato que crece y se encoge, con gravedad)


;; Reglas
;;  - La cabeza avanza una casilla; el cuerpo la sigue. No puedes entrar en tu propio cuerpo.
;;  - Pescado azul: el gato crece. Ratón gris: el gato se encoge.
;;  - Gravedad: si NINGÚN segmento tiene algo sólido debajo (o un objeto), todo el gato cae.
;;  - Caer al vacío o tocar pinchos: pierdes y se deshace el último movimiento.
;;  - La puerta se abre al recoger todos los objetos; llega a ella con la cabeza.

(require racket/base racket/list racket/set racket/math 2htdp/universe 2htdp/image)

;; ---------- Constantes ----------
(define ANCHO 960)
(define ALTO 540)
(define CELDA 60)
(define OX 60)
(define OY 30)
(define TICKS-MOVER 7)
(define TICKS-CAIDA 4)
(define TICKS-MUERTE 27)
(define TICKS-TRANSICION 16)

(define TRANSPARENTE (color 0 0 0 0))
(define CIELO (color 150 205 235))
(define TIERRA (color 120 80 50))
(define PASTO (color 70 160 70))
(define NEGRO-C (color 28 28 36))
(define GRIS-C (color 70 70 88))
(define OJO (color 190 235 90))
(define DORADO (color 250 200 60))
(define AZUL-MARINO (color 28 40 75))
(define VERDE-O (color 30 78 56))
(define VERDE-S (color 44 100 70))
(define VERDE-M (color 70 140 92))
(define AMARILLO (color 250 215 90))
(define CREMA (color 246 240 222))

;; ---------- Niveles ----------
;; # sólido | ^ pinchos | E puerta | G pescado (crece) | S ratón (encoge)
;; 0 = cabeza, 1, 2, ... = cuerpo en orden
;; Todos los niveles tienen solución (comprobado con un solucionador por búsqueda exhaustiva).
(struct punto (x y) #:transparent)
(struct nivel (ancho alto solidos pinchos salida inicio objetos))
(struct defnivel (titulo filas))

(define NIVELES
  (list
   ;; Nivel 1 (óptimo: 9 movimientos)
   (defnivel "Cruza el hueco"
          (list ".............." ".............." ".............." ".............."
                ".............." ".............." "210.G......E.." "#####^^^######"))
   ;; Nivel 2 (óptimo: 29 movimientos)
   (defnivel "Pincho y muro"
          (list ".............." ".............." ".............." ".............."
                ".............." "......G#...GE." "210..S.#G..###" "######^#######"))
   ;; Nivel 3 (óptimo: 33 movimientos)
   (defnivel "Sube y baja"
          (list ".............." ".............." ".............." ".............."
                ".....#.....E.." "...SG#....####" "210..#.G.G####" "########^^####"))
   ;; Nivel 4 (óptimo: 40 movimientos)
   (defnivel "Gato largo"
          (list ".............." ".............." ".............." ".....#........"
                ".....#........" ".....#....GE.." "3210S#G...####" "#########^^###"))))

(define (leer-nivel filas)
  (define alto (length filas))
  (define ancho (string-length (first filas)))
  (define celdas
    (for*/list ([y (in-range alto)] [x (in-range ancho)])
      (cons (string-ref (list-ref filas y) x) (punto x y))))
  (define (celdas-de ch) (for/list ([c celdas] #:when (char=? (car c) ch)) (cdr c)))
  (define digitos
    (sort (filter (λ (c) (char-numeric? (car c))) celdas)
          < #:key (λ (c) (char->integer (car c)))))
  (nivel ancho alto
         (list->set (celdas-de #\#))
         (list->set (celdas-de #\^))
         (first (celdas-de #\E))
         (map cdr digitos)
         (append (for/list ([p (celdas-de #\G)]) (cons p 'crecer))
                 (for/list ([p (celdas-de #\S)]) (cons p 'encoger)))))

;; ---------- Utilidades ----------
(define (interpolar a b t) (+ a (* t (- b a))))
(define (suavizar p) (- 1 (sqr (- 1 p))))
(define (celda-px x) (+ OX (* CELDA (+ x 0.5))))
(define (celda-py y) (+ OY (* CELDA (+ y 0.5))))

;; ---------- Sprites (dibujados por código) ----------
(define (vacio) (rectangle CELDA CELDA "solid" TRANSPARENTE))
(define (en img x y escena) (place-image img (* CELDA x) (* CELDA y) escena))

(define img-cabeza
  (let* ([c CELDA] [s (vacio)]
         [s (en (triangle (* c 0.34) "solid" NEGRO-C) 0.22 0.2 s)]
         [s (en (triangle (* c 0.34) "solid" NEGRO-C) 0.78 0.2 s)]
         [s (en (triangle (* c 0.16) "solid" (color 200 120 140)) 0.22 0.23 s)]
         [s (en (triangle (* c 0.16) "solid" (color 200 120 140)) 0.78 0.23 s)]
         [s (en (circle (* c 0.42) "solid" NEGRO-C) 0.5 0.56 s)]
         [s (en (ellipse (* c 0.17) (* c 0.2) "solid" OJO) 0.34 0.5 s)]
         [s (en (ellipse (* c 0.17) (* c 0.2) "solid" OJO) 0.66 0.5 s)]
         [s (en (ellipse (* c 0.05) (* c 0.18) "solid" "black") 0.34 0.5 s)]
         [s (en (ellipse (* c 0.05) (* c 0.18) "solid" "black") 0.66 0.5 s)]
         [s (en (triangle (* c 0.12) "solid" (color 200 120 140)) 0.5 0.66 s)]
         [s (en (line (* c -0.25) (* c 0.05) (color 210 210 220)) 0.2 0.72 s)]
         [s (en (line (* c 0.25) (* c 0.05) (color 210 210 220)) 0.8 0.72 s)])
    s))

(define img-cuerpo
  (let* ([c CELDA] [s (vacio)]
         [s (en (rectangle (- c 4) (- c 4) "solid" NEGRO-C) 0.5 0.5 s)]
         [s (en (rectangle (* c 0.28) (- c 4) "solid" GRIS-C) 0.5 0.5 s)])
    s))

(define img-cola
  (let* ([c CELDA] [s (vacio)]
         [s (en (ellipse (* c 0.8) (* c 0.6) "solid" NEGRO-C) 0.5 0.5 s)]
         [s (en (circle (* c 0.14) "solid" GRIS-C) 0.5 0.5 s)])
    s))

(define img-pescado
  (let* ([c CELDA] [s (vacio)]
         [s (en (ellipse (* c 0.6) (* c 0.4) "solid" "deep sky blue") 0.4 0.5 s)]
         [s (en (rotate 90 (triangle (* c 0.36) "solid" "deep sky blue")) 0.8 0.5 s)]
         [s (en (circle 2 "solid" "black") 0.26 0.45 s)])
    s))

(define img-raton
  (let* ([c CELDA] [s (vacio)]
         [s (en (line (* c 0.3) (* c -0.2) (pen "gray" 3 "solid" "round" "round")) 0.85 0.55 s)]
         [s (en (circle (* c 0.1) "solid" "gray") 0.3 0.3 s)]
         [s (en (circle (* c 0.1) "solid" "gray") 0.5 0.3 s)]
         [s (en (ellipse (* c 0.6) (* c 0.42) "solid" "gray") 0.5 0.55 s)]
         [s (en (circle 2 "solid" "black") 0.3 0.5 s)]
         [s (en (circle 2 "solid" "pink") 0.22 0.58 s)])
    s))

(define img-tierra (rectangle CELDA CELDA "solid" TIERRA))
(define img-pasto
  (overlay/align "middle" "top" (rectangle CELDA 10 "solid" PASTO) (rectangle CELDA CELDA "solid" TIERRA)))

(define img-pinchos
  (let* ([t (triangle (/ CELDA 2) "solid" "dim gray")])
    (overlay/align "middle" "bottom" (beside t t) (vacio))))

(define img-salida-cerrada
  (overlay (circle (* CELDA 0.14) "solid" "gray")
           (circle (* CELDA 0.36) "outline" (pen "gray" 5 "solid" "round" "round"))
           (vacio)))
(define img-salida-abierta
  (overlay (circle (* CELDA 0.2) "solid" "gold")
           (circle (* CELDA 0.36) "outline" (pen "orange" 6 "solid" "round" "round"))
           (vacio)))

;; rectángulo redondeado
(define (rect-redondeado ancho alto r col)
  (let* ([s (rectangle ancho alto "solid" TRANSPARENTE)]
         [s (place-image (rectangle (- ancho (* 2 r)) alto "solid" col) (/ ancho 2) (/ alto 2) s)]
         [s (place-image (rectangle ancho (- alto (* 2 r)) "solid" col) (/ ancho 2) (/ alto 2) s)]
         [c (circle r "solid" col)]
         [s (place-image c r r s)]
         [s (place-image c (- ancho r) r s)]
         [s (place-image c r (- alto r) s)]
         [s (place-image c (- ancho r) (- alto r) s)])
    s))

(define (texto-negrita cad tam col)
  (text/font cad tam col #f 'swiss 'normal 'bold #f))

;; ---------- Fondo con huellas que se desplazan ----------
(define (huella col)
  (let* ([s (rectangle 80 80 "solid" TRANSPARENTE)]
         [s (place-image (ellipse 44 34 "solid" col) 40 54 s)]
         [s (place-image (circle 8 "solid" col) 14 30 s)]
         [s (place-image (circle 9 "solid" col) 30 18 s)]
         [s (place-image (circle 9 "solid" col) 50 18 s)]
         [s (place-image (circle 8 "solid" col) 66 30 s)])
    s))

(define PATRON
  (freeze
   (for*/fold ([sc (rectangle 1360 1020 "solid" TRANSPARENTE)]) ([i 8] [j 6])
     (let ([x (+ 40 (* i 170))] [y (+ 40 (* j 170))])
       (place-image (huella VERDE-M) (- x 15) (- y 15)
                    (place-image (huella VERDE-S) x y sc))))))

(define FONDO-BASE (rectangle ANCHO ALTO "solid" VERDE-O))

(define (fondo-animado t)
  (define ox (modulo (exact-floor (* t 1.67)) 170))
  (define oy (modulo (exact-floor (* t 1.0)) 170))
  (place-image/align PATRON (- ox) (- oy) "left" "top" FONDO-BASE))

;; ---------- Selector: miniaturas ----------
;; 2 columnas: con 4 niveles queda una cuadrícula 2x2 centrada
(define COLUMNAS 2)
(define TW 220)
(define TH 150)
(define TGAP 40)
(define TX0 (/ (- ANCHO (+ (* COLUMNAS TW) (* (sub1 COLUMNAS) TGAP))) 2))
(define TY0 130)

(define (ficha-izq i) (+ TX0 (* (remainder i COLUMNAS) (+ TW TGAP))))
(define (ficha-arriba i) (+ TY0 (* (quotient i COLUMNAS) (+ TH TGAP))))
(define (ficha-cx i) (+ (ficha-izq i) (/ TW 2)))
(define (ficha-cy i) (+ (ficha-arriba i) (/ TH 2)))

(define (vista-previa filas)
  (define cs 12)
  (define ancho (* cs (string-length (first filas))))
  (define alto (* cs (length filas)))
  (for*/fold ([sc (rectangle ancho alto "solid" CIELO)])
             ([y (in-range (length filas))] [x (in-range (string-length (first filas)))])
    (define c (string-ref (list-ref filas y) x))
    (define col
      (cond [(char=? c #\#) TIERRA]
            [(char=? c #\^) (color 90 90 90)]
            [(char=? c #\E) DORADO]
            [(char=? c #\G) (color 30 144 255)]
            [(char=? c #\S) (color 140 140 140)]
            [(char-numeric? c) NEGRO-C]
            [else #f]))
    (if col
        (place-image (rectangle (- cs 1) (- cs 1) "solid" col)
                     (+ (* x cs) (/ cs 2)) (+ (* y cs) (/ cs 2)) sc)
        sc)))

(define BASES-FICHA
  (for/list ([d NIVELES] [i (in-naturals)])
    (freeze
     (let* ([s (rect-redondeado TW TH 16 AZUL-MARINO)]
            [s (place-image (rect-redondeado (- TW 8) (- TH 8) 13 CREMA) (/ TW 2) (/ TH 2) s)]
            [s (place-image (vista-previa (defnivel-filas d)) (/ TW 2) 88 s)]
            [s (place-image (texto-negrita (number->string (add1 i)) 28 AZUL-MARINO) 26 24 s)])
       s))))

(define BASES-BLOQUEADAS
  (for/list ([d NIVELES] [i (in-naturals)])
    (freeze
     (let* ([s (rect-redondeado TW TH 16 AZUL-MARINO)]
            [s (place-image (rect-redondeado (- TW 8) (- TH 8) 13 (color 92 98 116)) (/ TW 2) (/ TH 2) s)]
            [s (place-image (texto-negrita (number->string (add1 i)) 28 (color 40 46 66)) 26 24 s)])
       s))))

(define IMG-CANDADO
  (above/align "middle"
               (circle 11 "outline" (pen (color 210 210 220) 5 "solid" "butt" "round"))
               (rectangle 40 30 "solid" (color 210 210 220))))

(define IMG-VISTO
  (let* ([s (circle 17 "solid" (color 60 170 90))]
         [p (pen "white" 5 "solid" "round" "round")]
         [s (add-line s 9 18 15 25 p)]
         [s (add-line s 15 25 26 10 p)])
    s))

;; ---------- Estado ----------
;; juego: movs = animaciones pendientes (vectores desde hasta ticks caída?), ap = ticks del actual
;;        despues = 'victoria o 'morir al terminar | muerto = ticks oculto tras morir | captura = estado a restaurar
(struct juego (idx niv estatico segs objetos historial movs ap despues muerto captura particulas choque))
(struct trn (modo p cx cy luego))
(struct estado (escena t sel escalas completados juego transicion particulas))

(define (crear-app)
  (estado 'titulo 0 0 (map (λ (d) 1.0) NIVELES) '() #f #f '()))

;; ---------- Lógica ----------
(define (objeto-en objetos p)
  (for/first ([i objetos] #:when (equal? (car i) p)) i))

(define (debajo p) (punto (punto-x p) (add1 (punto-y p))))

(define (apoyado? lv objetos segs)
  (for/or ([s segs])
    (or (set-member? (nivel-solidos lv) (debajo s))
        (and (objeto-en objetos (debajo s)) #t))))

(define (perdio? lv segs)
  (for/or ([s segs])
    (or (>= (punto-y s) (nivel-alto lv))
        (set-member? (nivel-pinchos lv) s))))

;; (values final caidas perdio?)  caidas = lista de posiciones sucesivas
(define (asentar* lv objetos segs)
  (let loop ([segs segs] [acc '()])
    (cond
      [(perdio? lv segs) (values segs (reverse acc) #t)]
      [(apoyado? lv objetos segs) (values segs (reverse acc) #f)]
      [else (let ([n (map debajo segs)]) (loop n (cons n acc)))])))

(define (construir-estatico lv)
  (define (poner img p sc) (place-image img (celda-px (punto-x p)) (celda-py (punto-y p)) sc))
  (define base
    (place-image/align (rectangle ANCHO 30 "solid" TIERRA) 0 (+ OY (* CELDA (nivel-alto lv))) "left" "top"
                       (rectangle ANCHO ALTO "solid" CIELO)))
  (define s1
    (for/fold ([sc base]) ([p (in-set (nivel-solidos lv))])
      (poner (if (set-member? (nivel-solidos lv) (punto (punto-x p) (sub1 (punto-y p)))) img-tierra img-pasto) p sc)))
  (freeze (for/fold ([sc s1]) ([p (in-set (nivel-pinchos lv))]) (poner img-pinchos p sc))))

(define (cargar-nivel idx)
  (define lv (leer-nivel (defnivel-filas (list-ref NIVELES idx))))
  (define inicio (nivel-inicio lv))
  (define-values (fin caidas perdido) (asentar* lv (nivel-objetos lv) inicio))
  (juego idx lv (construir-estatico lv) (if perdido inicio fin) (nivel-objetos lv)
        '() '() 0 #f 0 #f '() #f))

;; partículas: (vector x y vx vy vida color)
(define (explosion particulas px py n col)
  (append
   (for/list ([i (in-range n)])
     (let ([a (* 2 pi (/ i n))] [s (+ 1.5 (random 3))])
       (vector px py (* s (cos a)) (- (* s (sin a)) 1.5) (+ 14 (random 10)) col)))
   particulas))

(define (avanzar-particulas ps)
  (for/list ([p ps] #:when (> (vector-ref p 4) 1))
    (vector (+ (vector-ref p 0) (vector-ref p 2))
            (+ (vector-ref p 1) (vector-ref p 3))
            (vector-ref p 2) (+ (vector-ref p 3) 0.35)
            (sub1 (vector-ref p 4)) (vector-ref p 5))))

(define (quieto? g)
  (and (null? (juego-movs g)) (= (juego-muerto g) 0) (not (juego-despues g))))

(define (mover g dx dy)
  (define lv (juego-niv g))
  (define segs (juego-segs g))
  (define objetos (juego-objetos g))
  (define cabeza (first segs))
  (define n (punto (+ (punto-x cabeza) dx) (+ (punto-y cabeza) dy)))
  (cond
    [(or (< (punto-x n) 0) (>= (punto-x n) (nivel-ancho lv)) (< (punto-y n) 0)
         (set-member? (nivel-solidos lv) n)
         (member n segs))
     (struct-copy juego g [choque (vector dx dy 7)])]
    [else
     (define obj (objeto-en objetos n))
     (define tipo (and obj (cdr obj)))
     (cond
       [(and (eq? tipo 'encoger) (<= (length segs) 1))
        (struct-copy juego g [choque (vector dx dy 7)])]
       [else
        (define nuevos-objetos (if obj (remq obj objetos) objetos))
        (define previo
          (case tipo
            [(crecer) (cons cabeza segs)]
            [(encoger) (take segs (- (length segs) 1))]
            [else segs]))
        (define movido
          (case tipo
            [(crecer) (cons n segs)]
            [(encoger) (cons n (take segs (- (length segs) 2)))]
            [else (cons n (drop-right segs 1))]))
        (define-values (final caidas perdido) (asentar* lv nuevos-objetos movido))
        (define movs
          (cons (vector previo movido TICKS-MOVER #f)
                (let loop ([desde movido] [fs caidas] [acc '()])
                  (if (null? fs)
                      (reverse acc)
                      (loop (first fs) (rest fs) (cons (vector desde (first fs) TICKS-CAIDA #t) acc))))))
        (define particulas
          (if (and obj (not perdido))
              (explosion (juego-particulas g) (celda-px (punto-x n)) (celda-py (punto-y n)) 10
                     (if (eq? tipo 'crecer) (color 30 144 255) (color 140 140 140)))
              (juego-particulas g)))
        (cond
          [perdido
           (struct-copy juego g [movs movs] [ap 0] [despues 'morir] [captura (cons segs objetos)] [particulas particulas])]
          [else
           (define gano? (and (equal? (first final) (nivel-salida lv)) (null? nuevos-objetos)))
           (struct-copy juego g
                        [segs final] [objetos nuevos-objetos]
                        [historial (cons (cons segs objetos) (juego-historial g))]
                        [movs movs] [ap 0] [despues (if gano? 'victoria #f)] [particulas particulas])])])]))

(define (deshacer g)
  (if (null? (juego-historial g))
      g
      (struct-copy juego g
                   [segs (car (first (juego-historial g)))]
                   [objetos (cdr (first (juego-historial g)))]
                   [historial (rest (juego-historial g))]
                   [particulas '()])))

(define (tick-juego g)
  (define g1 (struct-copy juego g [particulas (avanzar-particulas (juego-particulas g))]))
  (define b (juego-choque g1))
  (define g2
    (cond [(not b) g1]
          [(<= (vector-ref b 2) 1) (struct-copy juego g1 [choque #f])]
          [else (struct-copy juego g1 [choque (vector (vector-ref b 0) (vector-ref b 1)
                                                   (sub1 (vector-ref b 2)))])]))
  (cond
    [(pair? (juego-movs g2))
     (define ap (add1 (juego-ap g2)))
     (define dur (vector-ref (first (juego-movs g2)) 2))
     (cond
       [(< ap dur) (struct-copy juego g2 [ap ap])]
       [else
        (define movs-restantes (rest (juego-movs g2)))
        (define g3 (struct-copy juego g2 [movs movs-restantes] [ap 0]))
        (cond
          [(and (null? movs-restantes) (eq? (juego-despues g3) 'morir))
           (define hd (first (vector-ref (first (juego-movs g2)) 1)))
           (struct-copy juego g3 [muerto TICKS-MUERTE] [despues #f]
                        [particulas (explosion (juego-particulas g3)
                                      (celda-px (punto-x hd)) (min (- ALTO 30) (celda-py (punto-y hd))) 18 NEGRO-C)])]
          [else g3])])]
    [(> (juego-muerto g2) 0)
     (if (<= (juego-muerto g2) 1)
         (struct-copy juego g2 [muerto 0] [segs (car (juego-captura g2))] [objetos (cdr (juego-captura g2))])
         (struct-copy juego g2 [muerto (sub1 (juego-muerto g2))]))]
    [else g2]))

;; posiciones visibles (interpoladas) de los segmentos
(define (segs-visibles g)
  (define ms (juego-movs g))
  (cond
    [(null? ms) (map (λ (p) (cons (punto-x p) (punto-y p))) (juego-segs g))]
    [else
     (define m (first ms))
     (define p0 (min 1 (/ (juego-ap g) (vector-ref m 2))))
     (define e (if (vector-ref m 3) p0 (suavizar p0)))
     (for/list ([a (vector-ref m 0)] [b (vector-ref m 1)])
       (cons (interpolar (punto-x a) (punto-x b) e) (interpolar (punto-y a) (punto-y b) e)))]))

;; ---------- Dibujo del juego ----------
(define (dibujar-particulas ps escena)
  (for/fold ([sc escena]) ([p ps])
    (place-image (circle (max 1 (* 0.35 (vector-ref p 4))) "solid" (vector-ref p 5))
                 (vector-ref p 0) (vector-ref p 1) sc)))

(define (dibujar-gato g t escena)
  (define vs (segs-visibles g))
  (define n (length vs))
  (define b (juego-choque g))
  (define desp-choque (if b (* 8 (sin (* pi (/ (- 7 (vector-ref b 2)) 7)))) 0))
  (define respiracion (* 1.5 (sin (/ t 9.0))))
  (define (px v) (celda-px (car v)))
  (define (py v) (celda-py (cdr v)))
  (define con-cuerpo
    (for/fold ([sc escena]) ([v (reverse (rest vs))] [i (in-naturals)])
      (place-image (if (and (= i 0) (> n 1)) img-cola img-cuerpo) (px v) (py v) sc)))
  (define cabeza (first vs))
  (place-image img-cabeza
               (+ (px cabeza) (if b (* desp-choque (vector-ref b 0)) 0))
               (+ (py cabeza) respiracion (if b (* desp-choque (vector-ref b 1)) 0))
               con-cuerpo))

(define (dibujar-escena-juego a)
  (define g (estado-juego a))
  (define lv (juego-niv g))
  (define objetos (juego-objetos g))
  (define s0 (place-image (juego-estatico g) (/ ANCHO 2) (/ ALTO 2) (rectangle ANCHO ALTO "solid" CIELO)))
  (define s1 (place-image (if (null? objetos) img-salida-abierta img-salida-cerrada)
                          (celda-px (punto-x (nivel-salida lv))) (celda-py (punto-y (nivel-salida lv))) s0))
  (define s2
    (for/fold ([sc s1]) ([i objetos])
      (place-image (if (eq? (cdr i) 'crecer) img-pescado img-raton)
                   (celda-px (punto-x (car i))) (celda-py (punto-y (car i))) sc)))
  (define s3 (if (> (juego-muerto g) 0) s2 (dibujar-gato g (estado-t a) s2)))
  (define s4 (dibujar-particulas (juego-particulas g) s3))
  (place-image (text "Z deshacer   R reiniciar   Esc niveles" 15 (color 245 240 220))
               (+ 20 (/ 330 2)) (- ALTO 14) s4))

;; ---------- Dibujo: título y selector ----------
(define (dibujar-titulo a)
  (define t (estado-t a))
  (define fondo (fondo-animado t))
  (define cartel
    (let* ([s (rect-redondeado 620 110 22 NEGRO-C)]
           [s (place-image (rect-redondeado 614 104 20 AMARILLO) 310 55 s)]
           [s (place-image (overlay/offset (texto-negrita "GATO CULEBRA" 52 VERDE-O) 3 3
                                           (texto-negrita "GATO CULEBRA" 52 NEGRO-C))
                           310 52 s)])
      s))
  (define s1 (place-image cartel (/ ANCHO 2) (+ (/ ALTO 2) 20) fondo))
  (define s2 (place-image (scale 2 img-cabeza) (/ ANCHO 2) (+ 130 (* 6 (sin (/ t 12.0)))) s1))
  (if (< (modulo t 60) 40)
      (place-image (texto-negrita "Presiona Enter o haz clic" 26 "white") (/ ANCHO 2) (+ (/ ALTO 2) 130) s2)
      s2))

(define (disponible? a i)
  (or (= i 0) (and (member (sub1 i) (estado-completados a)) #t)))

(define (img-ficha a i)
  (define base (list-ref BASES-FICHA i))
  (define disp (disponible? a i))
  (define completados (and (member i (estado-completados a)) #t))
  (define s1 (if disp
                 base
                 (place-image IMG-CANDADO (/ TW 2) (/ TH 2) (list-ref BASES-BLOQUEADAS i))))
  (define s2 (if completados (place-image IMG-VISTO (- TW 26) 26 s1) s1))
  (if (and (= i (estado-sel a)) disp)
      (overlay (rectangle (+ TW 2) (+ TH 2) "outline" (pen AMARILLO 7 "solid" "butt" "round")) s2)
      s2))

(define (dibujar-selector a)
  (define fondo (fondo-animado (estado-t a)))
  (define s1 (place-image (overlay/offset (texto-negrita "ELIGE UN NIVEL" 40 "white") -3 -3
                                          (texto-negrita "ELIGE UN NIVEL" 40 NEGRO-C))
                          (/ ANCHO 2) 70 fondo))
  (define s2
    (for/fold ([sc s1]) ([i (in-range (length NIVELES))])
      (place-image (scale (list-ref (estado-escalas a) i) (img-ficha a i)) (ficha-cx i) (ficha-cy i) sc)))
  (dibujar-particulas (estado-particulas a) s2))

(define (dibujar-transicion tr escena)
  (define p (trn-p tr))
  (define r (* 1150 (if (eq? (trn-modo tr) 'cerrar) p (- 1 p))))
  (cond
    [(< r 2) escena]
    [else (place-image (circle r "solid" AZUL-MARINO) (trn-cx tr) (trn-cy tr) escena)]))

(define (dibujar-app a)
  (define escena
    (case (estado-escena a)
      [(titulo) (dibujar-titulo a)]
      [(seleccion) (dibujar-selector a)]
      [else (dibujar-escena-juego a)]))
  (if (estado-transicion a) (dibujar-transicion (estado-transicion a) escena) escena))

;; ---------- Flujo de pantallas ----------
(define (iniciar-transicion a cx cy luego)
  (struct-copy estado a [transicion (trn 'cerrar 0 cx cy luego)]))

(define (tick-transicion a)
  (define tr (estado-transicion a))
  (define p (+ (trn-p tr) (/ 1.0 TICKS-TRANSICION)))
  (cond
    [(< p 1) (struct-copy estado a [transicion (struct-copy trn tr [p p])])]
    [(eq? (trn-modo tr) 'cerrar)
     (define a2 ((trn-luego tr) a))
     (struct-copy estado a2 [transicion (trn 'abrir 0 (/ ANCHO 2) (/ ALTO 2) #f)])]
    [else (struct-copy estado a [transicion #f])]))

(define (ir-selector a)
  (iniciar-transicion a (/ ANCHO 2) (/ ALTO 2)
               (λ (a) (struct-copy estado a [escena 'seleccion] [juego #f]))))

(define (iniciar-nivel a i)
  (iniciar-transicion a (ficha-cx i) (ficha-cy i)
               (λ (a) (struct-copy estado a [escena 'juego] [juego (cargar-nivel i)]))))

(define (transicion-victoria a g)
  (define hd (first (juego-segs g)))
  (define i (juego-idx g))
  (iniciar-transicion (struct-copy estado a [juego (struct-copy juego g [despues #f])])
               (celda-px (punto-x hd)) (celda-py (punto-y hd))
               (λ (a)
                 (struct-copy estado a
                              [escena 'seleccion] [juego #f] [sel i]
                              [completados (if (member i (estado-completados a)) (estado-completados a) (cons i (estado-completados a)))]
                              [particulas (explosion '() (ficha-cx i) (ficha-cy i) 28 DORADO)]))))

(define (tick-selector a)
  (struct-copy estado a
               [particulas (avanzar-particulas (estado-particulas a))]
               [escalas (for/list ([s (estado-escalas a)] [i (in-naturals)])
                         (interpolar s (if (and (= i (estado-sel a)) (disponible? a i)) 1.1 1.0) 0.15))]))

(define (tick-app a0)
  (define a (struct-copy estado a0 [t (add1 (estado-t a0))]))
  (cond
    [(estado-transicion a) (tick-transicion a)]
    [else
     (case (estado-escena a)
       [(seleccion) (tick-selector a)]
       [(juego)
        (define g (tick-juego (estado-juego a)))
        (if (and (null? (juego-movs g)) (eq? (juego-despues g) 'victoria))
            (transicion-victoria a g)
            (struct-copy estado a [juego g]))]
       [else a])]))

(define (direccion-de k)
  (cond
    [(or (key=? k "up") (key=? k "w")) (cons 0 -1)]
    [(or (key=? k "down") (key=? k "s")) (cons 0 1)]
    [(or (key=? k "left") (key=? k "a")) (cons -1 0)]
    [(or (key=? k "right") (key=? k "d")) (cons 1 0)]
    [else #f]))

(define (intentar-sel a delta)
  (let loop ([i (+ (estado-sel a) delta)])
    (cond [(or (< i 0) (>= i (length NIVELES))) a]
          [(disponible? a i) (struct-copy estado a [sel i])]
          [else (loop (+ i delta))])))

(define (tecla-selector a k)
  (cond
    [(or (key=? k "left") (key=? k "a")) (intentar-sel a -1)]
    [(or (key=? k "right") (key=? k "d")) (intentar-sel a 1)]
    [(or (key=? k "up") (key=? k "w")) (intentar-sel a (- COLUMNAS))]
    [(or (key=? k "down") (key=? k "s")) (intentar-sel a COLUMNAS)]
    [(or (key=? k " ") (key=? k "\r")) (iniciar-nivel a (estado-sel a))]
    [else a]))

(define (tecla-juego a k)
  (define g (estado-juego a))
  (cond
    [(key=? k "escape") (ir-selector a)]
    [(key=? k "r") (iniciar-nivel a (juego-idx g))]
    [(not (quieto? g)) a]
    [(key=? k "z") (struct-copy estado a [juego (deshacer g)])]
    [else
     (define d (direccion-de k))
     (if d (struct-copy estado a [juego (mover g (car d) (cdr d))]) a)]))

(define (tecla-app a k)
  (cond
    [(estado-transicion a) a]
    [else
     (case (estado-escena a)
       [(titulo) (if (or (key=? k " ") (key=? k "\r")) (ir-selector a) a)]
       [(seleccion) (tecla-selector a k)]
       [else (tecla-juego a k)])]))

(define (ficha-en x y)
  (for/first ([i (in-range (length NIVELES))]
              #:when (and (>= x (ficha-izq i)) (< x (+ (ficha-izq i) TW))
                          (>= y (ficha-arriba i)) (< y (+ (ficha-arriba i) TH))))
    i))

(define (raton-app a x y me)
  (cond
    [(estado-transicion a) a]
    [(eq? (estado-escena a) 'titulo)
     (if (string=? me "button-down") (ir-selector a) a)]
    [(eq? (estado-escena a) 'seleccion)
     (define i (ficha-en x y))
     (cond
       [(and i (disponible? a i))
        (if (string=? me "button-down")
            (iniciar-nivel (struct-copy estado a [sel i]) i)
            (struct-copy estado a [sel i]))]
       [else a])]
    [else a]))

;; ---------- Inicio ----------
(big-bang (crear-app)
  [on-tick tick-app (/ 1 30)]
  [on-key tecla-app]
  [on-mouse raton-app]
  [to-draw dibujar-app]
  [name "Gato culebra"])