;;; ==================================================================
;;; BICICLETA.lsp - Bicicleta urbana tradicional em 3D
;;; AutoCAD 2011 ou superior (versao completa; o AutoCAD LT nao serve)
;;;
;;; Uso:  APPLOAD -> BICICLETA.lsp -> digite BICICLETA
;;; Unidade: 1 unidade do desenho = 1 mm
;;;
;;; Eixos:  X = comprimento (frente = +X)
;;;         Y = largura     (corrente no lado -Y)
;;;         Z = altura      (chao em Z = 0)
;;;
;;; Todos os solidos sao criados com EXTRUDE (ESTRUDI) a partir de
;;; circulos e polilinhas. Os pneus usam EXTRUDE com caminho em arco.
;;; ==================================================================


;;; ------------------------------------------------------------------
;;; 1. FUNCOES GEOMETRICAS
;;; ------------------------------------------------------------------

(defun bk:rad (g) (* pi (/ g 180.0)))

(defun bk:tan (a) (/ (sin a) (cos a)))

;; Ponto (x z) a uma distancia r e angulo a do centro c = (x z)
(defun bk:pt (c r a)
  (list (+ (car c) (* r (cos a)))
        (+ (cadr c) (* r (sin a)))))

;; Converte um ponto (x z) do plano lateral em ponto 3D (x y z)
(defun bk:p3 (c y)
  (list (car c) y (cadr c)))

;; Ponto sobre o eixo de direcao do garfo, a uma distancia s da base
(defun bk:dir (s)
  (bk:pt bk:base s (bk:rad 109.0)))   ; caixa de direcao a 71 graus

;; Ponto sobre o tubo do selim, a uma distancia s do movimento central
(defun bk:sel (s)
  (bk:pt bk:mc s (bk:rad 107.0)))     ; tubo do selim a 73 graus


;;; ------------------------------------------------------------------
;;; 2. CAMADAS (cores)
;;; ------------------------------------------------------------------

(defun bk:criar-camada (nome cor)
  (if (not (tblsearch "LAYER" nome))
    (entmake (list '(0 . "LAYER")
                   '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord")
                   (cons 2 nome)
                   '(70 . 0)
                   (cons 62 cor)
                   '(6 . "Continuous")))))

(defun bk:camadas ()
  (bk:criar-camada "BIC_PNEUS"     250)   ; preto
  (bk:criar-camada "BIC_AROS"        9)   ; cinza claro
  (bk:criar-camada "BIC_QUADRO"      1)   ; vermelho
  (bk:criar-camada "BIC_PARALAMAS" 150)   ; azul
  (bk:criar-camada "BIC_SELIM"      34)   ; marrom
  (bk:criar-camada "BIC_GUIDAO"      4)   ; ciano
  (bk:criar-camada "BIC_MANOPLAS"   32)   ; marrom alaranjado
  (bk:criar-camada "BIC_METAL"     253)   ; cinza metalico
  (bk:criar-camada "BIC_CORRENTE"    8)   ; cinza escuro
  (bk:criar-camada "BIC_PEDAIS"    251))  ; grafite

(defun bk:camada (nome)
  (setvar "CLAYER" nome))


;;; ------------------------------------------------------------------
;;; 3. PERFIS 2D
;;; ------------------------------------------------------------------

;; Circulo com centro 3D c (WCS), normal unitaria n e raio r
(defun bk:circulo (c n r)
  (entmake (list '(0 . "CIRCLE")
                 (cons 8 (getvar "CLAYER"))
                 (cons 10 (trans c 0 n))
                 (cons 40 r)
                 (cons 210 n)))
  (entlast))

;; Polilinha fechada. verts = lista de (u v bulge)
(defun bk:polilinha (verts elev n / dados)
  (setq dados (list '(0 . "LWPOLYLINE")
                    '(100 . "AcDbEntity")
                    (cons 8 (getvar "CLAYER"))
                    '(100 . "AcDbPolyline")
                    (cons 90 (length verts))
                    '(70 . 1)
                    (cons 38 elev)))
  (foreach v verts
    (setq dados (append dados
                        (list (list 10 (car v) (cadr v))
                              (cons 42 (caddr v))))))
  (entmake (append dados (list (cons 210 n))))
  (entlast))


;;; ------------------------------------------------------------------
;;; 4. SOLIDOS (sempre por EXTRUDE)
;;; ------------------------------------------------------------------

;; Confirma que o EXTRUDE gerou um solido
(defun bk:validar (perfil / s)
  (setq s (entlast))
  (if (or (equal s perfil)
          (/= (cdr (assoc 0 (entget s))) "3DSOLID"))
    (progn
      (princ "\nERRO: o comando EXTRUDE nao gerou o solido.")
      (exit)))
  s)

(defun bk:extrudar (perfil altura)
  (command "_.EXTRUDE" "_MO" "_SO" perfil "" altura)
  (bk:validar perfil))

;; Barra cilindrica de p1 ate p2 (circulo extrudado)
(defun bk:tubo (p1 p2 r / d n)
  (setq d (distance p1 p2)
        n (mapcar '(lambda (a b) (/ (- b a) d)) p1 p2))
  (bk:extrudar (bk:circulo p1 n r) d))

;; Cilindro paralelo ao eixo Y, de y1 ate y2, no ponto c = (x z)
(defun bk:cil-y (c y1 y2 r)
  (bk:tubo (bk:p3 c y1) (bk:p3 c y2) r))

;; Prisma com perfil no plano lateral XZ, de y1 ate y2 (y1 < y2)
(defun bk:prisma-xz (verts y1 y2)
  (bk:extrudar (bk:polilinha verts (- y2) '(0.0 -1.0 0.0))
               (- y2 y1)))

;; Prisma com perfil no plano horizontal XY, de z1 ate z2
(defun bk:prisma-xy (verts z1 z2)
  (bk:extrudar (bk:polilinha verts z1 '(0.0 0.0 1.0))
               (- z2 z1)))

;; Meio pneu: circulo extrudado ao longo de um arco de 180 graus
(defun bk:meio-pneu (c rc rs a1 / arco perfil p n s)
  (entmake (list '(0 . "ARC")
                 (cons 8 (getvar "CLAYER"))
                 (list 10 (car c) (cadr c) 0.0)
                 (cons 40 rc)
                 (cons 50 a1)
                 (cons 51 (+ a1 pi))
                 '(210 0.0 -1.0 0.0)))
  (setq arco (entlast)
        p (bk:p3 (bk:pt c rc a1) 0.0)           ; inicio do arco
        n (list (- (sin a1)) 0.0 (cos a1))      ; tangente ao arco
        perfil (bk:circulo p n rs))
  (command "_.EXTRUDE" "_MO" "_SO" perfil "" "_P" arco)
  (setq s (bk:validar perfil))
  (if (entget arco) (entdel arco))              ; apaga o caminho
  s)

;; UNION de uma lista de solidos
(defun bk:unir (lista / ss)
  (setq ss (ssadd))
  (foreach e lista (ssadd e ss))
  (if (> (sslength ss) 1)
    (command "_.UNION" ss "")))


;;; ------------------------------------------------------------------
;;; 5. RODAS (pneu, aro, cubo, eixo e 24 raios)
;;; ------------------------------------------------------------------

(defun bk:roda (c meio-eixo / aro furo pecas i a ah y)
  ;; Pneu: diametro externo = 2 x (305 + 20) = 650 mm
  (bk:camada "BIC_PNEUS")
  (bk:unir (list (bk:meio-pneu c 305.0 20.0 0.0)
                 (bk:meio-pneu c 305.0 20.0 pi)))

  ;; Aro: dois cilindros concentricos e SUBTRACT
  (bk:camada "BIC_AROS")
  (setq aro  (bk:cil-y c -14.0 14.0 290.0)
        furo (bk:cil-y c -15.0 15.0 270.0))
  (command "_.SUBTRACT" aro "" furo "")

  ;; Eixo, cubo e flanges
  (setq pecas (list aro
                    (bk:cil-y c (- meio-eixo) meio-eixo 6.0)
                    (bk:cil-y c -32.0 32.0 18.0)
                    (bk:cil-y c -32.0 -28.0 32.0)
                    (bk:cil-y c 28.0 32.0 32.0)))

  ;; Raios cruzados, alternando os dois lados do cubo
  (setq i 0)
  (repeat 24
    (setq a  (bk:rad (* i 15.0))
          y  (if (= (rem i 2) 0) 30.0 -30.0)
          ah (+ a (bk:rad (if (< (rem i 4) 2) 50.0 -50.0)))
          pecas (cons (bk:tubo (bk:p3 (bk:pt c 28.0 ah) y)
                               (bk:p3 (bk:pt c 273.0 a) (/ y 15.0))
                               1.3)
                      pecas)
          i  (1+ i)))
  (bk:unir pecas))


;;; ------------------------------------------------------------------
;;; 6. QUADRO
;;; ------------------------------------------------------------------

(defun bk:quadro (/ pecas lado)
  (bk:camada "BIC_QUADRO")
  (setq pecas
    (list
      (bk:cil-y bk:mc -36.0 36.0 24.0)                          ; movimento central
      (bk:tubo (bk:p3 bk:mc 0.0) (bk:p3 (bk:sel 500.0) 0.0) 17.0)    ; tubo do selim
      (bk:tubo (bk:p3 bk:mc 0.0) (bk:p3 (bk:dir 410.0) 0.0) 18.0)    ; tubo inferior
      (bk:tubo (bk:p3 (bk:sel 480.0) 0.0)
               (bk:p3 (bk:dir 535.0) 0.0) 16.0)                      ; tubo superior
      (bk:tubo (bk:p3 (bk:dir 395.0) 0.0)
               (bk:p3 (bk:dir 555.0) 0.0) 22.0)))                    ; caixa de direcao

  ;; Tubos traseiros, um de cada lado
  (foreach lado '(-1.0 1.0)
    (setq pecas
      (append pecas
        (list
          (bk:tubo (bk:p3 bk:mc (* lado 26.0))
                   (bk:p3 bk:rt (* lado 62.0)) 10.0)
          (bk:tubo (bk:p3 (bk:sel 455.0) (* lado 24.0))
                   (bk:p3 bk:rt (* lado 62.0)) 8.0)))))

  ;; Travessa dos tubos traseiros (apoio do paralama)
  (setq pecas (cons (bk:cil-y (bk:ponte) -36.0 36.0 6.0) pecas))
  (bk:unir pecas))

;; Ponto da travessa: a 365 mm do eixo traseiro, sobre o tubo traseiro
(defun bk:ponte ()
  (bk:pt bk:rt 365.0 (angle bk:rt (bk:sel 455.0))))


;;; ------------------------------------------------------------------
;;; 7. GARFO DIANTEIRO
;;; ------------------------------------------------------------------

(defun bk:garfo (/ pecas lado curva)
  (bk:camada "BIC_QUADRO")
  (setq curva (bk:dir 150.0)
        pecas (list
                (bk:cil-y (bk:dir 375.0) -50.0 50.0 18.0)        ; coroa
                (bk:tubo (bk:p3 (bk:dir 375.0) 0.0)
                         (bk:p3 (bk:dir 600.0) 0.0) 14.0)))      ; espiga
  (foreach lado '(-1.0 1.0)
    (setq pecas
      (append pecas
        (list
          (bk:tubo (bk:p3 (bk:dir 375.0) (* lado 45.0))
                   (bk:p3 curva (* lado 50.0)) 12.0)
          (bk:tubo (bk:p3 (bk:dir 158.0) (* lado 49.8))
                   (bk:p3 bk:rd (* lado 55.0)) 10.0)))))
  (bk:unir pecas))


;;; ------------------------------------------------------------------
;;; 8. GUIDAO E MANOPLAS
;;; ------------------------------------------------------------------

(defun bk:guidao (/ pecas lado pts i p1 p2 d u)
  (bk:camada "BIC_GUIDAO")
  (setq pecas (list
                (bk:tubo (bk:p3 (bk:dir 585.0) 0.0)
                         (bk:p3 (bk:dir 680.0) 0.0) 13.0)        ; suporte vertical
                (bk:tubo (bk:p3 (bk:dir 668.0) 0.0)
                         '(870.0 0.0 975.0) 13.0)                ; avanco
                (bk:cil-y '(870.0 975.0) -28.0 28.0 16.0)))      ; abracadeira

  (foreach lado '(-1.0 1.0)
    ;; Pontos do eixo do guidao curvo (um lado)
    (setq pts (list (list 870.0 0.0 975.0)
                    (list 870.0 (* lado 70.0) 975.0)
                    (list 845.0 (* lado 120.0) 1020.0)
                    (list 805.0 (* lado 155.0) 1033.0)
                    (list 785.0 (* lado 190.0) 1033.0)
                    (list 785.0 (* lado 265.0) 1033.0))
          i 0)
    (repeat (1- (length pts))
      (setq p1 (nth i pts)
            p2 (nth (1+ i) pts)
            d  (distance p1 p2)
            u  (mapcar '(lambda (a b) (/ (- b a) d)) p1 p2)
            ;; prolonga 4 mm em cada ponta para fechar as curvas
            p1 (mapcar '(lambda (a k) (- a (* 4.0 k))) p1 u)
            p2 (mapcar '(lambda (a k) (+ a (* 4.0 k))) p2 u)
            pecas (cons (bk:tubo p1 p2 11.0) pecas)
            i  (1+ i))))
  (bk:unir pecas)

  ;; Manoplas: largura total 550 mm, topo em Z = 1050 mm
  (bk:camada "BIC_MANOPLAS")
  (bk:cil-y '(785.0 1033.0) 180.0 275.0 17.0)
  (bk:cil-y '(785.0 1033.0) -275.0 -180.0 17.0))


;;; ------------------------------------------------------------------
;;; 9. SELIM E SUPORTE
;;; ------------------------------------------------------------------

(defun bk:selim (/ topo)
  ;; Canote, travessa e trilhos
  (bk:camada "BIC_METAL")
  (setq topo (bk:sel (/ (- 912.0 (cadr bk:mc)) (sin (bk:rad 107.0)))))
  (bk:unir
    (list
      (bk:tubo (bk:p3 (bk:sel 440.0) 0.0) (bk:p3 topo 0.0) 13.5)
      (bk:cil-y topo -26.0 26.0 9.0)
      (bk:tubo '(190.0 -22.0 915.0) '(320.0 -22.0 915.0) 5.0)
      (bk:tubo '(190.0 22.0 915.0) '(320.0 22.0 915.0) 5.0)))

  ;; Assento: contorno visto de cima, topo em Z = 950 mm
  (bk:camada "BIC_SELIM")
  (bk:prisma-xy
    '((165.0 -80.0  0.0)
      (225.0 -70.0  0.0)
      (300.0 -28.0  0.0)
      (400.0 -18.0  1.0)     ; bico arredondado
      (400.0  18.0  0.0)
      (300.0  28.0  0.0)
      (225.0  70.0  0.0)
      (165.0  80.0  0.25))   ; traseira arredondada
    918.0 950.0))


;;; ------------------------------------------------------------------
;;; 10. TRANSMISSAO (coroa, catraca, corrente, pedivela e pedais)
;;; ------------------------------------------------------------------

;; Contorno dentado: centro c, raio primitivo rp, n dentes
(defun bk:dentes (c rp n / verts i passo a p)
  (setq passo (/ (* 2.0 pi) n)
        i 0)
  (repeat n
    (foreach k '((0.00 -2.0) (0.30 6.0) (0.55 6.0) (0.85 -2.0))
      (setq a (* passo (+ i (car k)))
            p (bk:pt c (+ rp (cadr k)) a)
            verts (cons (list (car p) (cadr p) 0.0) verts)))
    (setq i (1+ i)))
  (reverse verts))

;; Contorno em volta de duas polias (tangentes externas + arcos)
(defun bk:laco (c1 r1 c2 r2 / d fi k alfa a1 a2 p1 p2 p3 p4)
  (setq d    (distance c1 c2)
        fi   (angle c1 c2)
        k    (/ (- r1 r2) d)
        alfa (atan (sqrt (- 1.0 (* k k))) k)
        a1   (- fi alfa)
        a2   (+ fi alfa)
        p1   (bk:pt c1 r1 a1)
        p2   (bk:pt c2 r2 a1)
        p3   (bk:pt c2 r2 a2)
        p4   (bk:pt c1 r1 a2))
  (list (list (car p1) (cadr p1) 0.0)
        (list (car p2) (cadr p2) (bk:tan (/ alfa 2.0)))
        (list (car p3) (cadr p3) 0.0)
        (list (car p4) (cadr p4) (bk:tan (/ (- pi alfa) 2.0)))))

(defun bk:coroa (/ anel furo pecas i)
  (bk:camada "BIC_METAL")
  ;; Anel dentado de 42 dentes
  (setq anel (bk:prisma-xz (bk:dentes bk:mc 85.0 42) -47.5 -44.5)
        furo (bk:cil-y bk:mc -49.0 -43.0 70.0))
  (command "_.SUBTRACT" anel "" furo "")
  (setq pecas (list anel
                    (bk:cil-y bk:mc -47.5 -44.5 26.0)
                    (bk:cil-y bk:mc -57.0 -45.0 20.0)
                    (bk:cil-y bk:mc -70.0 70.0 9.0))      ; eixo central
        i 0)
  ;; Cinco bracos da aranha
  (repeat 5
    (setq pecas (cons (bk:tubo (bk:p3 bk:mc -46.0)
                               (bk:p3 (bk:pt bk:mc 74.0
                                             (bk:rad (+ 18.0 (* i 72.0))))
                                      -46.0)
                               5.0)
                      pecas)
          i (1+ i)))
  (bk:unir pecas))

(defun bk:catraca ()
  (bk:camada "BIC_METAL")
  (bk:unir
    (list (bk:prisma-xz (bk:dentes bk:rt 36.6 18) -47.5 -44.5)
          (bk:cil-y bk:rt -46.0 -30.0 20.0))))

(defun bk:corrente (/ fora dentro)
  (bk:camada "BIC_CORRENTE")
  (setq fora   (bk:prisma-xz (bk:laco bk:rt 40.1 bk:mc 88.5) -49.5 -42.5)
        dentro (bk:prisma-xz (bk:laco bk:rt 33.1 bk:mc 81.5) -51.0 -41.0))
  (command "_.SUBTRACT" fora "" dentro ""))

;; lado: -1.0 = direito (corrente), 1.0 = esquerdo
(defun bk:pedal (lado graus / a p y1 y2 x z)
  (setq a  (bk:rad graus)
        p  (bk:pt bk:mc 170.0 a)       ; pedivela de 170 mm
        x  (car p)
        z  (cadr p)
        y1 (if (< lado 0) -69.0 55.0)
        y2 (+ y1 14.0))

  ;; Braco da pedivela e eixo do pedal
  (bk:camada "BIC_METAL")
  (bk:unir
    (list
      (bk:prisma-xz
        (list (append (bk:pt bk:mc 18.0 (- a (/ pi 2.0))) '(0.0))
              (append (bk:pt p 12.0 (- a (/ pi 2.0))) '(1.0))
              (append (bk:pt p 12.0 (+ a (/ pi 2.0))) '(0.0))
              (append (bk:pt bk:mc 18.0 (+ a (/ pi 2.0))) '(1.0)))
        y1 y2)
      (bk:cil-y p (* lado 62.0) (* lado 135.0) 6.0)))

  ;; Plataforma do pedal (retangulo com cantos arredondados)
  (bk:camada "BIC_PEDAIS")
  (setq y1 (if (< lado 0) -150.0 76.0)
        y2 (+ y1 74.0))
  (bk:prisma-xy
    (list (list (- x 33.0) y1 0.0)
          (list (+ x 33.0) y1 0.414214)
          (list (+ x 43.0) (+ y1 10.0) 0.0)
          (list (+ x 43.0) (- y2 10.0) 0.414214)
          (list (+ x 33.0) y2 0.0)
          (list (- x 33.0) y2 0.414214)
          (list (- x 43.0) (- y2 10.0) 0.0)
          (list (- x 43.0) (+ y1 10.0) 0.414214))
    (- z 11.0) (+ z 11.0)))


;;; ------------------------------------------------------------------
;;; 11. PARALAMAS
;;; ------------------------------------------------------------------

;; Faixa curva: centro c, do angulo g1 ao g2 (graus), 48 mm de largura
(defun bk:faixa (c g1 g2 / a1 a2 b)
  (setq a1 (bk:rad g1)
        a2 (bk:rad g2)
        b  (bk:tan (/ (- a2 a1) 4.0)))
  (bk:prisma-xz
    (list (append (bk:pt c 345.0 a1) (list b))
          (append (bk:pt c 345.0 a2) '(0.0))
          (append (bk:pt c 341.0 a2) (list (- b)))
          (append (bk:pt c 341.0 a1) '(0.0)))
    -24.0 24.0))

;; apoio = ponto (x z) do quadro/garfo que segura o paralama
;; yh    = distancia lateral das hastes no eixo da roda
(defun bk:paralama (c g1 g2 g-haste apoio yh / pecas lado)
  (bk:camada "BIC_PARALAMAS")
  (setq pecas (list (bk:faixa c g1 g2)
                    (bk:tubo (bk:p3 apoio 0.0)
                             (bk:p3 (bk:pt c 343.0 (angle c apoio)) 0.0)
                             5.0)))
  (foreach lado '(-1.0 1.0)
    (setq pecas (cons (bk:tubo (bk:p3 c (* lado yh))
                               (bk:p3 (bk:pt c 343.0 (bk:rad g-haste))
                                      (* lado 22.0))
                               3.0)
                      pecas)))
  (bk:unir pecas))


;;; ------------------------------------------------------------------
;;; 12. COMANDO PRINCIPAL
;;; ------------------------------------------------------------------

(defun c:BICICLETA (/ *error* bk:restaurar variaveis valores
                      bk:rt bk:rd bk:mc bk:base)

  (defun bk:restaurar ()
    (mapcar 'setvar variaveis valores))

  (defun *error* (msg)
    (bk:restaurar)
    (if command-s                          ; existe no AutoCAD 2015+
      (command-s "_.UNDO" "_End")
      (command "_.UNDO" "_End"))
    (if (and msg (/= msg "Function cancelled"))
      (princ (strcat "\nBICICLETA interrompido: " msg)))
    (princ))

  ;; Guarda as configuracoes do usuario
  (setq variaveis '("CMDECHO" "OSMODE" "CLAYER" "DELOBJ")
        valores   (mapcar 'getvar variaveis))

  (setvar "CMDECHO" 0)
  (command "_.UNDO" "_Begin")
  (setvar "OSMODE" 0)
  (setvar "DELOBJ" 1)               ; apaga os perfis apos o EXTRUDE
  (command "_.UCS" "_World")

  ;; Pontos principais, no formato (x z)
  (setq bk:rt '(0.0 325.0)                                   ; eixo traseiro
        ;; entre-eixos calculado para comprimento total de 1750 mm
        bk:rd (list (- 1750.0 325.0 (* 345.0 (cos (bk:rad 15.0)))) 325.0)
        bk:mc '(430.0 285.0)                                 ; movimento central
        ;; base do eixo de direcao (avanco do garfo = 45 mm)
        bk:base (bk:pt bk:rd 45.0 (bk:rad 199.0)))

  (bk:camadas)

  (princ "\nCriando rodas...")
  (bk:roda bk:rt 74.0)
  (bk:roda bk:rd 66.0)

  (princ "\nCriando quadro, garfo, guidao e selim...")
  (bk:quadro)
  (bk:garfo)
  (bk:guidao)
  (bk:selim)

  (princ "\nCriando transmissao...")
  (bk:coroa)
  (bk:catraca)
  (bk:corrente)
  (bk:pedal -1.0 -20.0)
  (bk:pedal 1.0 160.0)

  (princ "\nCriando paralamas...")
  (bk:paralama bk:rt 15.0 165.0 145.0 (bk:ponte) 68.0)
  (bk:paralama bk:rd 40.0 170.0 60.0 (bk:dir 375.0) 55.0)

  ;; Restaura e configura a visualizacao isometrica
  (bk:restaurar)
  (setvar "CMDECHO" 0)
  (command "_.-VIEW" "_SWISO")
  (command "_.ZOOM" "_Extents")
  (command "_.VSCURRENT" "_Realistic")
  (command "_.UNDO" "_End")
  (setvar "CMDECHO" (car valores))

  (princ "\nBicicleta concluida.")
  (princ))

(princ "\nBICICLETA.lsp carregado. Digite BICICLETA para criar o modelo.")
(princ)