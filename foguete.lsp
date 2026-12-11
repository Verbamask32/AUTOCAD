;;; ============================================================
;;; FOGUETE.LSP - Foguete espacial simples em 3D
;;; Comando para executar: FOGUETE
;;; Todas as partes sao criadas com EXTRUDE a partir de perfis 2D
;;; (circulos e polilinhas) e depois unidas com UNION.
;;; ============================================================
;;; Medidas (unidades de desenho):
;;;   Corpo   : raio 30, altura 150  (de Z=0 ate Z=150)
;;;   Ponta   : base raio 30, altura 50 (de Z=150 ate Z=200)
;;;   Motor   : raio 12, altura 15 (de Z=0 ate Z=-15)
;;;   Aletas  : 3 triangulos, espessura 4
;;;   Janela  : raio 8, centro em Z=120
;;; ============================================================

(defun c:FOGUETE ( / old_osmode old_cmdecho old_cecolor
                     ss corpo ponta motor fin janela taper)

  ;; --- Guarda configuracoes e prepara o ambiente ---
  (setq old_osmode  (getvar "OSMODE")
        old_cmdecho (getvar "CMDECHO")
        old_cecolor (getvar "CECOLOR"))
  (setvar "CMDECHO" 0)
  (setvar "OSMODE" 0)            ; desliga snap para nao interferir
  (setvar "CECOLOR" "BYLAYER")   ; cor padrao (monocromatico)
  (command "_.UCS" "_W")         ; garante o sistema de coordenadas global

  ;; Conjunto de selecao que guardara todos os solidos
  (setq ss (ssadd))

  ;; ----------------------------------------------------------
  ;; 1) CORPO PRINCIPAL: circulo raio 30 em Z=0, extrudado 150
  ;; ----------------------------------------------------------
  (command "_.CIRCLE" '(0 0 0) 30)
  (command "_.EXTRUDE" (entlast) "" 150)
  (setq corpo (entlast))
  (ssadd corpo ss)

  ;; ----------------------------------------------------------
  ;; 2) PONTA EM CONE: circulo raio 30 em Z=150, extrusao com
  ;;    angulo de conicidade (Taper). O raio final fica em 2
  ;;    (um cone perfeito, com raio 0, costuma dar erro no EXTRUDE).
  ;; ----------------------------------------------------------
  (setq taper (* (/ 180.0 pi) (atan 28.0 50.0)))  ; ~29.2 graus
  (command "_.CIRCLE" '(0 0 150) 30)
  (command "_.EXTRUDE" (entlast) "" "_T" taper 50)
  (setq ponta (entlast))
  (ssadd ponta ss)

  ;; ----------------------------------------------------------
  ;; 3) SAIDA DO MOTOR: circulo raio 12 em Z=0, extrudado para baixo
  ;; ----------------------------------------------------------
  (command "_.CIRCLE" '(0 0 0) 12)
  (command "_.EXTRUDE" (entlast) "" -15)
  (setq motor (entlast))
  (ssadd motor ss)

  ;; ----------------------------------------------------------
  ;; 4) ALETAS: triangulo desenhado em um plano vertical (UCS
  ;;    girado 90 graus em X) e extrudado com espessura 4.
  ;;    No UCS: X = raio, Y = altura (Z do mundo).
  ;; ----------------------------------------------------------
  (command "_.UCS" "_X" 90)
  (command "_.PLINE" '(28 60) '(65 -20) '(28 0) "_C")
  (command "_.EXTRUDE" (entlast) "" 4)
  (setq fin (entlast))
  (command "_.MOVE" fin "" '(0 0 0) '(0 0 -2))   ; centraliza a espessura
  (command "_.UCS" "_W")                         ; volta ao UCS global

  ;; Posiciona as 3 aletas a 120 graus uma da outra (90, 210 e 330 graus)
  (command "_.ROTATE" fin "" '(0 0 0) 90)           ; aleta 1 (original)
  (command "_.ROTATE" fin "" '(0 0 0) "_C" 120)     ; aleta 2 (copia)
  (ssadd (entlast) ss)
  (command "_.ROTATE" fin "" '(0 0 0) "_C" 240)     ; aleta 3 (copia)
  (ssadd (entlast) ss)
  (ssadd fin ss)

  ;; ----------------------------------------------------------
  ;; 5) JANELA CIRCULAR: circulo raio 8 no plano vertical frontal
  ;;    (lado -Y), extrudado 33 -> ultrapassa a superficie do corpo
  ;;    em 3 unidades, formando uma janela em relevo.
  ;; ----------------------------------------------------------
  (command "_.UCS" "_X" 90)
  (command "_.CIRCLE" '(0 120) 8)
  (command "_.EXTRUDE" (entlast) "" 33)
  (setq janela (entlast))
  (ssadd janela ss)
  (command "_.UCS" "_W")

  ;; ----------------------------------------------------------
  ;; 6) UNION: junta todos os solidos em um unico objeto
  ;; ----------------------------------------------------------
  (command "_.UNION" ss "")

  ;; --- Visualizacao: isometrico SW, estilo visual monocromatico ---
  (command "_.-VIEW" "_SWISO")
  (command "_.VSCURRENT" "_Conceptual")
  (command "_.ZOOM" "_E")

  ;; --- Restaura configuracoes ---
  (setvar "OSMODE" old_osmode)
  (setvar "CMDECHO" old_cmdecho)
  (setvar "CECOLOR" old_cecolor)

  (princ "\nFoguete criado com sucesso!")
  (princ)
)

(princ "\nArquivo FOGUETE.LSP carregado. Digite FOGUETE para criar o modelo.")
(princ)
