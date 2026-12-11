;;; ============================================================
;;; MESA.lsp - Mesa 3D simples (AutoCAD 2011 ou superior)
;;; Comando: MESA          Unidades: milimetros
;;; Mesa 1200 x 700 x 750 | tampo 30 | quatro pes 50 x 50
;;; ============================================================

;; Cria (ou reativa) uma camada
(defun mesa:camada (nome cor)
  (command "_.-LAYER"
           "_New" nome
           "_Thaw" nome
           "_On" nome
           "_Unlock" nome
           "_Color" cor nome
           "")
)

;; Cria um perfil 2D: polilinha retangular fechada na cota Z
(defun mesa:retangulo (x y dx dy z camada)
  (entmakex
    (list
      '(0 . "LWPOLYLINE")
      '(100 . "AcDbEntity")
      (cons 8 camada)
      '(100 . "AcDbPolyline")
      '(90 . 4)
      '(70 . 1)
      (cons 38 z)
      (list 10 x y)
      (list 10 (+ x dx) y)
      (list 10 (+ x dx) (+ y dy))
      (list 10 x (+ y dy))
    )
  )
)

;; Extruda um perfil e devolve o solido criado (o perfil e mantido)
(defun mesa:extrudar (perfil altura / anterior novo)
  (setq anterior (entlast))
  (command "_.EXTRUDE" "_MOde" "_SOlid" perfil "" altura)
  (setq novo (entlast))
  (if (or (equal novo anterior)
          (/= (cdr (assoc 0 (entget novo))) "3DSOLID"))
    (progn
      (princ "\nERRO: o EXTRUDE nao gerou um solido 3D.")
      (exit)
    )
  )
  novo
)

(defun c:MESA (/ *error* mesa:restaurar variaveis valores
                 comp larg alt esp pe zt camP camS
                 perfis solidos selecao item final)

  ;; Restaura as variaveis do usuario
  (defun mesa:restaurar ()
    (mapcar
      '(lambda (v a) (if a (setvar v a)))
      variaveis
      valores
    )
  )

  (defun *error* (msg)
    (while (> (getvar "CMDACTIVE") 0) (command))  ; cancela comando pendente
    (command "_.UNDO" "_End")                     ; fecha o grupo de UNDO
    (mesa:restaurar)
    (if (and msg
             (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*,*QUIT*")))
      (princ (strcat "\nErro em MESA: " msg))
    )
    (princ)
  )

  ;; Dimensoes
  (setq comp 1200.0
        larg 700.0
        alt  750.0
        esp  30.0
        pe   50.0
        zt   (- alt esp)          ; altura dos pes = 720
        camP "MESA_PERFIS"
        camS "MESA_SOLIDO")

  (setq variaveis '("CMDECHO" "CLAYER" "DELOBJ" "SOLIDHIST")
        valores   (mapcar 'getvar variaveis))

  (setvar "CMDECHO" 0)
  (setvar "TILEMODE" 1)           ; espaco do modelo
  (setvar "INSUNITS" 4)           ; milimetros
  (setvar "DELOBJ" 0)             ; mantem os perfis 2D
  (setvar "SOLIDHIST" 1)          ; guarda o historico dos solidos

  (command "_.UNDO" "_Begin")
  (command "_.UCS" "_World")

  (mesa:camada camS "30")
  (mesa:camada camP "1")

  ;; 1) Perfis 2D: quatro pes (Z=0) e tampo (Z=720)
  (setq perfis
    (list
      (cons (mesa:retangulo 0.0 0.0 pe pe 0.0 camP) zt)
      (cons (mesa:retangulo (- comp pe) 0.0 pe pe 0.0 camP) zt)
      (cons (mesa:retangulo (- comp pe) (- larg pe) pe pe 0.0 camP) zt)
      (cons (mesa:retangulo 0.0 (- larg pe) pe pe 0.0 camP) zt)
      (cons (mesa:retangulo 0.0 0.0 comp larg zt camP) esp)
    )
  )

  ;; 2) Extrusao
  (setvar "CLAYER" camS)
  (setq solidos '())
  (foreach item perfis
    (setq solidos (cons (mesa:extrudar (car item) (cdr item)) solidos))
  )

  ;; 3) Uniao em um unico solido
  (setq selecao (ssadd))
  (foreach item solidos
    (ssadd item selecao)
  )
  (command "_.UNION" selecao "")

  ;; Apos a uniao, somente um dos cinco solidos continua existindo
  (setq final (vl-remove-if-not 'entget solidos))
  (if (/= (length final) 1)
    (princ "\nAVISO: a uniao nao resultou em um unico solido.")
    (progn
      (setq final (car final))
      (command "_.CHPROP" final "" "_LAyer" camS "")

      ;; 4) Vista isometrica sudoeste
      (setvar "PERSPECTIVE" 0)
      (command "_.-VIEW" "_SWISO")
      (command "_.ZOOM" "_Object" final "")
      (command "_.VSCURRENT" "_Conceptual")

      (princ "\nMesa criada: 1200 x 700 x 750 mm, em um unico solido.")
    )
  )

  (command "_.UNDO" "_End")
  (mesa:restaurar)
  (princ)
)

(princ "\nMESA.lsp carregado. Digite MESA para criar a mesa.")
(princ)