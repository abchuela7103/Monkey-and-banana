;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MONKEY AND BANANA PROBLEM
;;Abigail Castillo
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftemplate estado
   (slot mono-pos)
   (slot caja-pos)
   (slot banana-pos)
   (slot mono-sobre-caja (default no))
   (slot tiene-banana (default no))
   (slot manos-libres (default si)) ;; Nuevo atributo: si el mono tiene las manos libres
)

(deftemplate accion
   (slot descripcion)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Hecho inicial
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deffacts inicio
   (estado
      (mono-pos izquierda)
      (caja-pos derecha)
      (banana-pos centro)
      (mono-sobre-caja no)
      (tiene-banana no)
      (manos-libres si))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Reglas del comportamiento del mono
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;Moverse hacia la caja
(defrule mover-hacia-caja
   ?f <- (estado (mono-pos izquierda)
                 (caja-pos ?pos-caja)
                 (mono-sobre-caja no))
   =>
   (retract ?f)
   (assert (estado
              (mono-pos ?pos-caja)
              (caja-pos ?pos-caja)
              (banana-pos centro)
              (mono-sobre-caja no)
              (tiene-banana no)
              (manos-libres si)))
   (assert (accion (descripcion "El mono camina hacia la caja.")))
)

;;Agarrar la caja si tiene manos libres
(defrule agarrar-caja
   ?f <- (estado (mono-pos ?pos-m)
                 (caja-pos ?pos-m)
                 (mono-sobre-caja no)
                 (manos-libres si))
   =>
   (retract ?f)
   (assert (estado
              (mono-pos ?pos-m)
              (caja-pos ?pos-m)
              (banana-pos centro)
              (mono-sobre-caja no)
              (tiene-banana no)
              (manos-libres no)))
   (assert (accion (descripcion "El mono agarra la caja.")))
)

;;Colocar la caja debajo de la banana
(defrule colocar-caja
   ?f <- (estado (mono-pos ?pos)
                 (caja-pos ?pos)
                 (mono-sobre-caja no)
                 (manos-libres no))
   =>
   (retract ?f)
   (assert (estado
              (mono-pos centro)
              (caja-pos centro)
              (banana-pos centro)
              (mono-sobre-caja no)
              (tiene-banana no)
              (manos-libres si)))
   (assert (accion (descripcion "El mono coloca la caja debajo de la banana.")))
)

;;Subirse a la caja
(defrule subir-caja
   ?f <- (estado (mono-pos centro)
                 (caja-pos centro)
                 (mono-sobre-caja no))
   =>
   (retract ?f)
   (assert (estado
              (mono-pos centro)
              (caja-pos centro)
              (banana-pos centro)
              (mono-sobre-caja si)
              (tiene-banana no)
              (manos-libres si)))
   (assert (accion (descripcion "El mono se sube a la caja.")))
)

;;Agarrar la banana
(defrule agarrar-banana
   ?f <- (estado (mono-pos centro)
                 (caja-pos centro)
                 (mono-sobre-caja si)
                 (tiene-banana no))
   =>
   (retract ?f)
   (assert (estado
              (mono-pos centro)
              (caja-pos centro)
              (banana-pos centro)
              (mono-sobre-caja si)
              (tiene-banana si)
              (manos-libres no)))
   (assert (accion (descripcion "El mono agarra la banana.")))
)

;;Comer la banana
(defrule comer-banana
   ?f <- (estado (tiene-banana si))
   =>
   (assert (accion (descripcion "El mono come la banana. ¡Objetivo logrado!")))
   (printout t crlf "===== PLAN COMPLETADO =====" crlf)
   (printout t "El mono ha comido la banana." crlf)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Regla final: mostrar el plan completo
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule mostrar-plan
   (declare (salience -10))
   =>
   (printout t crlf "===== PLAN DE ACCIONES =====" crlf)
   (do-for-all-facts ((?a accion)) TRUE
      (printout t "- " (fact-slot-value ?a descripcion) crlf))
   (printout t "=============================" crlf)
)

