(load "C:/Users/gonza/quicklisp/setup.lisp")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload :split-sequence))

(in-package :cl-user)
(use-package :split-sequence)

;; ====================================================================
;; 1. BASE DE CONOCIMIENTOS UNIFICADA
;; ====================================================================

;; Aquí he mezclado tu árbol genealógico con el de Los Simpson
;; para que Eliza pueda responder sobre ambos mundos.

(defparameter *padre*
  '((alberto carlos) (alberto karla)
    (pepe rosalinda) (pepe rubi) (pepe irma) (pepe carmen)
    (jose alberto) (jose armando) (jose blaneg)
    (alejandro aria) (alejandro gael)
    (cesar renata) (cesar alison)
    (raul sofia)
    ;; Datos Simpson
    (homero bart) (homero lisa) (homero maggie)
    (abe homero)
    (clancy marge) (clancy patty) (clancy selma)
    (bob ling)))

(defparameter *madre*
  '((rosalinda carlos) (rosalinda karla)
    (rosa rosalinda) (rosa rubi) (rosa irma) (rosa carmen)
    (elia alberto) (elia armando) (elia blaneg)
    (carmen aria) (carmen gael)
    (irma renata) (irma alison)
    (blaneg sofia)
    ;; Datos Simpson
    (marge bart) (marge lisa) (marge maggie)
    (mona homero)
    (jacqueline marge) (jacqueline patty) (jacqueline selma)
    (selma ling)))

(defparameter *esposos*
  '((alejandro carmen) (carmen alejandro)
    (cesar irma) (irma cesar)
    (raul blaneg) (blaneg raul)
    (alberto rosalinda) (rosalinda alberto)
    ;; Datos Simpson
    (homero marge) (marge homero)
    (abe mona) (mona abe)
    (clancy jacqueline) (jacqueline clancy)
    (bob selma) (selma bob)))

;; --- RELACIONES SOCIALES (Simpson) ---
(defparameter *amigos*
  '((homero lenny) (homero carl) (lenny carl)
    (bart milhouse) (lisa janey)
    (marge patty) (marge selma)))

(defparameter *companeros*
  '((homero lenny) (homero carl) (lenny carl)
    (bart milhouse) (bart rafa) (bart nelson)
    (lisa janey) (lisa rafa) (lisa milhouse) (lisa nelson)
    (marge patty) (marge selma)))

(defparameter *vecinos*
  '((bart milhouse) (lisa milhouse)))

;; --- TRABAJO Y SERIE ---
(defparameter *trabajos*
  '((homero planta_nuclear)
    (marge ama_de_casa)
    (bart estudiante)
    (lisa estudiante)
    (maggie bebe)))

(defparameter *info-serie*
  '((nombre los_simpson)
    (estreno |17_diciembre_1989|)
    (temporadas 35)
    (episodios 750)
    (creador matt_groening)
    (cadena fox)
    (genero comedia)
    (pais estados_unidos)
    (ciudad springfield)))

;; ====================================================================
;; 2. FUNCIONES LÓGICAS
;; ====================================================================

(defun padres (x y) (or (member (list x y) *padre* :test #'equal) (member (list x y) *madre* :test #'equal)))
(defun hijo (x y) (padres y x))
(defun padre-de (y x) (member (list y x) *padre* :test #'equal))
(defun madre-de (y x) (member (list y x) *madre* :test #'equal))
(defun hermano (x y)
  (and (not (equal x y))
       (or (some (lambda (p) (and (padres p x) (padres p y))) (mapcar #'first *padre*))
           (some (lambda (m) (and (padres m x) (padres m y))) (mapcar #'first *madre*)))))
(defun hermana (x y) (hermano x y))
(defun abuelo (x y) (some (lambda (z) (padre-de x z) (padres z y)) (mapcar #'second *padre*)))
(defun abuela (x y) (some (lambda (z) (madre-de x z) (padres z y)) (mapcar #'second *madre*)))
(defun nieto (x y) (or (abuelo y x) (abuela y x)))
(defun tio (x y) (some (lambda (z) (and (hermano x z) (padres z y))) (mapcar #'second *padre*)))
(defun tia (x y) (some (lambda (z) (and (hermana x z) (padres z y))) (mapcar #'second *madre*)))
(defun primo (x y)
  (and (not (equal x y))
       (some (lambda (p1) (some (lambda (p2) (and (hermano p1 p2) (padres p1 x) (padres p2 y))) (mapcar #'first *padre*))) (mapcar #'first *padre*))))
(defun esposo (x y) (and (member (list x y) *esposos* :test #'equal) (some (lambda (c) (padre-de x c)) (mapcar #'second *padre*))))
(defun esposa (x y) (and (member (list x y) *esposos* :test #'equal) (some (lambda (c) (madre-de x c)) (mapcar #'second *madre*))))

;; Helpers para listas simétricas y diccionarios
(defun check-sym-rel (x y db)
  (or (member (list x y) db :test #'equal)
      (member (list y x) db :test #'equal)))

(defun amigo-de (x y) (check-sym-rel x y *amigos*))
(defun companero-de (x y) (check-sym-rel x y *companeros*))
(defun vecino-de (x y) (check-sym-rel x y *vecinos*))

(defun trabajo-de (persona)
  (second (assoc persona *trabajos* :test #'equal)))

(defun dato-serie (clave)
  (second (assoc clave *info-serie* :test #'equal)))

;; ====================================================================
;; MÓDULO MÉDICO - SISTEMA EXPERTO
;; ====================================================================

(defparameter *sintomas-confirmados* nil) ;; Memoria dinámica del paciente

(defparameter *base-medica*
  '((gripe
     :sintomas (fiebre dolor_cabeza congestion)
     :riesgo bajo
     :tratamiento "Reposo, hidratacion, paracetamol y aislamiento.")
    
    (alergia
     :sintomas (estornudos picazon_ojos congestion)
     :riesgo bajo
     :tratamiento "Antihistaminicos y evitar el alergeno conocido.")
    
    (migrana
     :sintomas (dolor_cabeza sensibilidad_luz nauseas)
     :riesgo medio
     :tratamiento "Medicacion especifica, ambiente oscuro y tranquilo.")
    
    (resfriado
     :sintomas (estornudos congestion dolor_garganta)
     :riesgo bajo
     :tratamiento "Liquidos calientes, descongestionantes y vitamina C.")
    
    (difteria
     :sintomas (dificultad_respirar dolor_garganta fiebre)
     :riesgo alto
     :tratamiento "Antibioticos, reposo, aislamiento y atencion medica inmediata.")
    
    (escoliosis
     :sintomas (hombros_desiguales dolor_espalda mala_postura)
     :riesgo medio
     :tratamiento "Ejercicios posturales, fisioterapia y en casos severos cirugia.")
    
    (hipermetropia
     :sintomas (vision_borrosa dolor_ojos dolor_cabeza)
     :riesgo bajo
     :tratamiento "Uso de lentes correctivos y revision oftalmologica periodica.")))

;; --- Helpers de Formato ---
(defun sym-to-str (sym)
  (string-downcase (substitute #\Space #\_ (symbol-name sym))))

(defun obtener-todos-sintomas ()
  "Extrae una lista única de todos los síntomas posibles de la BD"
  (remove-duplicates 
   (mapcan (lambda (entry) (copy-list (getf (cdr entry) :sintomas))) 
           *base-medica*)))

(defun sintoma-exclusivo-p (sintoma)
  "Verifica si un síntoma pertenece a una sola enfermedad (Lógica de Prolog)"
  (let ((count 0)
        (enfermedad-detectada nil))
    (dolist (entry *base-medica*)
      (when (member sintoma (getf (cdr entry) :sintomas))
        (incf count)
        (setf enfermedad-detectada (car entry))))
    (if (= count 1) enfermedad-detectada nil)))

(defun calcular-probabilidad (enfermedad sintomas-paciente)
  "Calcula % de coincidencia: (Síntomas coincidentes / Total síntomas enfermedad)"
  (let* ((datos (cdr (assoc enfermedad *base-medica*)))
         (sintomas-enf (getf datos :sintomas))
         (total (length sintomas-enf))
         (coincidencias (count-if (lambda (s) (member s sintomas-paciente)) sintomas-enf)))
    (if (> total 0)
        (* (/ coincidencias total) 100.0)
        0)))

(defun determinar-severidad (coincidencias)
  (cond ((>= coincidencias 3) "Severa")
        ((= coincidencias 2) "Moderada")
        (t "Leve")))

(defun generar-recomendacion (riesgo)
  (case riesgo
    (alto "RIESGO ALTO. Requiere atencion medica inmediata.")
    (medio "Riesgo Medio. Consulta a tu medico pronto.")
    (bajo "Riesgo Bajo. Sigue los cuidados habituales.")
    (t "Consulta a un medico.")))

;; --- FUNCIÓN PRINCIPAL DEL DOCTOR ---
(defun ejecutar-diagnostico ()
  (setf *sintomas-confirmados* nil) 
  (format t "~%--- INICIANDO DIAGNOSTICO MEDICO ---~%")
  (format t "Responde 'si' o 'no' a los siguientes sintomas.~%~%")
  
  (let ((sintomas-posibles (obtener-todos-sintomas))
        (diagnostico-exclusivo nil))
    
    (loop for s in sintomas-posibles do
         (format t "¿Tienes ~a? (si/no): " (sym-to-str s))
         (force-output)
         (let ((resp (read-line)))
           (when (string-equal (string-trim " " resp) "si")
             (push s *sintomas-confirmados*)
             (let ((excl (sintoma-exclusivo-p s)))
               (when excl
                 (setf diagnostico-exclusivo excl)
                 (return))))))

    (format t "~%==============================================~%")
    (format t "DIAGNOSTICO FINAL~%")

    (if *sintomas-confirmados*
        (format t "Resumen de sintomas: ~{~a~^, ~}~%" 
                (mapcar #'sym-to-str (reverse *sintomas-confirmados*)))
        (format t "No se detectaron sintomas.~%"))

    (if diagnostico-exclusivo
        (mostrar-resultado diagnostico-exclusivo 100.0 t)
        (let ((ranking nil))
          (dolist (entry *base-medica*)
            (let* ((enf (car entry))
                   (prob (calcular-probabilidad enf *sintomas-confirmados*)))
              (when (> prob 0)
                (push (list enf prob) ranking))))
          
          (setf ranking (sort ranking #'> :key #'second))
          
          ;; --- AGREGADO: IMPRIMIR TODAS LAS PROBABILIDADES ---
          (format t "~%Probabilidades por enfermedad:~%")
          (if ranking
              (dolist (r ranking)
                (format t "- ~a: ~,2f%~%" (string-upcase (symbol-name (first r))) (second r)))
              (format t "- Ninguna coincidencia.~%"))
          (format t "----------------------------------------------~%")
          ;; ----------------------------------------------------

          (if ranking
              (let ((ganador (first (first ranking)))
                    (score (second (first ranking))))
                (mostrar-resultado ganador score nil))
              (format t "No pude determinar una enfermedad con los sintomas dados.~%"))))))

(defun mostrar-resultado (enfermedad probabilidad es-exclusivo)
  (let* ((datos (cdr (assoc enfermedad *base-medica*)))
         (tratamiento (getf datos :tratamiento))
         (riesgo (getf datos :riesgo))
         (sintomas-enf (getf datos :sintomas))
         (coincidencias (count-if (lambda (s) (member s *sintomas-confirmados*)) sintomas-enf))
         (severidad (determinar-severidad coincidencias)))

    (if es-exclusivo
        (format t "Detectado por SINTOMA EXCLUSIVO.~%")
        (format t "Probabilidad calculada: ~,2f%~%" probabilidad))
    
    (format t "Enfermedad: ~a~%" (string-upcase (symbol-name enfermedad)))
    (format t "Severidad : ~a~%" severidad)
    (format t "Recomendacion: ~a~%" (generar-recomendacion riesgo))
    (format t "TRATAMIENTO: ~a~%" tratamiento)
    (format t "==============================================~%~%")
    
    ;; Retorno necesario
    (list "Diagnostico" "completado.")))

;; ====================================================================
;; 3. MOTOR DE PROCESAMIENTO
;; ====================================================================

(defparameter *punct-chars* ".,;:()?!\"'")

(defun clean-and-tokenize (line)
  (let* ((lower (string-downcase line))
         (clean (coerce
                 (map 'string (lambda (c)
                                (if (search (string c) *punct-chars*) #\Space c))
                      lower)
                 'string)))
    (remove "" (split-sequence:split-sequence #\Space clean))))

(defun element-match-p (templ-el token)
  (cond
    ((null templ-el) t)
    ((and (consp templ-el) (eq (first templ-el) 's))
     (not (null token)))
    ((symbolp templ-el)
     (and token (string-equal (symbol-name templ-el) token)))
    (t nil)))

(defun match-template (stim input)
  (labels ((rec (slist ilist)
             (cond
               ((null slist) t)
               ((null ilist) nil)
               (t
                (let ((se (first slist))
                      (it (first ilist)))
                  (if (element-match-p se it)
                      (rec (rest slist) (rest ilist))
                      nil))))))
    (rec stim input)))

(defun get-token-at (input pos)
  (if (and input (>= pos 0) (< pos (length input)))
      (nth pos input)
      ""))

(defun str-to-sym (str)
  (intern (string-upcase str)))

;; --- Resolvers ---

(defun solve-family-query (indices input)
  (let* ((p1-str (get-token-at input (nth 0 indices))) 
         (rel-str (get-token-at input (nth 1 indices))) 
         (p2-str (get-token-at input (nth 2 indices))) 
         (p1 (str-to-sym p1-str))
         (p2 (str-to-sym p2-str))
         (result nil))
    
    (cond
      ((string= rel-str "padre") (setf result (padre-de p1 p2)))
      ((string= rel-str "madre") (setf result (madre-de p1 p2)))
      ((string= rel-str "hijo")  (setf result (hijo p1 p2)))
      ((string= rel-str "hija")  (setf result (hijo p1 p2)))
      ((string= rel-str "hermano") (setf result (hermano p1 p2)))
      ((string= rel-str "hermana") (setf result (hermana p1 p2)))
      ((string= rel-str "abuelo") (setf result (abuelo p1 p2)))
      ((string= rel-str "abuela") (setf result (abuela p1 p2)))
      ((string= rel-str "tio") (setf result (tio p1 p2)))
      ((string= rel-str "tia") (setf result (tia p1 p2)))
      ((string= rel-str "primo") (setf result (primo p1 p2)))
      ((string= rel-str "esposo") (setf result (esposo p1 p2)))
      ((string= rel-str "esposa") (setf result (esposa p1 p2)))
      ;; Agregamos aqui las sociales para aprovechar la estructura
      ((string= rel-str "amigo") (setf result (amigo-de p1 p2)))
      ((string= rel-str "companero") (setf result (companero-de p1 p2)))
      ((string= rel-str "vecino") (setf result (vecino-de p1 p2)))
      (t (return-from solve-family-query (list "No" "conozco" "esa" "relacion."))))

    (if result
        (list "Si," p1-str "es" rel-str "de" p2-str)
        (list "No," p1-str "no" "es" rel-str "de" p2-str))))

(defun solve-job-query (indices input)
  (let* ((p1-str (get-token-at input (nth 0 indices)))
         (p1 (str-to-sym p1-str))
         (job (trabajo-de p1)))
    (if job
        (list p1-str "trabaja" "como" (string-downcase (symbol-name job)))
        (list "No" "se" "en" "que" "trabaja" p1-str))))

(defun solve-trivia-query (indices input)
  (let* ((k-str (get-token-at input (nth 0 indices))) ;; Ej: "creador", "genero"
         (key (str-to-sym k-str))
         (val (dato-serie key)))
    (if val
        (list "El" k-str "de" "los" "simpson" "es" (string-downcase (symbol-name val)))
        (list "No" "tengo" "datos" "sobre" k-str))))  

(defun build-response-from-resp (resp indices input)
  (mapcan
   (lambda (e)
     (cond
       ((integerp e)
        (let* ((idx (nth e indices))
               (tok (get-token-at input idx)))
          (list tok)))
       ((symbolp e) (list (symbol-name e)))
       ((stringp e) (list e))
       (t (list (princ-to-string e)))))
   resp))

;; --- MANEJADOR DE BANDERAS ACTUALIZADO ---
(defun handle-flag (flag indices input)
  (case flag
    (flagFam  (solve-family-query indices input))
    (flagJob  (solve-job-query indices input))
    (flagInfo (solve-trivia-query indices input))
    (flagDoctor (ejecutar-diagnostico)) ;; <--- ESTO ES CRUCIAL
    (flagLike (let ((arg (and indices (get-token-at input (first indices))))) 
                (list "No" "estoy" "segura" "si" "me" "gustan" arg)))
    (flagDo   (let ((arg (and indices (get-token-at input (first indices)))))
                (list "A" "veces" "soy" arg)))
    (flagIs   (let ((arg (and indices (get-token-at input (first indices)))))
                (list "Yo" "soy" "un" arg)))
    (flagEres (let ((arg (and indices (get-token-at input (first indices)))))
                (list "Si," "tu" "eres" arg)))
    (t        (list "Por" "favor" "explica" "mas"))))

;; ====================================================================
;; 4. PLANTILLAS Y GRAMÁTICA
;; ====================================================================

(defparameter *templates*
  (list

  (list (list 'me 'siento 'mal)
         (list 'flagDoctor) nil)

   (list (list 'tengo 'sintomas)
         (list 'flagDoctor) nil)

   (list (list 'estoy 'enfermo)
         (list 'flagDoctor) nil)
   
   (list (list 'ayudame 'doctor)
         (list 'flagDoctor) nil)

   ;; --- CONSULTAS DE TRABAJO (NUEVO) ---
   ;; "En que trabaja Homero"
   (list (list 'en 'que 'trabaja (list 's))
         (list 'flagJob)
         (list 3)) ;; Índice del nombre

   ;; --- CONSULTAS DE SERIE (NUEVO) ---
   ;; "Quien es el creador de la serie"
   (list (list 'quien 'es 'el (list 's) 'de 'la 'serie)
         (list 'flagInfo)
         (list 3)) ;; Índice de "creador"
   
   ;; "Cual es el genero de la serie"
   (list (list 'cual 'es 'el (list 's) 'de 'la 'serie)
         (list 'flagInfo)
         (list 3))

   ;; "Cual es el pais de origen" (simplificado)
   (list (list 'cual 'es 'el (list 's))
         (list 'flagInfo)
         (list 3))

   ;; --- CONSULTAS FAMILIARES / SOCIALES ---
   ;; Ej: "Carlos es hijo de Alberto" o "Bart es amigo de Milhouse"
   (list (list (list 's) 'es (list 's) 'de (list 's))
         (list 'flagFam)
         (list 0 2 4)) ;; Persona1, Relación, Persona2

   ;; Ej: "Es Carlos hijo de Alberto"
   (list (list 'es (list 's) (list 's) 'de (list 's))
         (list 'flagFam)
         (list 1 2 4))

   ;; --- SALUDOS ---
   (list (list 'buenos 'dias)
         (list "Buenos" "dias" "como" "estas" "?") nil)

   (list (list 'buenas 'tardes)
         (list "Buenas" "tardes" "como" "estas" "?") nil)

    (list (list 'hola)
         (list "Hola" "como" "estas" "?") nil)

      (list (list 'hola 'eliza)
         (list "Hola" "como" "estas" "?") nil)

     (list (list 'hola (list 's))
         (list "Hola" "como" "estas" "tu" "?")
         nil)

   (list (list 'hola 'eliza 'soy (list 's))
         (list "Hola" 0 "como" "estas" "?") 
         (list 3))

   ;; --- ESTADOS DE ANIMO ---
   (list (list 'bien)
         (list "Me" "alegro") nil)

   (list (list 'mal)
         (list "Lamento" "que" "te" "sientas" "asi," "por" "que" "te" "sientes" "mal" "?") nil)

   (list (list 'me 'siento 'mal)
         (list "Por" "que" "?") nil)

   (list (list 'me 'siento 'triste)
         (list "Quieres" "contarme" "que" "te" "hace" "sentirte" "asi" "?") nil)

   ;; --- CONVERSACION GENERAL ---
   (list (list 'como 'estas)
         (list "Estoy" "bien" "gracias" "y" "tu" "?") nil)

   (list (list 'quien 'eres)
         (list "Soy" "Eliza" "y" "conozco" "a" "Los" "Simpson" "y" "tu" "arbol" "genealogico.") nil)

   ;; --- DESPEDIDAS ---
   (list (list 'adios)
         (list "Adios") nil)

   (list (list 'bye)
         (list "Bye") nil)

   ;; --- FALLBACK ---
   (list nil
          (list "Por" "favor" "explica" "un" "poco" "mas" ".") nil)))

(defun find-matching-template (input)
  (find-if (lambda (tpl)
             (let ((stim (first tpl)))
               (if (null stim) t (match-template stim input))))
           *templates*))

(defun respond-to (input)
  (let ((tpl (find-matching-template input)))
    (let ((resp (second tpl))
          (indices (third tpl)))
      (if (and (symbolp (first resp))
               (member (first resp) '(flagLike flagDo flagIs flagEres flagFam flagJob flagInfo flagDoctor)))
          (format t "~{~a~^ ~}~%" (handle-flag (first resp) indices input))
          (format t "~{~a~^ ~}~%"
                  (build-response-from-resp resp indices input))))))

(defun eliza-loop ()
  (format t "Hola, soy Eliza.~%Preguntame sobre tu familia o Los Simpson.~%Escribe 'adios' para salir:~%")
  (loop
     (format t "~%> ")
     (let* ((line (read-line *query-io* nil nil)))
       (when (null line) (return))
       (let ((tokens (clean-and-tokenize line)))
         (cond
           ((or (string= (first tokens) "adios")
                (string= (first tokens) "bye"))
            (format t "Adios, espero haberte ayudado.~%")
            (return))
           (t (respond-to tokens)))))))

;; Llamada final
(eliza-loop)