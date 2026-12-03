#lang eopl

; -----------------------------------------  Integrantes --------------------------------------------------
;; Jean Carlo Sanchez Parra - 202610123
;; Jean Carlo Castañeda Trujillo - 202610106
;; Andres Mauricio Muñoz Garcia - 202610104
;; (Agregar los demás integrantes del grupo LogicFusion)

; =========================================================================================================
; 1. ESPECIFICACIÓN LÉXICA (Adaptada del Taller 3 para LogicFusion)
; =========================================================================================================

(define scanner-logicfusion
  '((white-sp
     (whitespace) skip)
    (comment
     ("%" (arbno (not #\newline))) skip)
    
    ;; Cadenas delimitadas por comillas dobles (permite espacios y caracteres internos)
    (cadena-lit
     ("\"" (arbno (not #\")) "\"") string)
    
    ;; Números enteros y flotantes sin signo; el menos se reconoce en la gramática
    (numero
     (digit (arbno digit)) number)
    (numero
     (digit (arbno digit) "." digit (arbno digit)) number)
    
    ;; Identificadores: comienzan con letra, seguidos de letras, dígitos, '_' o '?' (ej. docente?)
    (identificador
     (letter (arbno (or letter digit "_" "?"))) symbol)))


; =========================================================================================================
; 2. ESPECIFICACIÓN GRAMATICAL (Factorizada LL(1) para SLLGEN)
; =========================================================================================================

(define grammar-logicfusion
  '(;; Estructura principal del programa
    (programa
     ("GLOBALS" "{" (arbno declaracion) "}"
      "PROGRAM" "{" "proc" "main" "(" ")" "{" expresion "}" "}")
     un-programa)

    ;; Declaración de variables mutables e inmutables (const)y procedimientos (proc)
    (declaracion
     (tipo-dato identificador "=" expresion ";")
     decl-var)
    
    (declaracion
     ("const" tipo-dato identificador "=" expresion ";")
     decl-const)

    ;; Declaración de funciones/procedimientos (soportan recursión por defecto)
    (declaracion
     ("proc" identificador "=" "lambda" "(" (separated-list parametro ",") ")" "{" expresion "}")
     decl-proc)

    ;; Parámetros tipados para las funciones
    (parametro
     (tipo-dato identificador)
     un-parametro)

    ;; Tipos de datos primitivos (y espacio listo para sat / compuestos)
    (tipo-dato ("int") tipo-int)
    (tipo-dato ("float") tipo-float)
    (tipo-dato ("string") tipo-string)
    (tipo-dato ("bool") tipo-bool)
    (tipo-dato ("void") tipo-void)
    (tipo-dato ("sat") tipo-sat)

    ;; La asignación y el return tienen menor precedencia que las operaciones.
    (expresion ("return" expresion) return-exp)
    (expresion (comparacion resto-asignacion) operacion-exp)
    (resto-asignacion () sin-asignacion)
    (resto-asignacion ("->" expresion) con-asignacion)

    ;; Comparaciones.
    (comparacion (suma resto-comparacion) comparacion-exp)
    (resto-comparacion () sin-comparacion)
    (resto-comparacion (operador-rel suma) con-comparacion)
    (operador-rel ("==") igual-op)
    (operador-rel ("!=") distinto-op)
    (operador-rel (">") mayor-op)
    (operador-rel ("<") menor-op)
    (operador-rel (">=") mayor-igual-op)
    (operador-rel ("<=") menor-igual-op)

    ;; Suma, resta, multiplicación y división.
    (suma (producto (arbno operador-suma producto)) suma-exp)
    (operador-suma ("+") mas-op)
    (operador-suma ("-") menos-op)
    (producto (factor (arbno operador-producto factor)) producto-exp)
    (operador-producto ("*") mult-op)
    (operador-producto ("/") div-op)

    ;; Expresiones base.
    (factor (numero) numero-lit)
    (factor (cadena-lit) texto-lit)
    (factor ("True") bool-true)
    (factor ("False") bool-false)
    (factor ("-" factor) negativo-exp)
    (factor ("(" expresion ")") agrupacion-exp)

    ;; Lectura de variable o llamada a procedimiento.
    (factor (identificador continuacion-id) id-o-llamada-exp)
    (continuacion-id () sin-llamada)
    (continuacion-id ("(" (separated-list expresion ",") ")") con-llamada)

    (factor ("print" "(" (separated-list expresion ",") ")") print-exp)

    ;; Condicional if-else.
    (factor ("if" "(" expresion ")" cuerpo-control "else" cuerpo-control)
            if-exp)

    ;; Switch.
    (factor ("switch" expresion "{" caso-switch (arbno caso-switch)
             "default" ":" cuerpo-control "}") switch-exp)
    (caso-switch ("case" expresion ":" cuerpo-control) un-caso-switch)

    ;; Ciclo while.
    (factor ("while" "(" expresion ")" cuerpo-control) while-exp)

    ;; Ciclo for.
    (factor
     ("for" "(" expresion ";" expresion ";" expresion ")" cuerpo-control)
     for-exp)

    ;; Cuerpo de control.
    (cuerpo-control ("{" expresion resto-cuerpo-control "}") un-cuerpo-control)
    (resto-cuerpo-control () fin-cuerpo-control)
    (resto-cuerpo-control (";" despues-separador) separador-control)
    (despues-separador () fin-con-separador)
    (despues-separador (expresion resto-cuerpo-control) siguiente-exp-control)

    ;; Punto 2.3: instancias SAT en FNC y primitiva solve.
    (factor (instancia-sat) sat-exp)
    (factor ("solve" "(" expresion ")") solve-exp)

    (instancia-sat
     ("FNC" numero "(" clausula-sat (arbno "and" clausula-sat) ")")
     una-instancia-sat)
    (clausula-sat
     ("(" literal-sat (arbno "or" literal-sat) ")")
     una-clausula-sat)
    (literal-sat (numero) literal-positivo)
    (literal-sat ("-" numero) literal-negativo)

    ;; Secuenciación.
    (factor
     ("BLOCK" "{" expresion ";" (arbno expresion ";") "}")
     block-exp)

    (factor
     ("LOCALS" "{" declaracion (arbno declaracion) "}"
               "{" expresion ";" (arbno expresion ";") "}")
     locals-exp)))


; =========================================================================================================
; 3. SLLGEN: DATATYPES, PARSER Y SCANNER
; =========================================================================================================

(sllgen:make-define-datatypes scanner-logicfusion grammar-logicfusion)

(define show-the-datatypes
  (lambda () (sllgen:list-define-datatypes scanner-logicfusion grammar-logicfusion)))

(define scan&parse
  (sllgen:make-string-parser scanner-logicfusion grammar-logicfusion))

(define just-scan
  (sllgen:make-string-scanner scanner-logicfusion grammar-logicfusion))

(define interpretador
  (sllgen:make-rep-loop "LogicFusion> "
    (lambda (pgm) (eval-program pgm))
    (sllgen:make-stream-parser
      scanner-logicfusion
      grammar-logicfusion)))


; =========================================================================================================
; 4. CELDAS MUTABLES, AMBIENTES Y VALIDACIÓN PARCIAL DE TIPOS
; =========================================================================================================

(define scheme-value? (lambda (v) #t))

;; Tipo de dato para valores de procedimiento (Clausuras)
(define-datatype procval procval?
  (cerradura
   (params (list-of parametro?))
   (cuerpo expresion?)
   (amb environment?)))

;; Punto 2.3: valor expresado para instancias SAT.
;; Cada clausula es una lista de enteros: positivo = variable, negativo = negacion.
(define-datatype valor-sat valor-sat?
  (sat-fnc
   (num-vars integer?)
   (clausulas (list-of (list-of integer?)))))

;; Cada variable en el ambiente almacena su tipo declarado, si es constante y una referencia (vector 1)
(define-datatype celda celda?
  (una-celda
   (tipo tipo-dato?)
   (constante? boolean?)
   (ref vector?)))

;; Limpia las comillas que incluye el token string de SLLGEN
(define limpiar-cadena
  (lambda (str)
    (substring str 1 (- (string-length str) 1))))

;; Verifica si un valor evaluado coincide con el tipo-dato declarado
(define tipo-valido?
  (lambda (tipo val)
    (cases tipo-dato tipo
      (tipo-void () #t) ; void acepta cualquier valor sin restricción
      (tipo-int () (and (integer? val) (exact? val)))
      (tipo-float () (and (real? val) (not (and (integer? val) (exact? val)))))
      (tipo-string () (string? val))
      (tipo-bool () (boolean? val))
      (tipo-sat () #t)))) ; Se validará al integrar el punto 2.3 (FNC)

;; Construye una celda validando el tipo inicial
(define crear-celda
  (lambda (id tipo constante? val)
    (if (tipo-valido? tipo val)
        (una-celda tipo constante? (vector val))
        (eopl:error 'validacion-tipos
                    "Error de tipo al declarar '~s': se esperaba ~s pero se recibió ~s"
                    id tipo val))))

;; Actualiza el valor de una celda existente (para usar con ->)
(define asignar-celda!
  (lambda (id cel nuevo-val)
    (cases celda cel
      (una-celda (tipo constante? ref)
                 (cond
                   (constante?
                    (eopl:error 'mutabilidad
                                "Error: no se puede modificar la constante '~s'" id))
                   ((not (tipo-valido? tipo nuevo-val))
                    (eopl:error 'validacion-tipos
                                "Error de tipo al modificar '~s': se esperaba ~s pero se recibió ~s"
                                id tipo nuevo-val))
                   (else
                    (vector-set! ref 0 nuevo-val)
                    nuevo-val))))))

;; TAD Environment (Reutilizado y adaptado del Taller 3)
(define-datatype environment environment?
  (empty-env-record)
  (extended-env-record
   (syms (list-of symbol?))
   (celdas (list-of celda?))
   (env environment?)))

(define empty-env
  (lambda () (empty-env-record)))

(define extend-env
  (lambda (syms celdas env)
    (extended-env-record syms celdas env)))

;; Busca la celda asociada a un identificador en la cadena de ambientes
(define buscar-celda
  (lambda (sym env)
    (cases environment env
      (empty-env-record ()
                        (eopl:error 'alcance "Error: la variable '~s' no existe en el programa" sym))
      (extended-env-record (syms celdas old-env)
                           (let ((pos (list-find-position sym syms)))
                             (if (number? pos)
                                 (list-ref celdas pos)
                                 (buscar-celda sym old-env)))))))

;; Obtiene el valor desreferenciado de una variable
(define apply-env
  (lambda (env sym)
    (cases celda (buscar-celda sym env)
      (una-celda (tipo constante? ref)
                 (vector-ref ref 0)))))

;; Modifica el valor de una variable existente en el ambiente
(define set-var-env!
  (lambda (env sym nuevo-val)
    (asignar-celda! sym (buscar-celda sym env) nuevo-val)))

(define list-find-position
  (lambda (sym los)
    (list-index (lambda (syml) (eqv? syml sym)) los)))

(define list-index
  (lambda (pred ls)
    (cond
      ((null? ls) #f)
      ((pred (car ls)) 0)
      (else (let ((list-index-r (list-index pred (cdr ls))))
              (if (number? list-index-r)
                  (+ list-index-r 1)
                  #f))))))


; =========================================================================================================
; 5. EVALUADOR DE PROGRAMA, DECLARACIONES Y EXPRESIONES
; =========================================================================================================

;; Evalúa una secuencia no vacía de expresiones y retorna el valor de la última
(define eval-secuencia
  (lambda (primera-exp resto-exps env)
    (let ((val (eval-expression primera-exp env)))
      (if (null? resto-exps)
          val
          (eval-secuencia (car resto-exps) (cdr resto-exps) env)))))

;; Construye las celdas de los argumentos validando sus tipos y aplicando paso por valor
(define construir-celdas-params
  (lambda (params args)
    (cond
      ((and (null? params) (null? args)) '())
      ((or (null? params) (null? args))
       (eopl:error 'apply-procedure
                   "Error de aridad: cantidad incorrecta de argumentos en llamada a función"))
      (else
       (cases parametro (car params)
         (un-parametro (tipo id)
                       (cons (crear-celda id tipo #f (car args))
                             (construir-celdas-params (cdr params) (cdr args)))))))))

(define extraer-ids-params
  (lambda (params)
    (map (lambda (p)
           (cases parametro p
             (un-parametro (tipo id) id)))
         params)))

;; Aplica un procedimiento (clausura) a una lista de valores evaluados
(define apply-procedure
  (lambda (proc args)
    (if (procval? proc)
        (cases procval proc
          (cerradura (params cuerpo amb)
                     (let* ((ids (extraer-ids-params params))
                            (celdas-args (construir-celdas-params params args))
                            (nuevo-amb (extend-env ids celdas-args amb)))
                       (eval-expression cuerpo nuevo-amb))))
        (eopl:error 'apply-procedure
                    "Error: se intentó invocar '~s', que no es un procedimiento" proc))))

(define eval-declaraciones
  (lambda (decls env)
    (if (null? decls)
        env
        (let* ((decl (car decls))
               (nuevo-env
                (cases declaracion decl
                  (decl-var (tipo id exp)
                            (let* ((val (eval-expression exp env))
                                   (cel (crear-celda id tipo #f val)))
                              (extend-env (list id) (list cel) env)))
                  (decl-const (tipo id exp)
                              (let* ((val (eval-expression exp env))
                                     (cel (crear-celda id tipo #t val)))
                                (extend-env (list id) (list cel) env)))
                  (decl-proc (id params cuerpo)
                             (let* ((cel-proc (una-celda (tipo-void) #t (vector 'placeholder)))
                                    (env-con-proc (extend-env (list id) (list cel-proc) env))
                                    (clausura (cerradura params cuerpo env-con-proc)))
                               (vector-set! (cases celda cel-proc
                                              (una-celda (t c ref) ref))
                                            0
                                            clausura)
                               env-con-proc)))))
          (eval-declaraciones (cdr decls) nuevo-env)))))

(define eval-program
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls-globales exp-main)
                   (let ((global-env (eval-declaraciones decls-globales (empty-env))))
                     (eval-expression exp-main global-env))))))

(define id-asignable
  (lambda (comp)
    (cases comparacion comp
      (comparacion-exp (sum resto)
        (cases resto-comparacion resto
          (sin-comparacion ()
            (cases suma sum
              (suma-exp (prod ops prods)
                (if (null? ops)
                    (cases producto prod
                      (producto-exp (fac ops2 facs)
                        (if (null? ops2)
                            (cases factor fac
                              (id-o-llamada-exp (id cont)
                                (cases continuacion-id cont
                                  (sin-llamada () id)
                                  (con-llamada (args) #f)))
                              (else #f))
                            #f)))
                    #f))))
          (con-comparacion (op derecha) #f))))))

(define eval-expression
  (lambda (exp env)
    (cases expresion exp
      (return-exp (exp-ret) (eval-expression exp-ret env))
      (operacion-exp (comp resto)
        (cases resto-asignacion resto
          (sin-asignacion () (eval-comparacion comp env))
          (con-asignacion (exp-val)
            (let ((id (id-asignable comp)))
              (if id
                  (set-var-env! env id (eval-expression exp-val env))
                  (eopl:error 'asignacion
                              "El lado izquierdo de -> debe ser una variable")))))))))

(define eval-operaciones
  (lambda (acumulado ops restantes env evaluar aplicar)
    (if (null? ops)
        acumulado
        (let* ((derecho (evaluar (car restantes) env))
               (resultado (aplicar (car ops) acumulado derecho)))
          (eval-operaciones resultado (cdr ops) (cdr restantes)
                            env evaluar aplicar)))))

(define validar-numeros
  (lambda (a b)
    (if (and (real? a) (real? b))
        #t
        (eopl:error 'aritmetica "Se esperaban dos números: ~s y ~s" a b))))

(define aplicar-suma
  (lambda (op a b)
    (begin
      (validar-numeros a b)
      (cases operador-suma op
        (mas-op () (+ a b))
        (menos-op () (- a b))))))

(define aplicar-producto
  (lambda (op a b)
    (begin
      (validar-numeros a b)
      (cases operador-producto op
        (mult-op () (* a b))
        (div-op ()
          (if (zero? b)
              (eopl:error 'aritmetica "División por cero")
              (let ((r (/ a b)))
                (if (and (exact? r) (not (integer? r)))
                    (* 1.0 r)
                    r))))))))

(define eval-suma
  (lambda (exp env)
    (cases suma exp
      (suma-exp (primero ops restantes)
        (eval-operaciones (eval-producto primero env) ops restantes
                          env eval-producto aplicar-suma)))))

(define eval-producto
  (lambda (exp env)
    (cases producto exp
      (producto-exp (primero ops restantes)
        (eval-operaciones (eval-factor primero env) ops restantes
                          env eval-factor aplicar-producto)))))

(define aplicar-relacional
  (lambda (op a b)
    (cond
      ((and (boolean? a) (boolean? b))
       (aplicar-relacional op (if a 1 0) (if b 1 0)))
      ((and (real? a) (real? b))
       (cases operador-rel op
         (igual-op () (= a b))
         (distinto-op () (not (= a b)))
         (mayor-op () (> a b))
         (menor-op () (< a b))
         (mayor-igual-op () (>= a b))
         (menor-igual-op () (<= a b))))
      (else (eopl:error 'relacional
                        "Se esperaban dos números o dos booleanos: ~s y ~s" a b)))))

(define eval-comparacion
  (lambda (exp env)
    (cases comparacion exp
      (comparacion-exp (izquierda resto)
        (let ((a (eval-suma izquierda env)))
          (cases resto-comparacion resto
            (sin-comparacion () a)
            (con-comparacion (op derecha)
              (aplicar-relacional op a (eval-suma derecha env)))))))))

(define condicion-verdadera?
  (lambda (valor)
    (cond
      ((boolean? valor) valor)
      ((real? valor) (not (zero? valor)))
      (else
       (eopl:error 'condicion
                   "Se esperaba un booleano o numero: ~s"
                   valor)))))

(define eval-cuerpo-control
  (lambda (cuerpo env)
    (cases cuerpo-control cuerpo
      (un-cuerpo-control (primera resto)
        (eval-resto-cuerpo-control resto
                                   (eval-expression primera env)
                                   env)))))

(define eval-resto-cuerpo-control
  (lambda (resto valor env)
    (cases resto-cuerpo-control resto
      (fin-cuerpo-control () valor)
      (separador-control (siguiente)
        (cases despues-separador siguiente
          (fin-con-separador () valor)
          (siguiente-exp-control (exp resto-exp)
            (eval-resto-cuerpo-control resto-exp
                                       (eval-expression exp env)
                                       env)))))))

(define coinciden-switch?
  (lambda (a b)
    (cond
      ((and (string? a) (string? b)) (string=? a b))
      ((and (real? a) (real? b)) (aplicar-relacional (igual-op) a b))
      ((and (boolean? a) (boolean? b)) (aplicar-relacional (igual-op) a b))
      (else #f))))

(define eval-casos-switch
  (lambda (valor casos defecto env)
    (if (null? casos)
        (eval-cuerpo-control defecto env)
        (cases caso-switch (car casos)
          (un-caso-switch (exp-caso cuerpo)
            (if (coinciden-switch? valor (eval-expression exp-caso env))
                (eval-cuerpo-control cuerpo env)
                (eval-casos-switch valor (cdr casos) defecto env)))))))

(define eval-while
  (lambda (condicion cuerpo env ultimo)
    (if (condicion-verdadera?
          (eval-expression condicion env))
        (eval-while condicion
                    cuerpo
                    env
                    (eval-cuerpo-control cuerpo env))
        ultimo)))

(define eval-for
  (lambda (condicion actualizacion cuerpo env ultimo)
    (if (condicion-verdadera?
          (eval-expression condicion env))
        (let ((valor (eval-cuerpo-control cuerpo env)))
          (begin
            (eval-expression actualizacion env)
            (eval-for condicion actualizacion cuerpo env valor)))
        ultimo)))

;; ----------------------------- Punto 2.3: Instancias SAT -----------------------------

(define entero-positivo?
  (lambda (n)
    (and (integer? n) (exact? n) (> n 0))))

;; Verifica que el indice de una variable este entre 1 y n
(define validar-indice
  (lambda (indice n)
    (if (and (entero-positivo? indice) (<= indice n))
        indice
        (eopl:error 'sat
                    "Error: indice de variable ~s fuera del rango 1..~s" indice n))))

;; Convierte un literal del arbol sintactico en un entero con signo
(define literal->entero
  (lambda (lit n)
    (cases literal-sat lit
      (literal-positivo (indice) (validar-indice indice n))
      (literal-negativo (indice) (- (validar-indice indice n))))))

(define clausula->lista
  (lambda (clausula n)
    (cases clausula-sat clausula
      (una-clausula-sat (primero resto)
        (map (lambda (lit) (literal->entero lit n))
             (cons primero resto))))))

;; Construye el valor SAT a partir del arbol sintactico
(define construir-sat
  (lambda (instancia)
    (cases instancia-sat instancia
      (una-instancia-sat (n primera resto)
        (if (entero-positivo? n)
            (sat-fnc n (map (lambda (c) (clausula->lista c n))
                            (cons primera resto)))
            (eopl:error 'sat
                        "Error: el numero de variables debe ser un entero positivo: ~s" n))))))

;; Un literal positivo toma el valor de su variable; uno negativo, el contrario
(define literal-verdadero?
  (lambda (lit asignacion)
    (if (> lit 0)
        (list-ref asignacion (- lit 1))
        (not (list-ref asignacion (- (- lit) 1))))))

;; Una clausula es verdadera si al menos un literal es verdadero (or)
(define clausula-verdadera?
  (lambda (clausula asignacion)
    (cond
      ((null? clausula) #f)
      ((literal-verdadero? (car clausula) asignacion) #t)
      (else (clausula-verdadera? (cdr clausula) asignacion)))))

;; La instancia es verdadera si todas sus clausulas son verdaderas (and)
(define todas-verdaderas?
  (lambda (clausulas asignacion)
    (cond
      ((null? clausulas) #t)
      ((clausula-verdadera? (car clausulas) asignacion)
       (todas-verdaderas? (cdr clausulas) asignacion))
      (else #f))))

;; Busqueda exhaustiva: prueba True y luego False para cada variable.
;; Retorna la primera asignacion que satisface la formula, o #f si no hay ninguna.
(define buscar-asignacion
  (lambda (faltan invertida clausulas)
    (if (zero? faltan)
        (let ((asignacion (reverse invertida)))
          (if (todas-verdaderas? clausulas asignacion)
              asignacion
              #f))
        (let ((con-true (buscar-asignacion (- faltan 1) (cons #t invertida) clausulas)))
          (if con-true
              con-true
              (buscar-asignacion (- faltan 1) (cons #f invertida) clausulas))))))

;; Primitiva solve: solo recibe instancias SAT
(define resolver-sat
  (lambda (val)
    (if (valor-sat? val)
        (cases valor-sat val
          (sat-fnc (n clausulas)
            (let ((asignacion (buscar-asignacion n '() clausulas)))
              (if asignacion
                  (list 'satisfactible asignacion)
                  (list 'insatisfactible '())))))
        (eopl:error 'solve "Error: solve esperaba una instancia SAT y recibió ~s" val))))

(define eval-factor
  (lambda (exp env)
    (cases factor exp
      (numero-lit (num) num)
      (texto-lit (txt) (limpiar-cadena txt))
      (bool-true () #t)
      (bool-false () #f)
      (negativo-exp (fac)
        (let ((v (eval-factor fac env)))
          (if (real? v)
              (- v)
              (eopl:error 'aritmetica "El signo menos requiere un número: ~s" v))))
      (agrupacion-exp (e) (eval-expression e env))
      (if-exp (condicion rama-verdadera rama-falsa)
        (if (condicion-verdadera? (eval-expression condicion env))
            (eval-cuerpo-control rama-verdadera env)
            (eval-cuerpo-control rama-falsa env)))
      (switch-exp (selector primero resto defecto)
        (let ((valor (eval-expression selector env)))
          (eval-casos-switch valor (cons primero resto) defecto env)))
      (while-exp (condicion cuerpo)
        (eval-while condicion cuerpo env 0))
      (for-exp (inicializacion condicion actualizacion cuerpo)
        (begin
          (eval-expression inicializacion env)
          (eval-for condicion actualizacion cuerpo env 0)))
      ;; Punto 2.3
      (sat-exp (instancia) (construir-sat instancia))
      (solve-exp (e) (resolver-sat (eval-expression e env)))
      (print-exp (exps)
                 (let ((vals (map (lambda (e) (eval-expression e env)) exps)))
                   (for-each (lambda (v) (display v) (display " ")) vals)
                   (newline)
                   (if (null? vals) #t (car (reverse vals)))))
      (block-exp (primera resto)
                 (eval-secuencia primera resto env))
      (locals-exp (primera-decl resto-decls primera-exp resto-exps)
                  (let ((local-env (eval-declaraciones (cons primera-decl resto-decls) env)))
                    (eval-secuencia primera-exp resto-exps local-env)))
      (id-o-llamada-exp (id cont)
        (cases continuacion-id cont
          (sin-llamada () (apply-env env id))
          (con-llamada (args-exps)
            (let ((proc (apply-env env id))
                  (args-vals (map (lambda (e) (eval-expression e env)) args-exps)))
              (apply-procedure proc args-vals))))))))

; =========================================================================================================
; 6. PRUEBAS CON SCAN&PARSE (Requisito de la rúbrica)
; =========================================================================================================

;; Prueba 1: Declaraciones válidas de primitivos, const y void -> Debe retornar #t
(eval-program
 (scan&parse
  "GLOBALS {
     int a = 10;
     float pi = 3.1415;
     string nombre = \"Robinson\";
     bool docente? = True;
     void sinTipo = 5;
     const int valor = 100;
   } % End of Globals
   PROGRAM {
     proc main() {
       docente?
     }
   }"))

;; Prueba 2: Mutabilidad de variable normal y cambio de tipo en variable void -> Debe retornar "Ahora soy texto"
(eval-program
 (scan&parse
  "GLOBALS {
     int a = 10;
     void sinTipo = 5;
   }
   PROGRAM {
     proc main() {
       sinTipo -> \"Ahora soy texto\"
     }
   }"))

;; Prueba 3 (Parte Funciones y BLOCK): Definición de procedimiento, paso por valor y secuencia BLOCK
(eval-program
 (scan&parse
  "GLOBALS {
     int a = 10;
     proc identidad = lambda (int x) {
       return BLOCK {
         print(\"Ejecutando funcion identidad con:\", x);
         x;
       }
     }
   }
   PROGRAM {
     proc main() {
       return BLOCK {
         print(\"Bienvenidos a LogicFusion\");
         identidad(a);
       }
     }
   }"))

;; Prueba 4 (Parte LOCALS y Alcance léxico): Sombreado de variable global, mutación local y retorno final
(eval-program
 (scan&parse
  "GLOBALS {
     int base = 10;
     proc calcular = lambda (int altura) {
       return LOCALS {
         int resultado = 0;
         int base = 25;
       } {
         print(\"Primera instruccion en LOCALS\");
         resultado -> altura;
         base;
       }
     }
   }
   PROGRAM {
     proc main() {
       return calcular(50)
     }
   }"))

;; Prueba 5 (Recursión por defecto): Un procedimiento llamando a otro y probando su clausura
(eval-program
 (scan&parse
  "GLOBALS {
     proc eco = lambda (int n) {
       return n
     }
     proc llamarEco = lambda (int x) {
       return eco(x)
     }
   }
   PROGRAM {
     proc main() {
       llamarEco(777)
     }
   }"))

;; Ejemplos de cada producción usando scan&parse (Requisito rúbrica)
(scan&parse "GLOBALS { int x = 1; } PROGRAM { proc main() { x } }")
(scan&parse "GLOBALS { float y = 2.5; } PROGRAM { proc main() { y } }")
(scan&parse "GLOBALS { string s = \"hola\"; } PROGRAM { proc main() { s } }")
(scan&parse "GLOBALS { bool activo? = True; } PROGRAM { proc main() { activo? } }")
(scan&parse "GLOBALS { void v = False; } PROGRAM { proc main() { v } }")
(scan&parse "GLOBALS { const int c = 99; } PROGRAM { proc main() { c } }")
(scan&parse "GLOBALS { proc f = lambda (int a, float b) { return a } } PROGRAM { proc main() { f(1, 2.5) } }")
(scan&parse "GLOBALS { } PROGRAM { proc main() { BLOCK { 1; 2; } } }")
(scan&parse "GLOBALS { } PROGRAM { proc main() { LOCALS { int z = 5; } { z -> 8; z; } } }")


;; Prueba 3 (Descomentar para verificar errores de tipo y mutabilidad):
;; Error de tipo inicial:
;; (eval-program (scan&parse "GLOBALS { int x = \"hola\"; } PROGRAM { proc main() { x } }"))
;; Error al modificar constante:
;; (eval-program (scan&parse "GLOBALS { const int c = 10; } PROGRAM { proc main() { c -> 20 } }"))

;; Pruebas de operaciones aritméticas y relacionales.
(scan&parse "GLOBALS {} PROGRAM { proc main() { 2+3*4 } }")
(scan&parse "GLOBALS {} PROGRAM { proc main() { (2+3)*4-5/2 } }")
(scan&parse "GLOBALS {} PROGRAM { proc main() { -2.5 } }")
(scan&parse "GLOBALS { int x = 0; } PROGRAM { proc main() { x -> 2+3 } }")
(scan&parse "GLOBALS {} PROGRAM { proc main() { 2==2 } }")
(scan&parse "GLOBALS {} PROGRAM { proc main() { 2!=3 } }")
(scan&parse "GLOBALS {} PROGRAM { proc main() { 3>2 } }")
(scan&parse "GLOBALS {} PROGRAM { proc main() { 2<3 } }")
(scan&parse "GLOBALS {} PROGRAM { proc main() { 3>=3 } }")
(scan&parse "GLOBALS {} PROGRAM { proc main() { 2<=3 } }")

(eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { 2+3*4 } }")) ; 14
(eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { (2+3)*4 } }")) ; 20
(eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { 10-3-2 } }")) ; 5
(eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { 8/2/2 } }")) ; 2
(eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { -2.5*2 } }")) ; -5.0
(eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { 5/2 } }")) ; 2.5
(eval-program (scan&parse "GLOBALS { int x = 1; } PROGRAM { proc main() { BLOCK { x -> x+1; x; } } }")) ; 2
(eval-program (scan&parse "GLOBALS { bool b = 2+3>=5; } PROGRAM { proc main() { b } }")) ; #t
(eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { 2!=2 } }")) ; #f
(eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { False<True } }")) ; #t

;; Pruebas negativas: descomentar individualmente.
;; (eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { 1/0 } }"))
;; (eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { True+1 } }"))
;; (eval-program (scan&parse "GLOBALS {} PROGRAM { proc main() { 1+2 -> 3 } }"))
;; (eval-program (scan&parse "GLOBALS { int x = 1; } PROGRAM { proc main() { x -> 5/2 } }"))

;; PRUEBAS DEL CONDICIONAL IF-ELSE & SWITCH

;; Condicional anidado.
(eval-program
 (scan&parse
  "GLOBALS { int edad = 15; }
   PROGRAM { proc main() {
     return if (edad<13) { \"Nino\" } else {
       if (edad<18) { \"Adolescente\" } else { \"Adulto\" }
     }
   } }")) ; "Adolescente"

;; Recursion.
(eval-program
 (scan&parse
  "GLOBALS {
     proc factorial = lambda (int n) {
       return if (n<=1) { 1 } else { n*factorial(n-1) }
     }
   }
   PROGRAM { proc main() { factorial(5) } }")) ; 120

;; Ejemplo de Switch del enunciado.
(eval-program
 (scan&parse
  "GLOBALS { string color = \"rojo\"; }
   PROGRAM { proc main() {
     switch color {
       case \"rojo\": { \"Detente\" }
       case \"amarillo\": { \"Precaucion\" }
       case \"verde\": { \"Sigue\" }
       default: { \"Color desconocido\" }
     }
   } }")) ; "Detente"

;; Ejemplo de ciclo while (Pegar en la consola el contenido depsues de #;).
#;(eval-program
 (scan&parse
  "GLOBALS {
    int contador = 0;
  }
  PROGRAM {
      proc main() {
          return BLOCK {
              while (contador < 5) {
                  print(\"Contador:\", contador);
                  contador -> contador + 1;
              };
              contador;
          }
      }
  }"))

;; Ejemplo de ciclo while (Pegar en la consola el contenido depsues de #;).
#;(eval-program
 (scan&parse
  "GLOBALS {
    int i = 0;
    int suma = 0;
  }
  PROGRAM {
      proc main() {
          return BLOCK {
              for (i -> 1; i <= 5; i -> i+1) {
                  print(\"Iteracion:\", i);
                  suma -> suma+i;
              };
              suma;
          }
      }
  }"))

;; Factorial iterativo usando for.
(eval-program
 (scan&parse
  "GLOBALS {}
   PROGRAM { proc main() {
     return LOCALS {
       int resultado = 1;
       int i = 0;
     } {
       for (i -> 1; i <= 5; i -> i+1) {
         resultado -> resultado*i;
       };
       resultado;
     }
   } }"))

;; ----------------------------- PRUEBAS PUNTO 2.3: SAT -----------------------------

;; Ejemplos de las producciones nuevas con scan&parse
(scan&parse "GLOBALS { sat x = FNC 2 ((1 or -2) and (2)); } PROGRAM { proc main() { x } }")
(scan&parse "GLOBALS {} PROGRAM { proc main() { solve(FNC 1 ((-1))) } }")

;; Ejemplo 1 del enunciado: satisfactible
(eval-program
 (scan&parse
  "GLOBALS {
     sat x = FNC 4 (
       (1 or -2 or 3 or 4) and
       (-2 or 3) and
       (-1 or -2 or -3) and
       (3 or 4) and
       (2)
     );
   }
   PROGRAM { proc main() { return solve(x) } }")) ; (satisfactible (#f #t #t #t))

;; Ejemplo 2 del enunciado: insatisfactible
(eval-program
 (scan&parse
  "GLOBALS { sat x = FNC 2 ((1 or 2) and (-1) and (-2)); }
   PROGRAM { proc main() { return solve(x) } }")) ; (insatisfactible ())

;; Instancia SAT como argumento y como valor de retorno
(eval-program
 (scan&parse
  "GLOBALS {
     proc crear = lambda () { return FNC 2 ((1) and (-2)) }
     proc resolver = lambda (sat s) { return solve(s) }
   }
   PROGRAM { proc main() { resolver(crear()) } }")) ; (satisfactible (#t #f))

;; Guardar el resultado en una variable void y reasignar una variable sat
(eval-program
 (scan&parse
  "GLOBALS { sat x = FNC 1 ((1)); }
   PROGRAM { proc main() {
     LOCALS { void r = 0; } {
       x -> FNC 1 ((1) and (-1));
       r -> solve(x);
       r;
     }
   } }")) ; (insatisfactible ())

