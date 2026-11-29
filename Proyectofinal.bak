#lang eopl

; -----------------------------------------  Integrantes --------------------------------------------------
;; Jean Carlo Sanchez Parra - 202610123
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
    
    ;; Números enteros y flotantes (con y sin signo)
    (numero
     (digit (arbno digit)) number)
    (numero
     ("-" digit (arbno digit)) number)
    (numero
     (digit (arbno digit) "." digit (arbno digit)) number)
    (numero
     ("-" digit (arbno digit) "." digit (arbno digit)) number)
    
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

    ;; Declaración de variables mutables e inmutables (const)
    (declaracion
     (tipo-dato identificador "=" expresion ";")
     decl-var)
    
    (declaracion
     ("const" tipo-dato identificador "=" expresion ";")
     decl-const)

    ;; Tipos de datos primitivos (y espacio listo para sat / compuestos)
    (tipo-dato ("int") tipo-int)
    (tipo-dato ("float") tipo-float)
    (tipo-dato ("string") tipo-string)
    (tipo-dato ("bool") tipo-bool)
    (tipo-dato ("void") tipo-void)
    (tipo-dato ("sat") tipo-sat)

    ;; Expresiones base
    (expresion (numero) numero-lit)
    (expresion (cadena-lit) texto-lit)
    (expresion ("True") bool-true)
    (expresion ("False") bool-false)

    ;; Factorización LL(1) para lectura de variable vs. asignación con '->'
    (expresion (identificador continuacion-id) id-o-asignacion-exp)
    (continuacion-id () sin-asignacion)
    (continuacion-id ("->" expresion) con-asignacion)))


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
                                (extend-env (list id) (list cel) env))))))
          (eval-declaraciones (cdr decls) nuevo-env)))))

(define eval-program
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls-globales exp-main)
                   (let ((global-env (eval-declaraciones decls-globales (empty-env))))
                     (eval-expression exp-main global-env))))))

(define eval-expression
  (lambda (exp env)
    (cases expresion exp
      (numero-lit (num) num)
      (texto-lit (txt) (limpiar-cadena txt))
      (bool-true () #t)
      (bool-false () #f)
      (id-o-asignacion-exp (id cont)
                           (cases continuacion-id cont
                             (sin-asignacion () (apply-env env id))
                             (con-asignacion (exp-val)
                                             (let ((nuevo-val (eval-expression exp-val env)))
                                               (set-var-env! env id nuevo-val))))))))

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

;; Ejemplos de cada producción de la parte 1 usando scan&parse
(scan&parse "GLOBALS { int x = 1; } PROGRAM { proc main() { x } }")
(scan&parse "GLOBALS { float y = 2.5; } PROGRAM { proc main() { y } }")
(scan&parse "GLOBALS { string s = \"hola\"; } PROGRAM { proc main() { s } }")
(scan&parse "GLOBALS { bool activo? = True; } PROGRAM { proc main() { activo? } }")
(scan&parse "GLOBALS { void v = False; } PROGRAM { proc main() { v } }")
(scan&parse "GLOBALS { const int c = 99; } PROGRAM { proc main() { c } }")

;; Prueba 3 (Descomentar para verificar errores de tipo y mutabilidad):
;; Error de tipo inicial:
;; (eval-program (scan&parse "GLOBALS { int x = \"hola\"; } PROGRAM { proc main() { x } }"))
;; Error al modificar constante:
;; (eval-program (scan&parse "GLOBALS { const int c = 10; } PROGRAM { proc main() { c -> 20 } }"))