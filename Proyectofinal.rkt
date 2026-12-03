#lang eopl

; -----------------------------------------  Integrantes --------------------------------------------------
;; Jean Carlo Sanchez Parra - 202610123
;; Jean Carlo Castañeda Trujillo - 202610106
;; Andres Mauricio Muñoz Garcia - 202610104
;; Ronald David Vera Menesez - 202610127

; =========================================================================================================
; 1. ESPECIFICACIÓN LÉXICA 
; =========================================================================================================

(define scanner-logicfusion
  '((white-sp
     (whitespace) skip)
    (comment
     ("%" (arbno (not #\newline))) skip)
    
    
    (cadena-lit
     ("\"" (arbno (not #\")) "\"") string)
    
  
    (numero
     (digit (arbno digit)) number)
    (numero
     (digit (arbno digit) "." digit (arbno digit)) number)
    
   
    (identificador
     (letter (arbno (or letter digit "_" "?"))) symbol)))


; =========================================================================================================
; 2. ESPECIFICACIÓN GRAMATICAL (Factorizada LL(1) para SLLGEN)
; =========================================================================================================

(define grammar-logicfusion
  '(
    (programa
     ("GLOBALS" "{" (arbno declaracion) "}"
      "PROGRAM" "{" "proc" "main" "(" ")" "{" expresion "}" "}")
     un-programa)


    (declaracion
     (tipo-dato identificador "=" expresion ";")
     decl-var)
    
    (declaracion
     ("const" tipo-dato identificador "=" expresion ";")
     decl-const)


    (declaracion
     ("proc" identificador "=" "lambda" "(" (separated-list parametro ",") ")" "{" expresion "}")
     decl-proc)

    (parametro
     (tipo-dato identificador)
     un-parametro)


    (tipo-dato ("int") tipo-int)
    (tipo-dato ("float") tipo-float)
    (tipo-dato ("string") tipo-string)
    (tipo-dato ("bool") tipo-bool)
    (tipo-dato ("void") tipo-void)
    (tipo-dato ("sat") tipo-sat)
    (tipo-dato ("list" "<" tipo-dato ">") tipo-list)
    (tipo-dato ("vector" "<" tipo-dato ">") tipo-vector)
    (tipo-dato ("dict" "<" tipo-dato "," tipo-dato ">") tipo-dict)

 
    (expresion ("return" expresion) return-exp)
    (expresion (disyuncion resto-asignacion) operacion-exp)
    (resto-asignacion () sin-asignacion)
    (resto-asignacion ("->" expresion) con-asignacion)


    (disyuncion (conjuncion (arbno "or" conjuncion)) or-exp)
    (conjuncion (comparacion (arbno "and" comparacion)) and-exp)


    (comparacion (suma resto-comparacion) comparacion-exp)
    (resto-comparacion () sin-comparacion)
    (resto-comparacion (operador-rel suma) con-comparacion)
    (operador-rel ("==") igual-op)
    (operador-rel ("!=") distinto-op)
    (operador-rel ("<>") distinto-op2)
    (operador-rel (">") mayor-op)
    (operador-rel ("<") menor-op)
    (operador-rel (">=") mayor-igual-op)
    (operador-rel ("<=") menor-igual-op)


    (suma (producto (arbno operador-suma producto)) suma-exp)
    (operador-suma ("+") mas-op)
    (operador-suma ("-") menos-op)
    (producto (factor (arbno operador-producto factor)) producto-exp)
    (operador-producto ("*") mult-op)
    (operador-producto ("/") div-op)


    (factor (numero) numero-lit)
    (factor (cadena-lit) texto-lit)
    (factor ("True") bool-true)
    (factor ("False") bool-false)
    (factor ("-" factor) negativo-exp)
    (factor ("not" factor) not-exp)

   
    (factor ("(" expresion resto-parentesis ")") parentesis-exp)
    (resto-parentesis () es-agrupacion)
    (resto-parentesis ("," (separated-list expresion ",")) es-lista-lit)
    (factor ("[" (separated-list expresion ",") "]") vector-lit-exp)
    (factor ("{" (separated-list entrada-dict ",") "}") dict-lit-exp)
    (entrada-dict (expresion ":" expresion) una-entrada-dict)


    (factor ("FNC" "(" expresion "," "[" (separated-list clausula-sat ",") "]" ")") sat-fnc-exp)
    (clausula-sat ("(" (separated-list literal-sat "or") ")") una-clausula-sat)
    (literal-sat (numero) lit-pos)
    (literal-sat ("-" numero) lit-neg)
    (factor ("solve" "(" expresion ")") sat-solve-exp)

    
    (factor (identificador continuacion-id) id-o-llamada-exp)
    (continuacion-id () sin-llamada)
    (continuacion-id ("(" (separated-list expresion ",") ")") con-llamada)

    
    (factor ("print" "(" (separated-list expresion ",") ")") print-exp)

  
    (factor ("longitud" "(" expresion ")") str-longitud-exp)
    (factor ("concatenar" "(" expresion "," expresion ")") str-concatenar-exp)

   
    (factor ("empty") list-empty-exp)
    (factor ("empty?" "(" expresion ")") list-is-empty-exp)
    (factor ("make-list" "(" expresion "," expresion ")") list-make-exp)
    (factor ("list?" "(" expresion ")") list-pred-exp)
    (factor ("head" "(" expresion ")") list-head-exp)
    (factor ("tail" "(" expresion ")") list-tail-exp)
    (factor ("append" "(" expresion "," expresion ")") list-append-exp)
    (factor ("ref-list" "(" expresion "," expresion ")") list-ref-exp)
    (factor ("length" "(" expresion ")") list-length-exp)


    (factor ("vector?" "(" expresion ")") vec-pred-exp)
    (factor ("make-vector" "(" expresion ")") vec-make-exp)
    (factor ("ref-vector" "(" expresion "," expresion ")") vec-ref-exp)
    (factor ("set-vector" "(" expresion "," expresion "," expresion ")") vec-set-exp)
    (factor ("append-vector" "(" expresion "," expresion ")") vec-append-exp)
    (factor ("delete-val-vector" "(" expresion "," expresion ")") vec-delete-exp)
    (factor ("insert-val-vector" "(" expresion "," expresion "," expresion ")") vec-insert-exp)


    (factor ("create-dict" "(" (separated-list expresion ",") ")") dict-create-exp)
    (factor ("dict?" "(" expresion ")") dict-pred-exp)
    (factor ("ref-dict" "(" expresion "," expresion ")") dict-ref-exp)
    (factor ("set-dict" "(" expresion "," expresion "," expresion ")") dict-set-exp)
    (factor ("append-dict" "(" expresion "," expresion "," expresion ")") dict-append-exp)
    (factor ("keys" "(" expresion ")") dict-keys-exp)
    (factor ("keys-dict" "(" expresion ")") dict-keys-dict-exp)
    (factor ("values" "(" expresion ")") dict-values-exp)
    (factor ("values-dict" "(" expresion ")") dict-values-dict-exp)

 
    (factor ("if" "(" expresion ")" cuerpo-control "else" cuerpo-control)
            if-exp)

   
    (factor ("switch" expresion "{" caso-switch (arbno caso-switch)
             "default" ":" cuerpo-control "}") switch-exp)
    (caso-switch ("case" expresion ":" cuerpo-control) un-caso-switch)


    (factor ("while" "(" expresion ")" cuerpo-control) while-exp)

 
    (factor
     ("for" "(" expresion ";" expresion ";" expresion ")" cuerpo-control)
     for-exp)


    (cuerpo-control ("{" expresion resto-cuerpo-control "}") un-cuerpo-control)
    (resto-cuerpo-control () fin-cuerpo-control)
    (resto-cuerpo-control (";" despues-separador) separador-control)
    (despues-separador () fin-con-separador)
    (despues-separador (expresion resto-cuerpo-control) siguiente-exp-control)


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
; 4. CELDAS MUTABLES, LISTAS, AMBIENTES Y VALIDACIÓN PARCIAL DE TIPOS
; =========================================================================================================

(define scheme-value? (lambda (v) #t))

(define-datatype procval procval?
  (cerradura
   (params (list-of parametro?))
   (cuerpo expresion?)
   (amb environment?)))


(define-datatype lf-list lf-list?
  (una-lf-list
   (elems list?)))


(define-datatype lf-vector lf-vector?
  (un-lf-vector
   (elem-tipo tipo-dato?)
   (box vector?)))


(define-datatype lf-dict lf-dict?
  (un-lf-dict
   (clave-tipo tipo-dato?)
   (valor-tipo tipo-dato?)
   (box vector?)))


(define-datatype sat-instance sat-instance?
  (una-sat-instance
   (num-vars integer?)
   (clausulas list?)))


(define-datatype celda celda?
  (una-celda
   (tipo tipo-dato?)
   (constante? boolean?)
   (ref vector?)))


(define limpiar-cadena
  (lambda (str)
    (substring str 1 (- (string-length str) 1))))


(define todos-cumplen-tipo?
  (lambda (tipo elems)
    (cond
      ((null? elems) #t)
      ((tipo-valido? tipo (car elems))
       (todos-cumplen-tipo? tipo (cdr elems)))
      (else #f))))

(define tipo-valido?
  (lambda (tipo val)
    (cases tipo-dato tipo
      (tipo-void () #t)
      (tipo-int () (and (integer? val) (exact? val)))
      (tipo-float () (and (real? val) (not (and (integer? val) (exact? val)))))
      (tipo-string () (string? val))
      (tipo-bool () (boolean? val))
      (tipo-sat () (sat-instance? val))
      (tipo-list (subtipo)
                 (and (lf-list? val)
                      (cases lf-list val
                        (una-lf-list (elems)
                                     (todos-cumplen-tipo? subtipo elems)))))
      (tipo-vector (subtipo)
                   (and (lf-vector? val)
                        (cases lf-vector val
                          (un-lf-vector (t box)
                                        (todos-cumplen-tipo? subtipo (vector->list (vector-ref box 0)))))))
      (tipo-dict (k-tipo v-tipo)
                 (and (lf-dict? val)
                      (cases lf-dict val
                        (un-lf-dict (kt vt box)
                                    (let ((pares (vector-ref box 0)))
                                      (and (todos-cumplen-tipo? k-tipo (map car pares))
                                           (todos-cumplen-tipo? v-tipo (map cdr pares)))))))))))

(define valor-defecto-tipo
  (lambda (tipo)
    (cases tipo-dato tipo
      (tipo-int () 0)
      (tipo-float () 0.0)
      (tipo-string () "")
      (tipo-bool () #f)
      (tipo-void () 0)
      (tipo-sat () (una-sat-instance 0 '()))
      (tipo-list (t) (una-lf-list '()))
      (tipo-vector (t) (un-lf-vector t (vector (vector))))
      (tipo-dict (kt vt) (un-lf-dict kt vt (vector '()))))))

(define adaptar-valor-a-tipo
  (lambda (tipo val)
    (cases tipo-dato tipo
      (tipo-vector (subtipo)
                   (if (lf-vector? val)
                       (cases lf-vector val
                         (un-lf-vector (t-actual box)
                                       (cases tipo-dato t-actual
                                         (tipo-void ()
                                                    (let* ((vec-actual (vector-ref box 0))
                                                           (n (vector-length vec-actual)))
                                                      (if (and (> n 0) (eqv? (vector-ref vec-actual 0) 'sin-inicializar))
                                                          (un-lf-vector subtipo (vector (make-vector n (valor-defecto-tipo subtipo))))
                                                          (un-lf-vector subtipo box))))
                                         (else val))))
                       val))
      (tipo-dict (k-tipo v-tipo)
                 (if (lf-dict? val)
                     (cases lf-dict val
                       (un-lf-dict (kt-actual vt-actual box)
                                   (cases tipo-dato kt-actual
                                     (tipo-void () (un-lf-dict k-tipo v-tipo box))
                                     (else val))))
                     val))
      (else val))))

(define crear-celda
  (lambda (id tipo constante? val-raw)
    (let ((val (adaptar-valor-a-tipo tipo val-raw)))
      (if (tipo-valido? tipo val)
          (una-celda tipo constante? (vector val))
          (eopl:error 'validacion-tipos
                      "Error de tipo al declarar '~s': se esperaba ~s pero se recibió ~s"
                      id tipo val)))))


(define asignar-celda!
  (lambda (id cel nuevo-val-raw)
    (cases celda cel
      (una-celda (tipo constante? ref)
                 (let ((nuevo-val (adaptar-valor-a-tipo tipo nuevo-val-raw)))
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
                      nuevo-val)))))))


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


(define apply-env
  (lambda (env sym)
    (cases celda (buscar-celda sym env)
      (una-celda (tipo constante? ref)
                 (vector-ref ref 0)))))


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
; 4.1 FUNCIONES AUXILIARES PARA LISTAS Y VECTORES
; =========================================================================================================

(define extraer-elems-lista
  (lambda (lst who)
    (if (lf-list? lst)
        (cases lf-list lst
          (una-lf-list (elems) elems))
        (eopl:error who "Se esperaba una lista, pero se recibió: ~s" lst))))

(define tipos-homogeneos-lista?
  (lambda (e1 e2)
    (cond
      ((and (integer? e1) (exact? e1)) (and (integer? e2) (exact? e2)))
      ((and (real? e1) (not (and (integer? e1) (exact? e1))))
       (and (real? e2) (not (and (integer? e2) (exact? e2)))))
      ((string? e1) (string? e2))
      ((boolean? e1) (boolean? e2))
      ((lf-list? e1) (lf-list? e2))
      ((lf-vector? e1) (lf-vector? e2))
      ((lf-dict? e1) (lf-dict? e2))
      ((sat-instance? e1) (sat-instance? e2))
      (else #t))))


(define validar-indice-vector
  (lambda (vec-scheme pos who)
    (if (and (integer? pos) (exact? pos) (>= pos 0) (< pos (vector-length vec-scheme)))
        #t
        (eopl:error who "Índice fuera de rango (~s) para vector de longitud ~s"
                    pos (vector-length vec-scheme)))))

(define vector-insertar-pos
  (lambda (v pos val)
    (let* ((n (vector-length v))
           (nuevo (make-vector (+ n 1) #f)))
      (let loop ((i 0) (j 0))
        (cond
          ((= j (+ n 1)) nuevo)
          ((= j pos)
           (vector-set! nuevo j val)
           (loop i (+ j 1)))
          (else
           (vector-set! nuevo j (vector-ref v i))
           (loop (+ i 1) (+ j 1))))))))

(define vector-eliminar-pos
  (lambda (v pos)
    (let* ((n (vector-length v))
           (nuevo (make-vector (- n 1) #f)))
      (let loop ((i 0) (j 0))
        (cond
          ((= i n) nuevo)
          ((= i pos) (loop (+ i 1) j))
          (else
           (vector-set! nuevo j (vector-ref v i))
           (loop (+ i 1) (+ j 1))))))))


(define clave-valida-dict?
  (lambda (k)
    (or (string? k)
        (number? k)
        (boolean? k)
        (lf-list? k))))

(define dict-actualizar-pares
  (lambda (pares k v)
    (cond
      ((null? pares) (list (cons k v)))
      ((equal? (caar pares) k)
       (cons (cons k v) (cdr pares)))
      (else
       (cons (car pares) (dict-actualizar-pares (cdr pares) k v))))))

(define construir-dict-desde-pares
  (lambda (pares-raw who)
    (let loop ((rest pares-raw) (acum '()))
      (if (null? rest)
          (un-lf-dict (tipo-void) (tipo-void) (vector acum))
          (let ((k (caar rest))
                (v (cdar rest)))
            (if (clave-valida-dict? k)
                (loop (cdr rest) (dict-actualizar-pares acum k v))
                (eopl:error who "Clave inválida (debe ser inmutable: int, float, string, bool o list): ~s" k)))))))


(define convertir-literal-sat
  (lambda (lit num-vars)
    (let ((val (cases literal-sat lit
                 (lit-pos (n) n)
                 (lit-neg (n) (- n)))))
      (if (and (integer? val)
               (exact? val)
               (not (= val 0))
               (<= (abs val) num-vars))
          val
          (eopl:error 'FNC
                      "Literal inválido ~s: debe ser entero entre 1 y ~s (o su negación)"
                      val num-vars)))))

(define convertir-clausula-sat
  (lambda (claus num-vars)
    (cases clausula-sat claus
      (una-clausula-sat (lits)
                        (if (null? lits)
                            (eopl:error 'FNC "Una cláusula FNC no puede estar vacía")
                            (map (lambda (l) (convertir-literal-sat l num-vars)) lits))))))

(define literal-verdadero?
  (lambda (lit asignacion)
    (let* ((var (abs lit))
           (val (list-ref asignacion (- var 1))))
      (if (> lit 0) val (not val)))))

(define clausula-verdadera?
  (lambda (clausula asignacion)
    (cond
      ((null? clausula) #f)
      ((literal-verdadero? (car clausula) asignacion) #t)
      (else (clausula-verdadera? (cdr clausula) asignacion)))))

(define formula-verdadera?
  (lambda (clausulas asignacion)
    (cond
      ((null? clausulas) #t)
      ((clausula-verdadera? (car clausulas) asignacion)
       (formula-verdadera? (cdr clausulas) asignacion))
      (else #f))))

(define buscar-asignacion-sat
  (lambda (n clausulas prefijo)
    (if (= (length prefijo) n)
        (if (formula-verdadera? clausulas prefijo)
            prefijo
            #f)
        (let ((rama-true (buscar-asignacion-sat n clausulas (append prefijo (list #t)))))
          (if rama-true
              rama-true
              (buscar-asignacion-sat n clausulas (append prefijo (list #f))))))))

(define resolver-sat
  (lambda (inst)
    (if (sat-instance? inst)
        (cases sat-instance inst
          (una-sat-instance (num-vars clausulas)
                            (let ((sol (buscar-asignacion-sat num-vars clausulas '())))
                              (if sol
                                  (una-lf-list (list #t (una-lf-list sol)))
                                  (una-lf-list (list #f (una-lf-list '())))))))
        (eopl:error 'solve "Se esperaba una instancia SAT creada con FNC, se recibió: ~s" inst))))


; =========================================================================================================
; 5. EVALUADOR DE PROGRAMA, DECLARACIONES Y EXPRESIONES
; =========================================================================================================


(define eval-secuencia
  (lambda (primera-exp resto-exps env)
    (let ((val (eval-expression primera-exp env)))
      (if (null? resto-exps)
          val
          (eval-secuencia (car resto-exps) (cdr resto-exps) env)))))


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
  (lambda (disy)
    (cases disyuncion disy
      (or-exp (conj rest-or)
        (if (null? rest-or)
            (cases conjuncion conj
              (and-exp (comp rest-and)
                (if (null? rest-and)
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
                          (con-comparacion (op derecha) #f))))
                    #f)))
            #f)))))

(define eval-expression
  (lambda (exp env)
    (cases expresion exp
      (return-exp (exp-ret) (eval-expression exp-ret env))
      (operacion-exp (disy resto)
        (cases resto-asignacion resto
          (sin-asignacion () (eval-disyuncion disy env))
          (con-asignacion (exp-val)
            (let ((id (id-asignable disy)))
              (if id
                  (set-var-env! env id (eval-expression exp-val env))
                  (eopl:error 'asignacion
                              "El lado izquierdo de -> debe ser una variable")))))))))

(define eval-disyuncion
  (lambda (exp env)
    (cases disyuncion exp
      (or-exp (primera resto)
        (if (null? resto)
            (eval-conjuncion primera env)
            (let loop ((val (condicion-verdadera? (eval-conjuncion primera env)))
                       (pendientes resto))
              (cond
                (val #t)
                ((null? pendientes) #f)
                (else
                 (loop (condicion-verdadera? (eval-conjuncion (car pendientes) env))
                       (cdr pendientes))))))))))

(define eval-conjuncion
  (lambda (exp env)
    (cases conjuncion exp
      (and-exp (primera resto)
        (if (null? resto)
            (eval-comparacion primera env)
            (let loop ((val (condicion-verdadera? (eval-comparacion primera env)))
                       (pendientes resto))
              (cond
                ((not val) #f)
                ((null? pendientes) #t)
                (else
                 (loop (condicion-verdadera? (eval-comparacion (car pendientes) env))
                       (cdr pendientes))))))))))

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
         (distinto-op2 () (not (= a b)))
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
      (not-exp (fac)
        (not (condicion-verdadera? (eval-factor fac env))))


      (parentesis-exp (primera resto)
        (cases resto-parentesis resto
          (es-agrupacion () (eval-expression primera env))
          (es-lista-lit (demas)
                        (una-lf-list
                         (cons (eval-expression primera env)
                               (map (lambda (e) (eval-expression e env)) demas))))))


      (vector-lit-exp (exps)
        (un-lf-vector (tipo-void)
                      (vector (list->vector (map (lambda (e) (eval-expression e env)) exps)))))


      (dict-lit-exp (entradas)
        (let ((pares (map (lambda (ent)
                            (cases entrada-dict ent
                              (una-entrada-dict (ek ev)
                                                (cons (eval-expression ek env)
                                                      (eval-expression ev env)))))
                          entradas)))
          (construir-dict-desde-pares pares 'dict-literal)))


      (sat-fnc-exp (exp-n claus-raw)
        (let ((n (eval-expression exp-n env)))
          (if (and (integer? n) (exact? n) (>= n 1))
              (una-sat-instance
               n
               (map (lambda (c) (convertir-clausula-sat c n)) claus-raw))
              (eopl:error 'FNC "El número de variables debe ser un entero positivo: ~s" n))))

      (sat-solve-exp (exp-sat)
        (resolver-sat (eval-expression exp-sat env)))

   
      (str-longitud-exp (exp-str)
        (let ((s (eval-expression exp-str env)))
          (if (string? s)
              (string-length s)
              (eopl:error 'longitud "Se esperaba una cadena, se recibió: ~s" s))))

      (str-concatenar-exp (exp-s1 exp-s2)
        (let ((s1 (eval-expression exp-s1 env))
              (s2 (eval-expression exp-s2 env)))
          (if (and (string? s1) (string? s2))
              (string-append s1 s2)
              (eopl:error 'concatenar "Se esperaban dos cadenas, se recibió: ~s y ~s" s1 s2))))

     
      (list-empty-exp () (una-lf-list '()))

      (list-is-empty-exp (exp-lst)
        (null? (extraer-elems-lista (eval-expression exp-lst env) 'empty?)))

      (list-make-exp (exp-elem exp-lst)
        (let* ((elem (eval-expression exp-elem env))
               (elems (extraer-elems-lista (eval-expression exp-lst env) 'make-list)))
          (if (or (null? elems) (tipos-homogeneos-lista? elem (car elems)))
              (una-lf-list (cons elem elems))
              (eopl:error 'make-list "El elemento ~s no coincide con el tipo de la lista ~s" elem elems))))

      (list-pred-exp (exp-x)
        (lf-list? (eval-expression exp-x env)))

      (list-head-exp (exp-lst)
        (let ((elems (extraer-elems-lista (eval-expression exp-lst env) 'head)))
          (if (null? elems)
              (eopl:error 'head "No se puede obtener head de una lista vacía")
              (car elems))))

      (list-tail-exp (exp-lst)
        (let ((elems (extraer-elems-lista (eval-expression exp-lst env) 'tail)))
          (if (null? elems)
              (eopl:error 'tail "No se puede obtener tail de una lista vacía")
              (una-lf-list (cdr elems)))))

      (list-append-exp (exp-l1 exp-l2)
        (let ((e1 (extraer-elems-lista (eval-expression exp-l1 env) 'append))
              (e2 (extraer-elems-lista (eval-expression exp-l2 env) 'append)))
          (if (or (null? e1) (null? e2) (tipos-homogeneos-lista? (car e1) (car e2)))
              (una-lf-list (append e1 e2))
              (eopl:error 'append "Las listas deben contener elementos del mismo tipo"))))

      (list-ref-exp (exp-lst exp-pos)
        (let ((elems (extraer-elems-lista (eval-expression exp-lst env) 'ref-list))
              (pos (eval-expression exp-pos env)))
          (if (and (integer? pos) (exact? pos) (>= pos 0) (< pos (length elems)))
              (list-ref elems pos)
              (eopl:error 'ref-list "Índice fuera de rango (~s) para lista de longitud ~s" pos (length elems)))))

      (list-length-exp (exp-lst)
        (length (extraer-elems-lista (eval-expression exp-lst env) 'length)))

     
      (vec-pred-exp (exp-x)
        (lf-vector? (eval-expression exp-x env)))

      (vec-make-exp (exp-n)
        (let ((n (eval-expression exp-n env)))
          (if (and (integer? n) (exact? n) (>= n 0))
              (un-lf-vector (tipo-void) (vector (make-vector n 'sin-inicializar)))
              (eopl:error 'make-vector "El tamaño debe ser un entero no negativo: ~s" n))))

      (vec-ref-exp (exp-vec exp-pos)
        (let ((v (eval-expression exp-vec env))
              (pos (eval-expression exp-pos env)))
          (if (lf-vector? v)
              (cases lf-vector v
                (un-lf-vector (t box)
                              (let ((vec-s (vector-ref box 0)))
                                (validar-indice-vector vec-s pos 'ref-vector)
                                (vector-ref vec-s pos))))
              (eopl:error 'ref-vector "Se esperaba un vector, se recibió: ~s" v))))

      (vec-set-exp (exp-vec exp-pos exp-val)
        (let ((v (eval-expression exp-vec env))
              (pos (eval-expression exp-pos env))
              (val (eval-expression exp-val env)))
          (if (lf-vector? v)
              (cases lf-vector v
                (un-lf-vector (t box)
                              (let ((vec-s (vector-ref box 0)))
                                (validar-indice-vector vec-s pos 'set-vector)
                                (if (tipo-valido? t val)
                                    (begin (vector-set! vec-s pos val) v)
                                    (eopl:error 'set-vector "Tipo inválido ~s para vector ~s" val t)))))
              (eopl:error 'set-vector "Se esperaba un vector, se recibió: ~s" v))))

      (vec-append-exp (exp-vec exp-val)
        (let ((v (eval-expression exp-vec env))
              (val (eval-expression exp-val env)))
          (if (lf-vector? v)
              (cases lf-vector v
                (un-lf-vector (t box)
                              (let* ((vec-s (vector-ref box 0))
                                     (n (vector-length vec-s)))
                                (if (tipo-valido? t val)
                                    (begin
                                      (vector-set! box 0 (vector-insertar-pos vec-s n val))
                                      v)
                                    (eopl:error 'append-vector "Tipo inválido ~s para vector ~s" val t)))))
              (eopl:error 'append-vector "Se esperaba un vector, se recibió: ~s" v))))

      (vec-delete-exp (exp-vec exp-pos)
        (let ((v (eval-expression exp-vec env))
              (pos (eval-expression exp-pos env)))
          (if (lf-vector? v)
              (cases lf-vector v
                (un-lf-vector (t box)
                              (let ((vec-s (vector-ref box 0)))
                                (validar-indice-vector vec-s pos 'delete-val-vector)
                                (vector-set! box 0 (vector-eliminar-pos vec-s pos))
                                v)))
              (eopl:error 'delete-val-vector "Se esperaba un vector, se recibió: ~s" v))))

      (vec-insert-exp (exp-vec exp-pos exp-val)
        (let ((v (eval-expression exp-vec env))
              (pos (eval-expression exp-pos env))
              (val (eval-expression exp-val env)))
          (if (lf-vector? v)
              (cases lf-vector v
                (un-lf-vector (t box)
                              (let* ((vec-s (vector-ref box 0))
                                     (n (vector-length vec-s)))
                                (if (not (and (integer? pos) (exact? pos) (>= pos 0) (<= pos n)))
                                    (eopl:error 'insert-val-vector "Posición inválida ~s en vector de longitud ~s" pos n)
                                    (if (tipo-valido? t val)
                                        (begin
                                          (vector-set! box 0 (vector-insertar-pos vec-s pos val))
                                          v)
                                        (eopl:error 'insert-val-vector "Tipo inválido ~s para vector ~s" val t))))))
              (eopl:error 'insert-val-vector "Se esperaba un vector, se recibió: ~s" v))))


      (dict-create-exp (exps)
        (let ((vals (map (lambda (e) (eval-expression e env)) exps)))
          (let agrupar ((rest vals) (pares '()))
            (cond
              ((null? rest)
               (construir-dict-desde-pares (reverse pares) 'create-dict))
              ((null? (cdr rest))
               (eopl:error 'create-dict "Número impar de argumentos: cada clave requiere un valor"))
              (else
               (agrupar (cddr rest) (cons (cons (car rest) (cadr rest)) pares)))))))

      (dict-pred-exp (exp-x)
        (lf-dict? (eval-expression exp-x env)))

      (dict-ref-exp (exp-dict exp-k)
        (let ((d (eval-expression exp-dict env))
              (k (eval-expression exp-k env)))
          (if (lf-dict? d)
              (cases lf-dict d
                (un-lf-dict (kt vt box)
                            (let ((par (assoc k (vector-ref box 0))))
                              (if par
                                  (cdr par)
                                  (eopl:error 'ref-dict "Clave no encontrada en el diccionario: ~s" k)))))
              (eopl:error 'ref-dict "Se esperaba un diccionario, se recibió: ~s" d))))

      (dict-set-exp (exp-dict exp-k exp-v)
        (let ((d (eval-expression exp-dict env))
              (k (eval-expression exp-k env))
              (v (eval-expression exp-v env)))
          (if (lf-dict? d)
              (cases lf-dict d
                (un-lf-dict (kt vt box)
                            (let ((pares (vector-ref box 0)))
                              (if (not (assoc k pares))
                                  (eopl:error 'set-dict "La clave ~s no existe en el diccionario" k)
                                  (if (tipo-valido? vt v)
                                      (begin
                                        (vector-set! box 0 (dict-actualizar-pares pares k v))
                                        d)
                                      (eopl:error 'set-dict "Valor ~s inválido para tipo ~s" v vt))))))
              (eopl:error 'set-dict "Se esperaba un diccionario, se recibió: ~s" d))))

      (dict-append-exp (exp-dict exp-k exp-v)
        (let ((d (eval-expression exp-dict env))
              (k (eval-expression exp-k env))
              (v (eval-expression exp-v env)))
          (if (lf-dict? d)
              (cases lf-dict d
                (un-lf-dict (kt vt box)
                            (cond
                              ((not (clave-valida-dict? k))
                               (eopl:error 'append-dict "Clave inválida (debe ser inmutable): ~s" k))
                              ((not (tipo-valido? kt k))
                               (eopl:error 'append-dict "Clave ~s inválida para tipo ~s" k kt))
                              ((not (tipo-valido? vt v))
                               (eopl:error 'append-dict "Valor ~s inválido para tipo ~s" v vt))
                              (else
                               (vector-set! box 0 (dict-actualizar-pares (vector-ref box 0) k v))
                               d))))
              (eopl:error 'append-dict "Se esperaba un diccionario, se recibió: ~s" d))))

      (dict-keys-exp (exp-dict)
        (let ((d (eval-expression exp-dict env)))
          (if (lf-dict? d)
              (cases lf-dict d
                (un-lf-dict (kt vt box)
                            (una-lf-list (map car (vector-ref box 0)))))
              (eopl:error 'keys "Se esperaba un diccionario, se recibió: ~s" d))))

      (dict-keys-dict-exp (exp-dict)
        (let ((d (eval-expression exp-dict env)))
          (if (lf-dict? d)
              (cases lf-dict d
                (un-lf-dict (kt vt box)
                            (un-lf-vector kt (vector (list->vector (map car (vector-ref box 0)))))))
              (eopl:error 'keys-dict "Se esperaba un diccionario, se recibió: ~s" d))))

      (dict-values-exp (exp-dict)
        (let ((d (eval-expression exp-dict env)))
          (if (lf-dict? d)
              (cases lf-dict d
                (un-lf-dict (kt vt box)
                            (una-lf-list (map cdr (vector-ref box 0)))))
              (eopl:error 'values "Se esperaba un diccionario, se recibió: ~s" d))))

      (dict-values-dict-exp (exp-dict)
        (let ((d (eval-expression exp-dict env)))
          (if (lf-dict? d)
              (cases lf-dict d
                (un-lf-dict (kt vt box)
                            (un-lf-vector vt (vector (list->vector (map cdr (vector-ref box 0)))))))
              (eopl:error 'values-dict "Se esperaba un diccionario, se recibió: ~s" d))))

     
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
; 6. PRUEBAS CON SCAN&PARSE (Requisito de la rúbrica) - Cualquier uso de (interpretador) ajustar sin "\"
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

;; Prueba 6 Cadenas: longitud y concatenar -> Debe retornar "LogicFusion OK"
(eval-program
 (scan&parse
  "GLOBALS {
     string lang = \"LogicFusion\";
   }
   PROGRAM {
     proc main() {
       return LOCALS {
         int tam = longitud(lang);
       } {
         concatenar(lang, \" OK\");
       }
     }
   }"))

;; Prueba 7 ( Listas inmutables: Adendo 5) -> Debe retornar 30
(eval-program
 (scan&parse
  "GLOBALS {
     list<int> nums1 = (10, 20);
     list<int> nums2 = (30, 40);
   }
   PROGRAM {
     proc main() {
       return LOCALS {
         list<int> unida = append(nums1, nums2);
         list<int> conCero = make-list(0, unida);
       } {
         ref-list(tail(conCero), 2);
       }
     }
   }"))

;; Prueba 8 -> Debe retornar 50
(eval-program
 (scan&parse
  "GLOBALS {
     vector<int> v = [10, 20, 30];
   }
   PROGRAM {
     proc main() {
       return BLOCK {
         set-vector(v, 1, 50);
         append-vector(v, 40);
         insert-val-vector(v, 1, 5);
         delete-val-vector(v, 1);
         ref-vector(v, 1);
       }
     }
   }"))

(eval-program
 (scan&parse
  "GLOBALS {
     dict<string, int> edades = {\"Ana\": 20, \"Luis\": 22};
   }
   PROGRAM {
     proc main() {
       return BLOCK {
         set-dict(edades, \"Ana\", 21);
         append-dict(edades, \"Marta\", 25);
         ref-dict(edades, \"Marta\") + length(keys(edades));
       }
     }
   }"))

(eval-program
 (scan&parse
  "GLOBALS {
     sat formula1 = FNC(4, [(1 or -2 or 4), (-1 or 3), (2 or -3 or -4)]);
   }
   PROGRAM {
     proc main() {
       return solve(formula1)
     }
   }"))

(eval-program
 (scan&parse
  "GLOBALS {
     sat insat = FNC(2, [(1 or 2), (-1 or 2), (1 or -2), (-1 or -2)]);
   }
   PROGRAM {
     proc main() {
       return solve(insat)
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
(scan&parse "GLOBALS { string s = \"abc\"; } PROGRAM { proc main() { concatenar(s, \"def\") } }")
(scan&parse "GLOBALS { list<int> l = (1, 2, 3); } PROGRAM { proc main() { make-list(0, empty) } }")
;; Ejemplo de producción de vectores con scan&parse
(scan&parse "GLOBALS { vector<int> v = [1, 2, 3]; } PROGRAM { proc main() { make-vector(4) } }")
(scan&parse "GLOBALS { dict<string, int> d = create-dict(\"a\", 1); } PROGRAM { proc main() { keys(d) } }")
(scan&parse "GLOBALS { sat s = FNC(3, [(1 or -2), (2 or 3)]); } PROGRAM { proc main() { solve(s) } }")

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


;; Ejemplos adicionales de cada producción usando scan&parse (Requisito rúbrica)
(scan&parse "GLOBALS { string s = \"abc\"; } PROGRAM { proc main() { longitud(s) } }")
(scan&parse "GLOBALS { list<int> l = (1, 2, 3); } PROGRAM { proc main() { empty?(empty) } }")
(scan&parse "GLOBALS { list<int> l = (1, 2, 3); } PROGRAM { proc main() { list?(l) } }")
(scan&parse "GLOBALS { list<int> l = (1, 2, 3); } PROGRAM { proc main() { head(l) } }")
(scan&parse "GLOBALS { list<int> l = (1, 2, 3); } PROGRAM { proc main() { tail(l) } }")
(scan&parse "GLOBALS { list<int> l = (1, 2, 3); } PROGRAM { proc main() { append(l, (4, 5)) } }")
(scan&parse "GLOBALS { list<int> l = (1, 2, 3); } PROGRAM { proc main() { ref-list(l, 0) } }")
(scan&parse "GLOBALS { list<int> l = (1, 2, 3); } PROGRAM { proc main() { length(l) } }")
(scan&parse "GLOBALS { vector<int> v = [1, 2, 3]; } PROGRAM { proc main() { vector?(v) } }")
(scan&parse "GLOBALS { vector<int> v = [1, 2, 3]; } PROGRAM { proc main() { ref-vector(v, 0) } }")
(scan&parse "GLOBALS { vector<int> v = [1, 2, 3]; } PROGRAM { proc main() { set-vector(v, 0, 9) } }")
(scan&parse "GLOBALS { vector<int> v = [1, 2, 3]; } PROGRAM { proc main() { append-vector(v, 4) } }")
(scan&parse "GLOBALS { vector<int> v = [1, 2, 3]; } PROGRAM { proc main() { delete-val-vector(v, 0) } }")
(scan&parse "GLOBALS { vector<int> v = [1, 2, 3]; } PROGRAM { proc main() { insert-val-vector(v, 0, 8) } }")
(scan&parse "GLOBALS { dict<string, int> d = {\"a\": 1}; } PROGRAM { proc main() { dict?(d) } }")
(scan&parse "GLOBALS { dict<string, int> d = {\"a\": 1}; } PROGRAM { proc main() { ref-dict(d, \"a\") } }")
(scan&parse "GLOBALS { dict<string, int> d = {\"a\": 1}; } PROGRAM { proc main() { set-dict(d, \"a\", 2) } }")
(scan&parse "GLOBALS { dict<string, int> d = {\"a\": 1}; } PROGRAM { proc main() { append-dict(d, \"b\", 3) } }")
(scan&parse "GLOBALS { dict<string, int> d = {\"a\": 1}; } PROGRAM { proc main() { keys-dict(d) } }")
(scan&parse "GLOBALS { dict<string, int> d = {\"a\": 1}; } PROGRAM { proc main() { values(d) } }")
(scan&parse "GLOBALS { dict<string, int> d = {\"a\": 1}; } PROGRAM { proc main() { values-dict(d) } }")
(scan&parse "GLOBALS { } PROGRAM { proc main() { return print(\"ok\", 1) } }")
(scan&parse "GLOBALS { int x = 1; } PROGRAM { proc main() { if (x == 1) { x } else { 0 } } }")
(scan&parse "GLOBALS { int x = 1; } PROGRAM { proc main() { switch x { case 1: { 10 } default: { 0 } } } }")
(scan&parse "GLOBALS { int x = 0; } PROGRAM { proc main() { while (x < 3) { x -> x + 1 } } }")
(scan&parse "GLOBALS { int i = 0; } PROGRAM { proc main() { for (i -> 0; i < 3; i -> i + 1) { i } } }")

;; PRUEBAS DEL CONDICIONAL IF-ELSE & SWITCH
(eval-program
 (scan&parse
  "GLOBALS { int edad = 15; }
   PROGRAM { proc main() {
     return if (edad<13) { \"Nino\" } else {
       if (edad<18) { \"Adolescente\" } else { \"Adulto\" }
     }
   } }")) ; "Adolescente"

(eval-program
 (scan&parse
  "GLOBALS {
     proc factorial = lambda (int n) {
       return if (n<=1) { 1 } else { n*factorial(n-1) }
     }
   }
   PROGRAM { proc main() { factorial(5) } }")) ; 120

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