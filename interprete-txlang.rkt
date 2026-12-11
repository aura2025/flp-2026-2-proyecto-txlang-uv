#lang eopl
;Autores: Aura Maria Pelaez Luna 2459422-3743, Valentina Valencia Lopez 2459626-3743, Juan Felipe Aristizabal 2459364-3743
#|
  Interpretador de TxLang-UV.
  Proyecto final del curso Fundamentos de Interpretación y Compilación de
  Lenguajes de Programación, Universidad del Valle.

  El archivo va en nueve secciones, en el orden en que se construye un
  interpretador:
    1. Especificación léxica       6. Valores expresados
    2. Especificación gramatical   7. Chequeador de tipos
    3. Unparse                     8. Interpretador
    4. TAD ambiente                9. Interfaz
    5. TAD almacén (con transacciones)
|#

;; abort lanza una señal con raise y el atomic la atrapa con with-handlers
(require (only-in racket/base with-handlers raise))

;;; ==========================================================
;;; 1. Especificación léxica
;;; ==========================================================
;; Los dos tipos de comentario, los literales de cada clase y los
;; identificadores. El comentario de bloque no admite | adentro.

(define especificacion-lexica
  '((espacio (whitespace) skip)
    (comentario-linea ("//" (arbno (not #\newline))) skip)
    (comentario-bloque ("#|" (arbno (not #\|)) "|#") skip)
    (identificador (letter (arbno (or letter digit "-" "_" "?"))) symbol)
    (numero (digit (arbno digit)) number)
    (numero ("-" digit (arbno digit)) number)
    (flotante (digit (arbno digit) "." digit (arbno digit)) number)
    (flotante ("-" digit (arbno digit) "." digit (arbno digit)) number)
    (cadena ("\"" (arbno (not #\")) "\"") string)
    (caracter ("'" any "'") string)))

;;; ==========================================================
;;; 2. Especificación gramatical
;;; ==========================================================
;; Un datatype por no terminal: programa, declaración de registro, tipo,
;; expresión y primitiva. Los nombres de las variantes los escoge el grupo.

(define especificacion-gramatical
  '((programa ((arbno decl-registro) expresion) un-programa)

    (decl-registro
     ("record" identificador "{"
      (separated-list identificador ":" tipo ",") "}")
     a-record)

    (tipo ("int") int-tipo)
    (tipo ("float") float-tipo)
    (tipo ("bool") bool-tipo)
    (tipo ("string") string-tipo)
    (tipo ("char") char-tipo)
    (tipo ("unit") unit-tipo)
    (tipo ("ref" "(" tipo ")") ref-tipo)
    (tipo ("(" (separated-list tipo ",") "->" tipo ")") proc-tipo)
    (tipo (identificador) registro-tipo)

    (expresion (numero) lit-exp)
    (expresion (flotante) flotante-exp)
    (expresion (cadena) cadena-exp)
    (expresion (caracter) caracter-exp)
    (expresion ("true") true-exp)
    (expresion ("false") false-exp)
    (expresion ("unit") unit-exp)
    (expresion (identificador) var-exp)
    (expresion ("let" (separated-list identificador "=" expresion ",")
                "in" expresion "end") let-exp)
    (expresion ("ref" "(" expresion ")") ref-exp)
    (expresion ("deref" "(" expresion ")") deref-exp)
    (expresion ("set" expresion ":=" expresion) set-exp)
    (expresion ("begin" expresion (arbno ";" expresion) "end") begin-exp)
    (expresion ("if" expresion "then" expresion
                (arbno "elif" expresion "then" expresion)
                "else" expresion "end") if-exp)
    (expresion ("while" expresion "do" expresion "end") while-exp)
    (expresion (primitiva "(" (separated-list expresion ",") ")") prim-exp)
    (expresion ("proc" "(" (separated-list identificador ":" tipo ",") ")"
                expresion "end") proc-exp)
    (expresion ("apply" expresion "(" (separated-list expresion ",") ")")
               apply-exp)
    (expresion ("letrec"
                (arbno tipo identificador
                       "(" (separated-list identificador ":" tipo ",") ")"
                       "=" expresion)
                "in" expresion "end") letrec-exp)
    (expresion ("atomic" expresion "onfail" "(" identificador ")" expresion "end")
               atomic-exp)
    (expresion ("abort" "(" expresion ")") abort-exp)
    (expresion ("new" identificador "{"
                (separated-list identificador "=" expresion ",") "}") new-exp)
    (expresion ("field" "(" expresion "," identificador ")") field-exp)

    (primitiva ("+") suma-prim)
    (primitiva ("-") resta-prim)
    (primitiva ("*") mult-prim)
    (primitiva ("/") div-prim)
    (primitiva ("%") mod-prim)
    (primitiva (">") mayor-prim)
    (primitiva ("<") menor-prim)
    (primitiva (">=") mayor-igual-prim)
    (primitiva ("<=") menor-igual-prim)
    (primitiva ("==") igual-prim)
    (primitiva ("!=") diferente-prim)
    (primitiva ("and") and-prim)
    (primitiva ("or") or-prim)
    (primitiva ("not") not-prim)
    (primitiva ("concat") concat-prim)
    (primitiva ("length") length-prim)
    (primitiva ("to-string") to-string-prim)
    (primitiva ("to-number") to-number-prim)
    (primitiva ("print") print-prim)))

(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)

(define scan&parse
  (sllgen:make-string-parser especificacion-lexica especificacion-gramatical))

;; Muestra los define-datatype que SLLGEN generó a partir de la gramática.
(define mostrar-datatypes
  (lambda ()
    (sllgen:list-define-datatypes especificacion-lexica especificacion-gramatical)))

;;; ==========================================================
;;; 3. Unparse: del árbol de sintaxis abstracta al texto
;;; ==========================================================

;; une una lista de textos poniendo un separador entre cada uno
(define unir
  (lambda (lista separador)
    (cond ((null? lista) "")((null? (cdr lista)) (car lista))
          (else (string-append (car lista) separador(unir (cdr lista) separador))))))

(define unparse
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls cuerpo)
        (string-append
         (apply string-append
                (map (lambda (d) (string-append (unparse-decl d) "\n")) decls))
         (unparse-expresion cuerpo))))))

(define unparse-decl
  (lambda (decl)
    (cases decl-registro decl
      (a-record (nombre campos tipos)
        (string-append "record " (symbol->string nombre) " { "(unparse-params campos tipos) " }")))))

;; arma "x: int, y: bool"
(define unparse-params
  (lambda (ids tipos)
    (unir (map (lambda (id un-tipo)
                 (string-append (symbol->string id) ": " (unparse-tipo un-tipo)))ids tipos)", ")))

(define unparse-tipo
  (lambda (un-tipo)
    (cases tipo un-tipo
      (int-tipo () "int")
      (float-tipo () "float")
      (bool-tipo () "bool")
      (string-tipo () "string")
      (char-tipo () "char")
      (unit-tipo () "unit")
      (ref-tipo (t) (string-append "ref(" (unparse-tipo t) ")"))
      (proc-tipo (tipos-args tipo-ret)
        (string-append "(" (unir (map unparse-tipo tipos-args) ", ")" -> " (unparse-tipo tipo-ret) ")"))
      (registro-tipo (id) (symbol->string id)))))

(define unparse-prim
  (lambda (prim)
    (cases primitiva prim
      (suma-prim () "+") (resta-prim () "-") (mult-prim () "*")
      (div-prim () "/") (mod-prim () "%")
      (mayor-prim () ">") (menor-prim () "<")
      (mayor-igual-prim () ">=") (menor-igual-prim () "<=")
      (igual-prim () "==") (diferente-prim () "!=")
      (and-prim () "and") (or-prim () "or") (not-prim () "not")
      (concat-prim () "concat") (length-prim () "length")
      (to-string-prim () "to-string") (to-number-prim () "to-number")
      (print-prim () "print"))))

;; arma "a = e1, b = e2" (sirve para let y para new)
(define unparse-ligaduras
  (lambda (ids exps)
    (unir (map (lambda (id e)
                 (string-append (symbol->string id) " = " (unparse-expresion e)))ids exps)", ")))

(define unparse-expresion
  (lambda (exp)
    (cases expresion exp
      (lit-exp (n) (number->string n))
      (flotante-exp (f) (number->string f))
      (cadena-exp (c) c)
      (caracter-exp (c) c)
      (true-exp () "true")
      (false-exp () "false")
      (unit-exp () "unit")
      (var-exp (id) (symbol->string id))
      (let-exp (ids exps body)
        (string-append "let " (unparse-ligaduras ids exps)" in " (unparse-expresion body) " end"))
      (ref-exp (e) (string-append "ref(" (unparse-expresion e) ")"))
      (deref-exp (e) (string-append "deref(" (unparse-expresion e) ")"))
      (set-exp (e1 e2)
        (string-append "set " (unparse-expresion e1) " := " (unparse-expresion e2)))
      (begin-exp (primera resto)
        (string-append "begin "(unir (map unparse-expresion (cons primera resto)) "; ")" end"))
      (if-exp (prueba entonces pruebas-elif entonces-elif sino)
        (string-append
         "if " (unparse-expresion prueba) " then " (unparse-expresion entonces)
         (apply string-append
                (map (lambda (p r)
                       (string-append " elif " (unparse-expresion p)" then " (unparse-expresion r)))
                     pruebas-elif entonces-elif))" else " (unparse-expresion sino) " end"))
      (while-exp (condicion body)
        (string-append "while " (unparse-expresion condicion)" do " (unparse-expresion body) " end"))
      (prim-exp (prim args)
        (string-append (unparse-prim prim)"(" (unir (map unparse-expresion args) ", ") ")"))
      (proc-exp (ids tipos body)
        (string-append "proc (" (unparse-params ids tipos) ") "(unparse-expresion body) " end"))
      (apply-exp (rator rands)
        (string-append "apply " (unparse-expresion rator)"(" (unir (map unparse-expresion rands) ", ") ")"))
      (letrec-exp (tipos-ret nombres idss tiposs cuerpos body)
        (string-append
         "letrec "
         (unir (map (lambda (tr nombre ids tipos c)
                      (string-append (unparse-tipo tr) " " (symbol->string nombre)
                                     "(" (unparse-params ids tipos) ") = "
                                     (unparse-expresion c)))
                    tipos-ret nombres idss tiposs cuerpos)
               " ")
         " in " (unparse-expresion body) " end"))
      (atomic-exp (body id si-falla)
        (string-append "atomic " (unparse-expresion body)" onfail (" (symbol->string id) ") "
                       (unparse-expresion si-falla) " end"))
      (abort-exp (e) (string-append "abort(" (unparse-expresion e) ")"))
      (new-exp (nombre ids exps)
        (string-append "new " (symbol->string nombre) " { "
                       (unparse-ligaduras ids exps) " }"))
      (field-exp (e id)
        (string-append "field(" (unparse-expresion e) ", " (symbol->string id) ")")))))

;;; ==========================================================
;;; 4. TAD ambiente
;;; ==========================================================
;; Liga identificadores a valores. Su interfaz va aparte de la del almacén.
(define-datatype ambiente ambiente?
  (ambiente-vacio)
  (ambiente-extendido
   (lids (list-of symbol?))
   (lvalue list?)
   (old-env ambiente?))
  ;; marco de un letrec: guarda los ingredientes de las clausuras, no las clausuras
  (ambiente-extendido-recursivo
   (procnames (list-of symbol?))
   (idss (list-of (list-of symbol?)))
   (cuerpos (list-of expresion?))
   (old-env ambiente?)))

(define apply-env
  (lambda (env var)
    (cases ambiente env
      (ambiente-vacio ()
        (eopl:error 'apply-env "No se encuentra ~s" var))
      (ambiente-extendido (lids lvalue old-env)
        (letrec
            ((buscar-variable
              (lambda (lids lvalue)
                (cond
                  ((null? lids) (apply-env old-env var))((equal? (car lids) var) (car lvalue))
                  (else (buscar-variable (cdr lids) (cdr lvalue)))))))
          (buscar-variable lids lvalue)))
      (ambiente-extendido-recursivo (procnames idss cuerpos old-env)
        (letrec
            ((buscar-variable
              (lambda (procnames idss cuerpos)
                (cond
                  ((null? procnames) (apply-env old-env var))
                  ;; la clausura se arma con env (el marco recursivo), no con old-env
                  ((equal? (car procnames) var)
                   (closure (car idss) (car cuerpos) env))
                  (else (buscar-variable (cdr procnames) (cdr idss) (cdr cuerpos)))))))
          (buscar-variable procnames idss cuerpos))))))

;;; ==========================================================
;;; 5. TAD almacén
;;; ==========================================================
;; Celdas que se reservan con ref, se leen con deref y se escriben con set.
;; Ahora el almacén lleva una pila de transacciones: cada bloque atomic abre
;; una y, mientras esté abierta, setref! anota el valor anterior de la celda
;; que escribe. Con esas anotaciones se puede devolver el almacén a como
;; estaba al entrar al bloque.

;; una referencia es la posicion de una celda en el almacen
(define-datatype referencia referencia?
  (a-ref (pos integer?)))

;; una transaccion guarda cuantas celdas habia al abrirse y, por cada celda
;; escrita, el valor que tenia antes de la primera escritura de la transaccion
;; (lista de pares (posicion . valor-anterior), la mas nueva primero)
(define-datatype transaccion transaccion?
  (una-transaccion
   (tamano-inicial integer?)
   (anteriores list?)))

;; el almacen es una lista: la posicion de cada valor es su referencia
(define el-almacen 'sin-inicializar)

;; pila de transacciones abiertas: la de arriba es la del atomic mas interno
(define pila-transacciones '())

(define initialize-store!
  (lambda ()
    (begin
      (set! el-almacen '())
      (set! pila-transacciones '()))))

;; newref: agrega una celda al final y devuelve su referencia
(define newref
  (lambda (valor)
    (let ((siguiente (length el-almacen)))
      (begin
        (set! el-almacen (append el-almacen (list valor)))
        (a-ref siguiente)))))

;; deref: lee el contenido de la celda (dentro de un atomic ve lo tentativo)
(define deref
  (lambda (ref)
    (cases referencia ref
      (a-ref (pos)
        (if (< pos (length el-almacen))
            (list-ref el-almacen pos)
            (eopl:error 'deref "La referencia ~s no apunta a ninguna celda del almacen" pos))))))

;; setref!: escribe en la celda, anotando antes el valor anterior
(define setref!
  (lambda (ref valor)
    (cases referencia ref
      (a-ref (pos)
        (let ((nuevo-almacen (reemplazar-celda el-almacen pos valor)))
          (begin
            (anotar-escritura pos)
            (set! el-almacen nuevo-almacen)))))))

;; arma una lista igual a la de celdas pero con valor en la posicion pos
(define reemplazar-celda
  (lambda (celdas pos valor)
    (cond
      ((null? celdas)
       (eopl:error 'setref! "La referencia no apunta a ninguna celda del almacen"))
      ((= pos 0) (cons valor (cdr celdas)))
      (else (cons (car celdas) (reemplazar-celda (cdr celdas) (- pos 1) valor))))))

;; ---------- transacciones ----------

(define hay-transaccion?
  (lambda () (not (null? pila-transacciones))))

;; al entrar a un atomic: abre una transaccion con el tamano actual del almacen
(define abrir-transaccion
  (lambda ()
    (set! pila-transacciones
          (cons (una-transaccion (length el-almacen) '())
                pila-transacciones))))

;; antes de escribir en la celda pos: si hay una transaccion abierta y es la
;; primera vez que se escribe esa celda en ella, guarda su valor anterior.
;; Las celdas creadas dentro (pos >= tamano-inicial) no se anotan: al revertir
;; se descartan completas.
(define anotar-escritura
  (lambda (pos)
    (if (null? pila-transacciones)
        'sin-transaccion
        (cases transaccion (car pila-transacciones)
          (una-transaccion (tamano-inicial anteriores)
            (if (or (>= pos tamano-inicial) (assv pos anteriores))
                'no-hace-falta
                (set! pila-transacciones
                      (cons (una-transaccion
                             tamano-inicial
                             (cons (cons pos (list-ref el-almacen pos)) anteriores))
                            (cdr pila-transacciones)))))))))

;; el cuerpo termino bien: las escrituras quedan y se cierra la transaccion.
;; Lo que escribio pasa a la transaccion padre, porque si el padre aborta
;; tambien hay que deshacerlo.
(define confirmar-transaccion
  (lambda ()
    (cases transaccion (car pila-transacciones)
      (una-transaccion (tamano-inicial anteriores)
        (begin
          (set! pila-transacciones (cdr pila-transacciones))
          (pasar-al-padre anteriores))))))

(define pasar-al-padre
  (lambda (anteriores)
    (if (null? pila-transacciones)
        'sin-padre
        (cases transaccion (car pila-transacciones)
          (una-transaccion (tamano-padre anteriores-padre)
            (set! pila-transacciones
                  (cons (una-transaccion
                         tamano-padre
                         (agregar-anteriores anteriores anteriores-padre tamano-padre))
                        (cdr pila-transacciones))))))))

;; agrega a lo anotado por el padre lo de la hija que el padre aun no tenia
;; y que ya existia cuando el padre abrio su transaccion
(define agregar-anteriores
  (lambda (de-la-hija del-padre tamano-padre)
    (if (null? de-la-hija)
        del-padre
        (let ((pos (car (car de-la-hija))))
          (if (or (>= pos tamano-padre) (assv pos del-padre))
              (agregar-anteriores (cdr de-la-hija) del-padre tamano-padre)
              (agregar-anteriores (cdr de-la-hija)
                                  (cons (car de-la-hija) del-padre)
                                  tamano-padre))))))

;; el cuerpo aborto: cada celda anotada vuelve a su valor (de la mas nueva a
;; la mas vieja) y se descartan las celdas creadas dentro del bloque
(define revertir-transaccion
  (lambda ()
    (cases transaccion (car pila-transacciones)
      (una-transaccion (tamano-inicial anteriores)
        (begin
          (set! pila-transacciones (cdr pila-transacciones))
          (restaurar-celdas anteriores)
          (set! el-almacen (primeras-celdas el-almacen tamano-inicial)))))))

(define restaurar-celdas
  (lambda (anteriores)
    (if (null? anteriores)
        'listo
        (begin
          (set! el-almacen
                (reemplazar-celda el-almacen
                                  (car (car anteriores))
                                  (cdr (car anteriores))))
          (restaurar-celdas (cdr anteriores))))))

;; las primeras n celdas de la lista
(define primeras-celdas
  (lambda (celdas n)
    (if (= n 0)
        '()
        (cons (car celdas) (primeras-celdas (cdr celdas) (- n 1))))))

;;; ==========================================================
;;; 6. Valores expresados
;;; ==========================================================
;; Un define-datatype con los valores del lenguaje y valor->texto, que es
;; lo que imprime correr.

;; el valor unit lo represento con un simbolo
(define valor-unit 'unit)

;; una clausura guarda parametros, cuerpo y el ambiente donde se creo
(define-datatype procval procval?
  (closure (ids list?) (body expresion?) (env ambiente?)))
;; un registro guarda su nombre, sus campos (en el orden declarado) y los valores
(define-datatype registro registro?
  (un-registro
   (nombre symbol?)
   (campos list?)
   (valores list?)))

;; lo que lanza abort y atrapa el atomic mas cercano
(define-datatype senal-aborto senal-aborto?
  (un-aborto (mensaje string?)))

;; registros declarados en el programa: lista de (nombre campos tipos)
(define registros-declarados '())

(define registrar-declaraciones
  (lambda (decls)
    (begin
      (set! registros-declarados '())
      (for-each agregar-declaracion decls))))

(define agregar-declaracion
  (lambda (decl)
    (cases decl-registro decl
      (a-record (nombre campos tipos)
        (if (assq nombre registros-declarados)
            (eopl:error 'record "El registro ~s esta declarado dos veces" nombre)
            (set! registros-declarados
                  (append registros-declarados (list (list nombre campos tipos)))))))))

;; devuelve (nombre campos tipos) del registro declarado
(define buscar-registro
  (lambda (nombre)
    (let ((declarado (assq nombre registros-declarados)))
      (if declarado
          declarado
          (eopl:error 'record "El registro ~s no esta declarado" nombre)))))

;; primer elemento de lista1 que no esta en lista2 (o #f)
(define primero-que-falta
  (lambda (lista1 lista2)
    (cond ((null? lista1) #f)
          ((memq (car lista1) lista2) (primero-que-falta (cdr lista1) lista2))
          (else (car lista1)))))

;; new debe dar todos los campos declarados, sin sobrantes ni repetidos
(define verificar-campos
  (lambda (nombre campos ids)
    (let ((sobra (primero-que-falta ids campos))
          (falta (primero-que-falta campos ids)))
      (cond
        (sobra (eopl:error 'new "El registro ~s no tiene el campo ~s" nombre sobra))
        (falta (eopl:error 'new "Al registro ~s le falta el campo ~s" nombre falta))
        ((not (= (length ids) (length campos)))
         (eopl:error 'new "En el registro ~s hay campos repetidos" nombre))
        (else #t)))))

;; posicion de x en la lista (x tiene que estar)
(define indice-de
  (lambda (x lista i)
    (if (eq? x (car lista))
        i
        (indice-de x (cdr lista) (+ i 1)))))

;; texto con el que correr muestra un valor
(define valor->texto
  (lambda (v)
    (cond ((number? v) (number->string v))
          ((string? v) (string-append "\"" v "\""))
          ((char? v) (string-append "'" (string v) "'"))
          ((boolean? v) (if v "true" "false"))
          ((eq? v valor-unit) "unit")
          ((referencia? v) "<ref>")
          ((procval? v) "<proc>")
          ((registro? v)
           (cases registro v
             (un-registro (nombre campos valores)
               (string-append "<registro " (symbol->string nombre) ">"))))
          (else "<valor>"))))

;; texto sin comillas (lo usan print y to-string)
(define valor->cadena
  (lambda (v)
    (cond ((string? v) v)
          ((char? v) (string v))
          (else (valor->texto v)))))

;;; ==========================================================
;;; 7. Chequeador de tipos
;;; ==========================================================
;; Recorre el árbol y le asigna un tipo a cada expresión, como en la Clase 9
;; (EOPL 7.3). Trabaja con un ambiente de tipos y no consulta el almacén.
;; Los tipos son los mismos del árbol (int-tipo, ref-tipo, proc-tipo...).
;; abort no regresa, así que su tipo (sin-retorno) sirve para cualquier otro.

;; ---------- ambiente de tipos ----------
(define-datatype ambiente-de-tipos ambiente-de-tipos?
  (empty-tenv)
  (extend-tenv
   (ids list?)
   (tipos list?)
   (old-tenv ambiente-de-tipos?)))

(define apply-tenv
  (lambda (tenv id)
    (cases ambiente-de-tipos tenv
      (empty-tenv ()
        (eopl:error 'apply-tenv "No se encuentra ~s" id))
      (extend-tenv (ids tipos old-tenv)
        (letrec
            ((buscar-tipo
              (lambda (ids tipos)
                (cond
                  ((null? ids) (apply-tenv old-tenv id))
                  ((equal? (car ids) id) (car tipos))
                  (else (buscar-tipo (cdr ids) (cdr tipos)))))))
          (buscar-tipo ids tipos))))))

;; ---------- ayudas ----------
(define sin-retorno? (lambda (ty) (eq? ty 'sin-retorno)))

(define type-to-external-form
  (lambda (ty)
    (if (sin-retorno? ty)
        "abort"
        (unparse-tipo ty))))

;; falla si el tipo encontrado no es el esperado (abort sirve para cualquiera)
(define check-equal-type!
  (lambda (encontrado esperado exp)
    (if (or (sin-retorno? encontrado) (sin-retorno? esperado)
            (equal? encontrado esperado))
        #t
        (eopl:error 'check-equal-type!
                    "Se esperaba ~a y se encontro ~a en: ~a"
                    (type-to-external-form esperado)
                    (type-to-external-form encontrado)
                    (unparse-expresion exp)))))

;; tipo de dos ramas que deben coincidir: si una es abort vale el de la otra
(define tipo-comun
  (lambda (t1 t2 exp)
    (begin
      (check-equal-type! t2 t1 exp)
      (if (sin-retorno? t1) t2 t1))))

(define ultimo-tipo
  (lambda (tipos)
    (if (null? (cdr tipos))
        (car tipos)
        (ultimo-tipo (cdr tipos)))))

(define types-of-expressions
  (lambda (exps tenv)
    (map (lambda (e) (type-of-expression e tenv)) exps)))

;; ---------- type-of-program ----------
(define type-of-program
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls cuerpo)
        (begin
          (registrar-declaraciones decls)
          (type-of-expression cuerpo (empty-tenv)))))))

;; si el programa esta mal tipado aborta con eopl:error; si no, lo devuelve
(define chequear-programa
  (lambda (pgm)
    (begin
      (type-of-program pgm)
      pgm)))

;; Tipo del programa, escrito como texto: "int", "ref(bool)", "(int -> int)".
(define tipo-del-programa
  (lambda (texto)
    (type-to-external-form (type-of-program (scan&parse texto)))))

;; ---------- type-of-expression ----------
(define type-of-expression
  (lambda (exp tenv)
    (cases expresion exp
      (lit-exp (n) (int-tipo))
      (flotante-exp (f) (float-tipo))
      (cadena-exp (c) (string-tipo))
      (caracter-exp (c) (char-tipo))
      (true-exp () (bool-tipo))
      (false-exp () (bool-tipo))
      (unit-exp () (unit-tipo))
      (var-exp (id) (apply-tenv tenv id))
      (let-exp (ids rands body)
        (type-of-let-exp ids rands body tenv))
      (ref-exp (e)
        (let ((t (type-of-expression e tenv)))
          (if (sin-retorno? t) t (ref-tipo t))))
      (deref-exp (e)
        (type-of-deref-exp e exp tenv))
      (set-exp (e1 e2)
        (type-of-set-exp e1 e2 exp tenv))
      (begin-exp (primera resto)
        (ultimo-tipo (types-of-expressions (cons primera resto) tenv)))
      (if-exp (prueba entonces pruebas-elif entonces-elif sino)
        (type-of-if-exp prueba entonces pruebas-elif entonces-elif sino exp tenv))
      (while-exp (condicion body)
        (begin
          (check-equal-type! (type-of-expression condicion tenv) (bool-tipo) condicion)
          (type-of-expression body tenv)
          (unit-tipo)))
      (prim-exp (prim rands)
        (type-of-primitive prim (types-of-expressions rands tenv) exp))
      (proc-exp (ids tipos body)
        (type-of-proc-exp ids tipos body tenv))
      (apply-exp (rator rands)
        (type-of-application (type-of-expression rator tenv)
                             (types-of-expressions rands tenv)
                             rator rands exp))
      (letrec-exp (tipos-ret procnames idss tiposs cuerpos body)
        (type-of-letrec-exp tipos-ret procnames idss tiposs cuerpos body tenv))
      (atomic-exp (body id si-falla)
        (tipo-comun (type-of-expression body tenv)
                    (type-of-expression si-falla
                                        (extend-tenv (list id) (list (string-tipo)) tenv))
                    exp))
      (abort-exp (e)
        (begin
          (check-equal-type! (type-of-expression e tenv) (string-tipo) exp)
          'sin-retorno))
      (new-exp (nombre ids rands)
        (type-of-new-exp nombre ids rands exp tenv))
      (field-exp (e id)
        (type-of-field-exp e id exp tenv)))))

(define type-of-let-exp
  (lambda (ids rands body tenv)
    (type-of-expression body
                        (extend-tenv ids (types-of-expressions rands tenv) tenv))))

(define type-of-deref-exp
  (lambda (e exp tenv)
    (let ((t (type-of-expression e tenv)))
      (if (sin-retorno? t)
          t
          (cases tipo t
            (ref-tipo (guardado) guardado)
            (else (eopl:error 'type-of-expression
                              "En deref se esperaba ref(T) y se encontro ~a en: ~a"
                              (type-to-external-form t) (unparse-expresion exp))))))))

(define type-of-set-exp
  (lambda (e1 e2 exp tenv)
    (let ((t1 (type-of-expression e1 tenv))
          (t2 (type-of-expression e2 tenv)))
      (begin
        (if (sin-retorno? t1)
            #t
            (cases tipo t1
              (ref-tipo (guardado) (check-equal-type! t2 guardado exp))
              (else (eopl:error 'type-of-expression
                                "En set se esperaba ref(T) y se encontro ~a en: ~a"
                                (type-to-external-form t1) (unparse-expresion exp)))))
        (unit-tipo)))))

;; la prueba debe ser bool y todas las ramas del mismo tipo
;; (un elif se trata como un if dentro del else)
(define type-of-if-exp
  (lambda (prueba entonces pruebas-elif entonces-elif sino exp tenv)
    (begin
      (check-equal-type! (type-of-expression prueba tenv) (bool-tipo) prueba)
      (let ((tipo-entonces (type-of-expression entonces tenv)))
        (if (null? pruebas-elif)
            (tipo-comun tipo-entonces (type-of-expression sino tenv) exp)
            (tipo-comun tipo-entonces
                        (type-of-if-exp (car pruebas-elif) (car entonces-elif)
                                        (cdr pruebas-elif) (cdr entonces-elif)
                                        sino exp tenv)
                        exp))))))

(define type-of-proc-exp
  (lambda (ids tipos body tenv)
    (let ((tipo-cuerpo (type-of-expression body (extend-tenv ids tipos tenv))))
      (if (sin-retorno? tipo-cuerpo)
          (eopl:error 'type-of-expression "El cuerpo de un proc no puede ser solo un abort")
          (proc-tipo tipos tipo-cuerpo)))))

(define type-of-application
  (lambda (rator-type rand-types rator rands exp)
    (if (sin-retorno? rator-type)
        rator-type
        (cases tipo rator-type
          (proc-tipo (arg-types result-type)
            (if (= (length arg-types) (length rand-types))
                (begin
                  (for-each (lambda (encontrado esperado rand)
                              (check-equal-type! encontrado esperado rand))
                            rand-types arg-types rands)
                  result-type)
                (eopl:error 'type-of-expression
                            "En apply se esperaban ~a argumentos y llegaron ~a en: ~a"
                            (length arg-types) (length rand-types) (unparse-expresion exp))))
          (else (eopl:error 'type-of-expression
                            "En apply se esperaba un procedimiento y se encontro ~a en: ~a"
                            (type-to-external-form rator-type) (unparse-expresion exp)))))))

;; el tipo declarado de cada funcion entra al ambiente antes de chequear los
;; cuerpos, y por eso una funcion puede llamarse a si misma
(define type-of-letrec-exp
  (lambda (tipos-ret procnames idss tiposs cuerpos body tenv)
    (let ((tenv-for-body
           (extend-tenv procnames (map proc-tipo tiposs tipos-ret) tenv)))
      (begin
        (for-each
         (lambda (ids tipos cuerpo tipo-ret)
           (check-equal-type!
            (type-of-expression cuerpo (extend-tenv ids tipos tenv-for-body))
            tipo-ret
            cuerpo))
         idss tiposs cuerpos tipos-ret)
        (type-of-expression body tenv-for-body)))))

(define type-of-new-exp
  (lambda (nombre ids rands exp tenv)
    (let ((declarado (buscar-registro nombre))
          (rand-types (types-of-expressions rands tenv)))
      (begin
        (verificar-campos nombre (cadr declarado) ids)
        (for-each (lambda (id encontrado rand)
                    (check-equal-type!
                     encontrado
                     (list-ref (caddr declarado) (indice-de id (cadr declarado) 0))
                     rand))
                  ids rand-types rands)
        (registro-tipo nombre)))))

(define type-of-field-exp
  (lambda (e id exp tenv)
    (let ((t (type-of-expression e tenv)))
      (if (sin-retorno? t)
          t
          (cases tipo t
            (registro-tipo (nombre)
              (let ((declarado (buscar-registro nombre)))
                (if (memq id (cadr declarado))
                    (list-ref (caddr declarado) (indice-de id (cadr declarado) 0))
                    (eopl:error 'type-of-expression
                                "El registro ~s no tiene el campo ~s en: ~a"
                                nombre id (unparse-expresion exp)))))
            (else (eopl:error 'type-of-expression
                              "En field se esperaba un registro y se encontro ~a en: ~a"
                              (type-to-external-form t) (unparse-expresion exp))))))))

;; ---------- tipos de las primitivas ----------
(define exigir-n-operandos
  (lambda (n rand-types exp)
    (if (= (length rand-types) n)
        #t
        (eopl:error 'type-of-primitive
                    "Se esperaban ~a operandos y llegaron ~a en: ~a"
                    n (length rand-types) (unparse-expresion exp)))))

;; dos operandos del mismo tipo numerico; devuelve ese tipo
(define tipo-aritmetico
  (lambda (rand-types exp)
    (begin
      (exigir-n-operandos 2 rand-types exp)
      (check-equal-type! (cadr rand-types) (car rand-types) exp)
      (let ((t (if (sin-retorno? (car rand-types)) (cadr rand-types) (car rand-types))))
        (cond
          ((sin-retorno? t) (int-tipo))
          ((or (equal? t (int-tipo)) (equal? t (float-tipo))) t)
          (else (eopl:error 'type-of-primitive
                            "Se esperaba int o float y se encontro ~a en: ~a"
                            (type-to-external-form t) (unparse-expresion exp))))))))

;; n operandos bool; devuelve bool
(define tipo-booleano
  (lambda (n rand-types exp)
    (begin
      (exigir-n-operandos n rand-types exp)
      (for-each (lambda (t) (check-equal-type! t (bool-tipo) exp)) rand-types)
      (bool-tipo))))

(define type-of-primitive
  (lambda (prim rand-types exp)
    (cases primitiva prim
      (suma-prim () (tipo-aritmetico rand-types exp))
      (resta-prim () (tipo-aritmetico rand-types exp))
      (mult-prim () (tipo-aritmetico rand-types exp))
      (div-prim () (tipo-aritmetico rand-types exp))
      ;; % solo acepta enteros
      (mod-prim ()
        (begin
          (exigir-n-operandos 2 rand-types exp)
          (check-equal-type! (car rand-types) (int-tipo) exp)
          (check-equal-type! (cadr rand-types) (int-tipo) exp)
          (int-tipo)))
      (mayor-prim () (begin (tipo-aritmetico rand-types exp) (bool-tipo)))
      (menor-prim () (begin (tipo-aritmetico rand-types exp) (bool-tipo)))
      (mayor-igual-prim () (begin (tipo-aritmetico rand-types exp) (bool-tipo)))
      (menor-igual-prim () (begin (tipo-aritmetico rand-types exp) (bool-tipo)))
      (igual-prim ()
        (begin
          (exigir-n-operandos 2 rand-types exp)
          (check-equal-type! (cadr rand-types) (car rand-types) exp)
          (bool-tipo)))
      (diferente-prim ()
        (begin
          (exigir-n-operandos 2 rand-types exp)
          (check-equal-type! (cadr rand-types) (car rand-types) exp)
          (bool-tipo)))
      (and-prim () (tipo-booleano 2 rand-types exp))
      (or-prim () (tipo-booleano 2 rand-types exp))
      (not-prim () (tipo-booleano 1 rand-types exp))
      (concat-prim ()
        (begin
          (for-each (lambda (t) (check-equal-type! t (string-tipo) exp)) rand-types)
          (string-tipo)))
      (length-prim ()
        (begin
          (exigir-n-operandos 1 rand-types exp)
          (check-equal-type! (car rand-types) (string-tipo) exp)
          (int-tipo)))
      (to-string-prim ()
        (begin
          (exigir-n-operandos 1 rand-types exp)
          (string-tipo)))
      (to-number-prim ()
        (begin
          (exigir-n-operandos 1 rand-types exp)
          (check-equal-type! (car rand-types) (string-tipo) exp)
          (int-tipo)))
      (print-prim ()
        (begin
          (exigir-n-operandos 1 rand-types exp)
          (unit-tipo))))))


;;; ==========================================================
;;; 8. Interpretador
;;; ==========================================================

(define evaluar-programa
  (lambda (pgm)
    (begin
      (initialize-store!)
      (cases programa pgm
        (un-programa (decls cuerpo)
          (begin
            (registrar-declaraciones decls)
            (value-of cuerpo (ambiente-vacio))))))))

;; las cadenas y caracteres vienen con comillas desde el scanner
(define quitar-comillas
  (lambda (texto)
    (substring texto 1 (- (string-length texto) 1))))

;; quien es solo para el mensaje de error (deref o setref)
(define como-referencia
  (lambda (valor quien)
    (if (referencia? valor)
        valor
        (eopl:error quien "Se esperaba una referencia y se obtuvo: ~s" valor))))

(define exigir-booleano
  (lambda (valor)
    (if (boolean? valor)
        valor
        (eopl:error 'if "La prueba debe ser booleana y se obtuvo: ~s" valor))))

;; evalua una lista de expresiones de izquierda a derecha
(define evaluar-lista
  (lambda (exps amb)
    (map (lambda (e) (value-of e amb)) exps)))

;; begin: evalua todas y devuelve la ultima
(define evaluar-secuencia
  (lambda (primera resto amb)
    (let ((valor (value-of primera amb)))
      (if (null? resto)
          valor
          (evaluar-secuencia (car resto) (cdr resto) amb)))))

;; if con sus elif: va probando una prueba tras otra
(define evaluar-if
  (lambda (prueba entonces pruebas-elif entonces-elif sino amb)
    (if (exigir-booleano (value-of prueba amb))
        (value-of entonces amb)
        (if (null? pruebas-elif)
            (value-of sino amb)
            (evaluar-if (car pruebas-elif) (car entonces-elif)
                        (cdr pruebas-elif) (cdr entonces-elif)
                        sino amb)))))

(define aplicar-procedimiento
  (lambda (proc args)
    (if (procval? proc)
        (cases procval proc
          (closure (ids body env)
            (if (= (length ids) (length args))
                (value-of body (ambiente-extendido ids args env))
                (eopl:error 'apply "Se esperaban ~s argumentos y llegaron ~s"
                            (length ids) (length args)))))
        (eopl:error 'apply "Se esperaba un procedimiento y se obtuvo: ~s" proc))))

;; ---------- transacciones ----------

;; atomic: abre una transaccion y evalua el cuerpo. Si termina bien la
;; confirma; si aborta, la revierte y evalua el onfail con m ligado al mensaje.
(define evaluar-atomic
  (lambda (body id si-falla amb)
    (begin
      (abrir-transaccion)
      (let ((resultado (with-handlers ((senal-aborto? (lambda (senal) senal)))
                         (value-of body amb))))
        (if (senal-aborto? resultado)
            (begin
              (revertir-transaccion)
              (value-of si-falla
                        (ambiente-extendido (list id)
                                            (list (mensaje-del-aborto resultado))
                                            amb)))
            (begin
              (confirmar-transaccion)
              resultado))))))

(define mensaje-del-aborto
  (lambda (senal)
    (cases senal-aborto senal
      (un-aborto (mensaje) mensaje))))

;; abort: solo tiene sentido dentro de un atomic; lanza la señal que el
;; atomic mas cercano atrapa
(define evaluar-abort
  (lambda (e amb)
    (let ((mensaje (value-of e amb)))
      (cond
        ((not (string? mensaje))
         (eopl:error 'abort "abort exige una cadena y se obtuvo: ~s" mensaje))
        ((not (hay-transaccion?))
         (eopl:error 'abort "abort fuera de un bloque atomic: ~a" mensaje))
        (else (raise (un-aborto mensaje)))))))

;; ---------- registros ----------

;; new: construye un registro con todos sus campos, guardados en el orden declarado
(define evaluar-new
  (lambda (nombre ids exps amb)
    (let ((campos (cadr (buscar-registro nombre)))
          (valores (evaluar-lista exps amb)))
      (begin
        (verificar-campos nombre campos ids)
        (un-registro nombre campos
                     (map (lambda (campo) (list-ref valores (indice-de campo ids 0)))
                          campos))))))

;; field: el valor del campo; error claro si el campo no existe
(define evaluar-field
  (lambda (e id amb)
    (let ((valor (value-of e amb)))
      (if (registro? valor)
          (cases registro valor
            (un-registro (nombre campos valores)
              (if (memq id campos)
                  (list-ref valores (indice-de id campos 0))
                  (eopl:error 'field "El registro ~s no tiene el campo ~s" nombre id))))
          (eopl:error 'field "Se esperaba un registro y se obtuvo: ~s" valor)))))

(define value-of
  (lambda (exp amb)
    (cases expresion exp
      (lit-exp (n) n)
      (flotante-exp (f) f)
      (cadena-exp (c) (quitar-comillas c))
      (caracter-exp (c) (string-ref c 1))
      (true-exp () #t)
      (false-exp () #f)
      (unit-exp () valor-unit)
      (var-exp (id) (apply-env amb id))
      ;; las ligaduras se evaluan en el ambiente de afuera
      (let-exp (ids exps body)
        (value-of body (ambiente-extendido ids (evaluar-lista exps amb) amb)))
      (ref-exp (e) (newref (value-of e amb)))
      (deref-exp (e)
        (deref (como-referencia (value-of e amb) 'deref)))
      (set-exp (e1 e2)
        (let ((ref (como-referencia (value-of e1 amb) 'setref)))
          (let ((valor (value-of e2 amb)))
            (begin (setref! ref valor)
                   valor-unit))))
      (begin-exp (primera resto) (evaluar-secuencia primera resto amb))
      (if-exp (prueba entonces pruebas-elif entonces-elif sino)
        (evaluar-if prueba entonces pruebas-elif entonces-elif sino amb))
      (while-exp (condicion body)
        (letrec ((ciclo (lambda ()
                          (if (exigir-booleano (value-of condicion amb))
                              (begin (value-of body amb) (ciclo))
                              valor-unit))))
          (ciclo)))
      (prim-exp (prim args)
        (evaluar-primitiva prim (evaluar-lista args amb)))
      (proc-exp (ids tipos body) (closure ids body amb))
      (apply-exp (rator rands)
        (let ((proc (value-of rator amb)))
          (aplicar-procedimiento proc (evaluar-lista rands amb))))
      (letrec-exp (tipos-ret procnames idss tiposs cuerpos body)
        (value-of body (ambiente-extendido-recursivo procnames idss cuerpos amb)))
      (atomic-exp (body id si-falla)
        (evaluar-atomic body id si-falla amb))
      (abort-exp (e)
        (evaluar-abort e amb))
      (new-exp (nombre ids exps)
        (evaluar-new nombre ids exps amb))
      (field-exp (e id)
        (evaluar-field e id amb)))))

;; ---------- primitivas ----------

;; revisa que lleguen dos numeros y devuelve la lista de argumentos
(define dos-numeros
  (lambda (nombre args)
    (if (and (= (length args) 2)
             (number? (car args))
             (number? (cadr args)))
        args
        (eopl:error nombre "Se esperaban dos numeros y llegaron: ~s" args))))

(define dos-booleanos
  (lambda (nombre args)
    (if (and (= (length args) 2)
             (boolean? (car args))
             (boolean? (cadr args)))
        args
        (eopl:error nombre "Se esperaban dos booleanos y llegaron: ~s" args))))

(define un-argumento
  (lambda (nombre args)
    (if (= (length args) 1)
        (car args)
        (eopl:error nombre "Se esperaba un solo argumento y llegaron: ~s" args))))

(define todas-cadenas?
  (lambda (lista)
    (cond ((null? lista) #t)
          ((string? (car lista)) (todas-cadenas? (cdr lista)))
          (else #f))))

;; los numeros se comparan con = y lo demas con equal?
(define son-iguales?
  (lambda (a b)
    (if (and (number? a) (number? b))
        (= a b)
        (equal? a b))))

;; evaluar-primitiva: Primitiva x Lista(Valor) -> Valor
(define evaluar-primitiva
  (lambda (prim args)
    (cases primitiva prim
      (suma-prim () (apply + (dos-numeros '+ args)))
      (resta-prim () (apply - (dos-numeros '- args)))
      (mult-prim () (apply * (dos-numeros '* args)))
      ;; entre enteros / es division entera
      (div-prim ()
        (let ((a (car (dos-numeros '/ args)))
              (b (cadr args)))
          (cond ((zero? b) (eopl:error '/ "Division por cero"))
                ((and (exact? a) (exact? b)) (quotient a b))
                (else (/ a b)))))
      ;; % solo acepta enteros
      (mod-prim ()
        (let ((a (car (dos-numeros '% args)))
              (b (cadr args)))
          (cond ((not (and (exact? a) (exact? b)))
                 (eopl:error '% "% solo acepta enteros"))
                ((zero? b) (eopl:error '% "Division por cero"))
                (else (remainder a b)))))
      (mayor-prim () (apply > (dos-numeros '> args)))
      (menor-prim () (apply < (dos-numeros '< args)))
      (mayor-igual-prim () (apply >= (dos-numeros '>= args)))
      (menor-igual-prim () (apply <= (dos-numeros '<= args)))
      (igual-prim ()
        (if (= (length args) 2)
            (son-iguales? (car args) (cadr args))
            (eopl:error '== "Se esperaban dos argumentos")))
      (diferente-prim ()
        (if (= (length args) 2)
            (not (son-iguales? (car args) (cadr args)))
            (eopl:error '!= "Se esperaban dos argumentos")))
      (and-prim ()
        (let ((bools (dos-booleanos 'and args)))
          (and (car bools) (cadr bools))))
      (or-prim ()
        (let ((bools (dos-booleanos 'or args)))
          (or (car bools) (cadr bools))))
      (not-prim ()
        (let ((b (un-argumento 'not args)))
          (if (boolean? b)
              (not b)
              (eopl:error 'not "Se esperaba un booleano: ~s" b))))
      (concat-prim ()
        (if (todas-cadenas? args)
            (apply string-append args)
            (eopl:error 'concat "concat exige cadenas: ~s" args)))
      (length-prim ()
        (let ((c (un-argumento 'length args)))
          (if (string? c)
              (string-length c)
              (eopl:error 'length "Se esperaba una cadena: ~s" c))))
      (to-string-prim ()
        (valor->cadena (un-argumento 'to-string args)))
            ;; to-number devuelve un entero (es lo que el chequeador le asigna)
      (to-number-prim ()
        (let ((c (un-argumento 'to-number args)))
          (let ((n (if (string? c) (string->number c) #f)))
            (if (and n (integer? n) (exact? n))
                n
                (eopl:error 'to-number "No se puede convertir a entero: ~s" c)))))
      ;; print escribe en consola y devuelve unit
      (print-prim ()
        (begin (display (valor->cadena (un-argumento 'print args)))
               (newline)
               valor-unit)))))

;;; ==========================================================
;;; 9. Interfaz
;;; ==========================================================

(define interpretar
  (lambda (texto)
    (let ((pgm (scan&parse texto)))
      (begin
        (chequear-programa pgm)
        (evaluar-programa pgm)))))

;; Lo que usan las baterías: un texto de TxLang-UV y el valor como texto.
(define correr
  (lambda (texto) (valor->texto (interpretar texto))))

(provide (all-defined-out))