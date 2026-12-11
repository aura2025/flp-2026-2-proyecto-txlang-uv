#lang eopl
;Autores: Aura Maria Pelaez Luna 2459422-3743, Valentina Valencia Lopez 2459626-3743, Juan Felipe Aristizabal 2459364-3743
#|
  Batería de pruebas del interpretador de TxLang-UV.

  Cada prueba compara el texto que devuelve `correr` con el que se espera, o
  comprueba que un programa se rechace. La primera entrega deja aquí al
  menos 15 programas que cubran todo su alcance; la segunda, al menos 20 que
  cubran el proyecto completo y al menos 5 programas mal tipados con el
  error que el chequeador reporta en cada uno.

  Se ejecuta con:  racket pruebas-txlang.rkt
|#

(require (only-in racket/base with-handlers exn:fail? exn-message))
(require "interprete-txlang.rkt")

(define pasadas 0)
(define fallidas 0)

;; Corre el programa y, si aborta, devuelve el mensaje precedido de ERROR.
(define intentar
  (lambda (texto)
    (with-handlers ((exn:fail? (lambda (e) (string-append "ERROR: " (exn-message e)))))
      (correr texto))))

(define empieza-con-error?
  (lambda (texto)
    (and (>= (string-length texto) 5) (string=? (substring texto 0 5) "ERROR"))))

(define verificar
  (lambda (etiqueta obtenido esperado)
    (if (string=? obtenido esperado)
        (begin (set! pasadas (+ pasadas 1))
               (eopl:printf "  ok    ~a~%" etiqueta))
        (begin (set! fallidas (+ fallidas 1))
               (eopl:printf "  FALLA ~a: se esperaba ~s y llegó ~s~%"
                            etiqueta esperado obtenido)))))

;; El programa devuelve el texto esperado.
(define prueba
  (lambda (etiqueta texto esperado)
    (verificar etiqueta (intentar texto) esperado)))

;; El chequeador asigna al programa el tipo esperado.
(define prueba-tipo
  (lambda (etiqueta texto esperado)
    (verificar etiqueta
               (with-handlers ((exn:fail? (lambda (e) (string-append "ERROR: " (exn-message e)))))
                 (tipo-del-programa texto))
               esperado)))

;; El programa se rechaza, por el chequeador o por el intérprete.
(define prueba-rechazo
  (lambda (etiqueta texto)
    (let ((r (intentar texto)))
      (if (empieza-con-error? r)
          (begin (set! pasadas (+ pasadas 1))
                 (eopl:printf "  ok    ~a  [~a]~%" etiqueta r))
          (begin (set! fallidas (+ fallidas 1))
                 (eopl:printf "  FALLA ~a: se esperaba un rechazo y llegó ~s~%" etiqueta r))))))

;; unparse del árbol de un texto vuelve a parsear al mismo árbol.
(define ida-y-vuelta
  (lambda (etiqueta texto)
    (let ((una (unparse (scan&parse texto))))
      (verificar etiqueta (unparse (scan&parse una)) una))))

;; ---- ayudas de la segunda entrega ----

;; el texto contiene el fragmento
(define contiene?
  (lambda (texto fragmento)
    (cond ((< (string-length texto) (string-length fragmento)) #f)
          ((string=? (substring texto 0 (string-length fragmento)) fragmento) #t)
          (else (contiene? (substring texto 1 (string-length texto)) fragmento)))))

;; el programa se rechaza y el mensaje dice lo que se espera
(define prueba-rechazo-con
  (lambda (etiqueta texto fragmento)
    (let ((r (intentar texto)))
      (verificar etiqueta
                 (if (and (empieza-con-error? r) (contiene? r fragmento)) "rechazado" r)
                 "rechazado"))))

;; compara el contenido del almacen (celdas con numeros) con lo esperado
(define prueba-almacen
  (lambda (etiqueta esperado)
    (verificar etiqueta (unir (map number->string el-almacen) ",") esperado)))


;;; ==========================================================
;;; Primera entrega: léxico, gramática, unparse y núcleo
;;; ==========================================================

(eopl:printf "~%== Primera entrega ==~%")

(prueba "literal entero" "42" "42")
(ida-y-vuelta "unparse de un literal" "42")

;; Agregue aquí las pruebas de la primera entrega: literales de cada clase,
;; let, ref/deref/set, begin, if con elif, while, cada primitiva, proc y
;; apply, letrec con recursión mutua. Por ejemplo:
;;
;; (prueba "let y suma" "let a = 1, b = 2 in +(a, b) end" "3")
;; (prueba "una celda" "let c = ref(0) in begin set c := 5; deref(c) end end" "5")
;; (prueba-rechazo "if con prueba no booleana" "if 1 then 2 else 3 end")
;; literales
(prueba "entero negativo" "-7" "-7")
(prueba "flotante" "3.14" "3.14")
(prueba "cadena" "\"hola\"" "\"hola\"")
(prueba "caracter" "'a'" "'a'")
(prueba "booleano" "true" "true")
(prueba "unit" "unit" "unit")
;; comentarios
(prueba "comentario de linea" "// hola\n+(1, 2)" "3")
(prueba "comentario de bloque" "#| un bloque |# +(1, 2)" "3")
;; primitivas
(prueba "aritmetica" "*(-(10, 4), 2)" "12")
(prueba "division entera" "/(7, 2)" "3")
(prueba "division flotante" "/(7.0, 2.0)" "3.5")
(prueba "modulo" "%(7, 2)" "1")
(prueba "modulo negativo" "%(-7, 2)" "-1")
(prueba "relacional" "<(1, 2)" "true")
(prueba "mayor o igual" ">=(2, 2)" "true")
(prueba "diferente" "!=(1, 2)" "true")
(prueba "igualdad de cadenas" "==(\"a\", \"a\")" "true")
(prueba "booleanas" "and(true, not(false))" "true")
(prueba "or" "or(false, false)" "false")
(prueba "concat" "concat(\"ab\", \"cd\")" "\"abcd\"")
(prueba "length" "length(\"hola\")" "4")
(prueba "to-string" "to-string(42)" "\"42\"")
(prueba "to-number" "to-number(concat(\"1\", \"7\"))" "17")
;; let, if, while, begin
(prueba "let" "let a = 1, b = 2 in +(a, b) end" "3")
(prueba "let: las ligaduras no se ven entre si" "let x = 1 in let x = 2, y = x in y end end" "1")
(prueba "if con elif" "if false then 1 elif true then 2 else 3 end" "2")
(prueba "begin" "begin 1; 2; 3 end" "3")
(prueba "while"
        "let c = ref(0) in begin while <(deref(c), 5) do set c := +(deref(c), 1) end; deref(c) end end"
        "5")
(prueba "print devuelve unit" "begin print(\"hola\"); 5 end" "5")
;; almacen
(prueba "una celda" "let c = ref(0) in begin set c := 5; deref(c) end end" "5")
(prueba "anexo 1"
        "let c = ref(0) in begin set c := +(deref(c), 1); set c := +(deref(c), 1); deref(c) end end"
        "2")
(prueba "anexo 7: referencia como argumento"
        "let celda = ref(10), duplicar = proc (r: ref(int)) set r := *(deref(r), 2) end in begin apply duplicar (celda); apply duplicar (celda); deref(celda) end end"
        "40")
;; procedimientos y letrec
(prueba "proc y apply" "let suma = proc (a: int, b: int) +(a, b) end in apply suma (3, 4) end" "7")
(prueba "alcance lexico"
        "let x = 10 in let f = proc (y: int) +(x, y) end in let x = 100 in apply f (1) end end end"
        "11")
(prueba "anexo 6: letrec"
        "letrec int fact (n: int) = if ==(n, 0) then 1 else *(n, apply fact (-(n, 1))) end in apply fact (5) end"
        "120")
(prueba "recursion mutua"
        "letrec bool par (n: int) = if ==(n, 0) then true else apply impar (-(n, 1)) end bool impar (n: int) = if ==(n, 0) then false else apply par (-(n, 1)) end in apply par (10) end"
        "true")
;; errores
(prueba-rechazo "if con prueba no booleana" "if 1 then 2 else 3 end")
(prueba-rechazo "deref de un no referencia" "deref(5)")
(prueba-rechazo "set sobre un no referencia" "set 5 := 3")
(prueba-rechazo "division por cero" "/(1, 0)")
(prueba-rechazo "variable no ligada" "x")
(prueba-rechazo "apply de un no procedimiento" "apply 5 (1)")
;; unparse
(ida-y-vuelta "unparse let" "let a = 1, b = 2 in +(a, b) end")
(ida-y-vuelta "unparse if" "if true then 1 elif false then 2 else 3 end")
(ida-y-vuelta "unparse proc" "let f = proc (x: int, r: ref(int)) x end in apply f (1, ref(2)) end")
(ida-y-vuelta "unparse letrec" "letrec int f (n: int) = n in apply f (1) end")
(ida-y-vuelta "unparse tipo procedimiento" "let g = proc (h: (int, int -> bool)) h end in 1 end")
(ida-y-vuelta "unparse atomic" "let s = ref(1) in atomic set s := 2 onfail (m) print(m) end end")
(ida-y-vuelta "unparse registro" "record Cuenta { titular: string, saldo: ref(int) } let c = new Cuenta { titular = \"Ana\", saldo = ref(300) } in deref(field(c, saldo)) end")
(ida-y-vuelta "unparse abort" "atomic abort(\"x\") onfail (m) 0 end")

;;; ==========================================================
;;; Segunda entrega: transacciones, registros y tipos
;;; ==========================================================

(eopl:printf "~%== Segunda entrega ==~%")

;; ---- almacen con transacciones (directo sobre el TAD) ----
(initialize-store!) (newref 1) (newref 2)
(abrir-transaccion)
(setref! (a-ref 0) 10) (setref! (a-ref 0) 20) (setref! (a-ref 1) 30) (newref 99)
(prueba-almacen "dentro de la transaccion se ve lo escrito" "20,30,99")
(revertir-transaccion)
(prueba-almacen "revertir deja el almacen como al entrar" "1,2")

(initialize-store!) (newref 1)
(abrir-transaccion) (setref! (a-ref 0) 5) (confirmar-transaccion)
(prueba-almacen "confirmar deja las escrituras" "5")

(initialize-store!) (newref 1) (newref 2)
(abrir-transaccion) (setref! (a-ref 0) 10)
(abrir-transaccion) (setref! (a-ref 0) 11) (setref! (a-ref 1) 22)
(revertir-transaccion)
(prueba-almacen "la hija que aborta revierte solo lo suyo" "10,2")

(initialize-store!) (newref 1) (newref 2)
(abrir-transaccion) (setref! (a-ref 0) 10)
(abrir-transaccion) (setref! (a-ref 0) 11) (setref! (a-ref 1) 22)
(confirmar-transaccion)
(revertir-transaccion)
(prueba-almacen "si el padre aborta se deshace tambien lo de la hija" "1,2")

;; ---- transacciones en programas ----
(prueba "atomic confirma"
        "let c = ref(1) in begin atomic set c := 5 onfail (m) unit end; deref(c) end end" "5")
(prueba "el bloque devuelve el valor del cuerpo" "atomic 7 onfail (m) 0 end" "7")
(prueba "dentro del bloque deref ve lo escrito"
        "let c = ref(1) in atomic begin set c := 2; deref(c) end onfail (m) 0 end end" "2")
(prueba "abort revierte"
        "let c = ref(1) in begin atomic begin set c := 9; abort(\"x\") end onfail (m) unit end; deref(c) end end"
        "1")
(prueba "el manejador recibe el mensaje" "atomic abort(\"falla\") onfail (m) m end" "\"falla\"")
(prueba "una celda creada dentro se descarta"
        "let a = ref(ref(0)) in begin atomic begin set a := ref(5); abort(\"x\") end onfail (m) unit end; deref(deref(a)) end end"
        "0")
(prueba "la hija revierte solo lo suyo"
        "let a = ref(1) in begin atomic begin set a := 2; atomic begin set a := 3; abort(\"h\") end onfail (m) unit end end onfail (m) unit end; deref(a) end end"
        "2")
(prueba "un aborto en el manejador lo atrapa el padre"
        "atomic atomic abort(\"a\") onfail (m) abort(\"b\") end onfail (m2) m2 end"
        "\"b\"")
(prueba-rechazo "abort fuera de atomic" "abort(\"x\")")
(prueba-rechazo "abort en el manejador sin padre" "atomic abort(\"a\") onfail (m) abort(\"b\") end")

;; ---- registros ----
(prueba "campos en cualquier orden"
        "record Punto { x: int, y: int } let p = new Punto { y = 2, x = 1 } in field(p, x) end" "1")
(prueba "registro como argumento"
        "record P { x: int } let f = proc (p: P) field(p, x) end in apply f (new P { x = 3 }) end" "3")
(prueba "campo mutable"
        "record C { saldo: ref(int) } let c = new C { saldo = ref(10) } in begin set field(c, saldo) := 20; deref(field(c, saldo)) end end"
        "20")
(prueba-rechazo-con "campo inexistente"
        "record P { x: int } let p = new P { x = 1 } in field(p, z) end" "no tiene el campo")
(prueba-rechazo-con "falta un campo"
        "record P { x: int, y: int } new P { x = 1 }" "le falta el campo")
(prueba-rechazo-con "sobra un campo"
        "record P { x: int } new P { x = 1, y = 2 }" "no tiene el campo")
(prueba-rechazo-con "registro no declarado" "new Q { x = 1 }" "no esta declarado")
(prueba-rechazo-con "campo con otro tipo" "record P { x: int } new P { x = true }" "Se esperaba int y se encontro bool")

;; ---- tipos ----
(prueba-tipo "tipo de un proc" "proc (x: int) x end" "(int -> int)")
(prueba-tipo "tipo de ref" "ref(true)" "ref(bool)")
(prueba-tipo "tipo de deref" "let c = ref(1) in deref(c) end" "int")
(prueba-tipo "tipo de atomic" "atomic 1 onfail (m) 2 end" "int")
(prueba-tipo "abort cabe en cualquier rama" "if true then abort(\"x\") else 1 end" "int")
(prueba-tipo "tipo de un registro" "record P { x: int } new P { x = 1 }" "P")

;; ---- programas mal tipados (no se evaluan) ----
(prueba-rechazo-con "anexo 9: set de int en ref(bool)"
        "let bandera = ref(true) in set bandera := 1 end" "Se esperaba bool y se encontro int")
(prueba-rechazo-con "anexo 9: deref de un entero" "deref(5)" "En deref se esperaba ref(T) y se encontro int")
(prueba-rechazo-con "suma de int y bool" "+(1, true)" "Se esperaba int y se encontro bool")
(prueba-rechazo-con "if con prueba int" "if 1 then 2 else 3 end" "Se esperaba bool y se encontro int")
(prueba-rechazo-con "ramas de distinto tipo" "if true then 1 else \"a\" end" "Se esperaba int y se encontro string")
(prueba-rechazo-con "apply de un entero" "apply 5 (1)" "En apply se esperaba un procedimiento")
(prueba-rechazo-con "argumento de otro tipo"
        "let f = proc (x: int) x end in apply f (true) end" "Se esperaba int y se encontro bool")
(prueba-rechazo-con "letrec con cuerpo de otro tipo"
        "letrec int f (n: int) = true in apply f (1) end" "Se esperaba int y se encontro bool")
(prueba-rechazo-con "atomic con cuerpo y onfail distintos"
        "atomic 1 onfail (m) \"a\" end" "Se esperaba int y se encontro string")
(prueba-rechazo-con "abort con un no string" "atomic abort(5) onfail (m) 0 end" "Se esperaba string y se encontro int")
(prueba-rechazo-con "while con condicion int" "while 1 do 2 end" "Se esperaba bool y se encontro int")
(prueba-rechazo-con "modulo con flotantes" "%(1.0, 2.0)" "Se esperaba int y se encontro float")
(prueba "un programa mal tipado no se evalua"
        "begin print(\"no deberia imprimirse\"); +(1, true) end"
        "ERROR: check-equal-type!: Se esperaba int y se encontro bool en: +(1, true)")

;;; ==========================================================
;;; Resumen
;;; ==========================================================

(eopl:printf "~%==========================================~%")
(eopl:printf "  pasadas ~s, fallidas ~s~%" pasadas fallidas)
(eopl:printf "==========================================~%")
