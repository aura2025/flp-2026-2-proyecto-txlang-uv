# Informe de AST — Proyecto final: TxLang-UV

**Curso:** Fundamentos de Interpretación y Compilación de Lenguajes
de Programación — Universidad del Valle, Sede Tuluá.

**Integrantes del grupo:**

| Nombre | Código | Correo institucional |
|--------|--------|----------------------|
| Juan Felipe Aristizabal | 2459364-3743 | juan.felipe.aristizabal@correounivalle.edu.co |
| Aura Maria Pelaez Luna | 2459422-3743 | aura.pelaez@correounivalle.edu.co |
| Valentina Valencia Lopez | 2459626-3743 | valentina.valencia.lopez@correounivalle.edu.co |

Los árboles de la sección 2 no se dibujaron a mano: se generaron recorriendo
el valor que devuelve `scan&parse` del interpretador (`interprete-txlang.rkt`).
Cada nodo interno es una variante del `define-datatype` que crea SLLGEN y cada
hoja verde es un dato del token: un identificador, un número o una cadena. Los
valores y tipos que se citan salen de correr cada programa con `correr` y
`tipo-del-programa`.

---

## 1. Especificación léxica y gramática

### 1.1 Especificación léxica

El scanner de SLLGEN recorre el texto y produce tokens. Cuando dos reglas
reconocen un prefijo, gana el token **más largo**, y las palabras entre comillas
de la gramática (`let`, `in`, `atomic`, `+`…) son palabras reservadas, no
identificadores.

| Token | Expresión regular (SLLGEN) | Acción | Ejemplos |
|---|---|---|---|
| `espacio` | `whitespace` | se ignora | espacios, tabs, saltos |
| `comentario-linea` | `"//" (arbno (not #\newline))` | se ignora | `// nota` |
| `comentario-bloque` | `"#\|" (arbno (not #\\|)) "\|#"` | se ignora | `#\| bloque \|#` |
| `identificador` | `letter (arbno (or letter digit "-" "_" "?"))` | `symbol` | `x`, `es-par?`, `saldo_1` |
| `numero` | `digit (arbno digit)` y `"-" digit (arbno digit)` | `number` | `42`, `-7` |
| `flotante` | `digit (arbno digit) "." digit (arbno digit)`, con o sin `-` | `number` | `3.14`, `-0.5` |
| `cadena` | `"\"" (arbno (not #\")) "\""` | `string` (con comillas) | `"hola"` |
| `caracter` | `"'" any "'"` | `string` (con comillas) | `'a'` |

Decisiones y casos límite:

- **Negativo frente a resta.** El `-` solo forma parte de un número si va
  **pegado** a un dígito. `-7` es un literal; en `-(5, 2)` el `-` va seguido de
  `(`, así que es la primitiva resta. Por eso `-(n, 1)` funciona dentro de
  `letrec`.
- **Entero frente a flotante.** Con la regla del token más largo, `3.14` es un
  flotante y no `3` seguido de `.14`.
- **Comentario de bloque.** No puede contener `|`: es una limitación de las
  expresiones regulares de SLLGEN, que no permiten excluir una secuencia de dos
  caracteres.
- **Cadenas y caracteres.** El token conserva sus comillas; `value-of` las quita
  (`quitar-comillas` y `string-ref c 1`). Así `unparse` puede devolver el token
  tal cual.

### 1.2 Gramática

Notación: a la izquierda la producción concreta y, debajo, el constructor del
`define-datatype` que genera SLLGEN con sus campos. `{X}*` es `arbno`
(cero o más) y `{X}*(,)` es `separated-list` con ese separador.

```bnf
<programa>      ::= {<decl-registro>}* <expresion>
                    un-programa(decls, cuerpo)

<decl-registro> ::= record <identificador> { {<identificador> : <tipo>}*(,) }
                    a-record(nombre, campos, tipos)

<tipo> ::= int                                   int-tipo()
         | float                                 float-tipo()
         | bool                                  bool-tipo()
         | string                                string-tipo()
         | char                                  char-tipo()
         | unit                                  unit-tipo()
         | ref ( <tipo> )                        ref-tipo(t)
         | ( {<tipo>}*(,) -> <tipo> )           proc-tipo(tipos-args, tipo-ret)
         | <identificador>                       registro-tipo(id)

<expresion> ::= <numero>                         lit-exp(n)
              | <flotante>                       flotante-exp(f)
              | <cadena>                         cadena-exp(c)
              | <caracter>                       caracter-exp(c)
              | true                             true-exp()
              | false                            false-exp()
              | unit                             unit-exp()
              | <identificador>                  var-exp(id)
              | let {<identificador> = <expresion>}*(,) in <expresion> end
                                                 let-exp(ids, exps, body)
              | ref ( <expresion> )              ref-exp(e)
              | deref ( <expresion> )            deref-exp(e)
              | set <expresion> := <expresion>   set-exp(e1, e2)
              | begin <expresion> {; <expresion>}* end
                                                 begin-exp(primera, resto)
              | if <expresion> then <expresion> {elif <expresion> then <expresion>}*
                else <expresion> end
                                                 if-exp(prueba, entonces, pruebas-elif,
                                                        entonces-elif, sino)
              | while <expresion> do <expresion> end
                                                 while-exp(condicion, body)
              | <primitiva> ( {<expresion>}*(,) )
                                                 prim-exp(prim, args)
              | proc ( {<identificador> : <tipo>}*(,) ) <expresion> end
                                                 proc-exp(ids, tipos, body)
              | apply <expresion> ( {<expresion>}*(,) )
                                                 apply-exp(rator, rands)
              | letrec {<tipo> <identificador> ( {<identificador> : <tipo>}*(,) )
                        = <expresion>}* in <expresion> end
                                                 letrec-exp(tipos-ret, nombres, idss,
                                                            tiposs, cuerpos, body)
              | atomic <expresion> onfail ( <identificador> ) <expresion> end
                                                 atomic-exp(body, id, si-falla)
              | abort ( <expresion> )            abort-exp(e)
              | new <identificador> { {<identificador> = <expresion>}*(,) }
                                                 new-exp(nombre, ids, exps)
              | field ( <expresion> , <identificador> )
                                                 field-exp(e, id)

<primitiva> ::= + | - | * | / | %                suma-prim() resta-prim() mult-prim()
                                                 div-prim() mod-prim()
              | > | < | >= | <= | == | !=        mayor-prim() menor-prim() mayor-igual-prim()
                                                 menor-igual-prim() igual-prim() diferente-prim()
              | and | or | not                   and-prim() or-prim() not-prim()
              | concat | length                  concat-prim() length-prim()
              | to-string | to-number | print    to-string-prim() to-number-prim() print-prim()
```

### 1.3 Decisiones gramaticales

- **Primitivas prefijas** (`+(1, 2)`). Con la primitiva como primer hijo de
  `prim-exp`, la gramática es LL(1) y no hacen falta reglas de precedencia ni de
  asociatividad.
- **Una palabra clave al inicio de cada construcción** (`let`, `set`, `apply`,
  `new`, `field`…). SLLGEN decide qué producción usar mirando el primer token.
  Por ejemplo, sin `new`, `Cuenta { … }` empezaría como un `var-exp` y el parser
  no sabría que viene un registro.
- **Cierre explícito con `end`** en `let`, `begin`, `if`, `while`, `proc`,
  `letrec` y `atomic`. Así el cuerpo de una construcción nunca se confunde con
  lo que viene después.
- **`begin` exige al menos una expresión.** Por eso el constructor separa
  `primera` de la lista `resto`.
- **`elif` como lista.** Las pruebas y las ramas de los `elif` quedan en dos
  listas paralelas del mismo `if-exp`, en lugar de anidar `if` dentro del
  `else`. El evaluador recorre las dos listas a la vez.
- **Tipos en los parámetros y en `letrec`.** Cada parámetro declara su tipo y
  cada función de `letrec` su tipo de retorno. Así el chequeador puede asignar
  un tipo a todo sin inferencia.
- **Declaraciones de registro antes de la expresión.** `un-programa` recibe la
  lista de `record` y luego el cuerpo. Los nombres de registro quedan
  registrados antes de chequear y de evaluar.

---

## 2. Ejemplos de AST

Se presentan tres ejemplos de cada punto del proyecto. En cada uno va la
expresión concreta, el árbol en Mermaid (nodo interno = constructor, hoja verde
= dato del token) y la explicación.

### 2.1 Literales y primitivas

#### Ejemplo 1 — Suma de dos enteros

**Expresión concreta:**

```scheme
+(1, 2)
```

**AST:**

```mermaid
graph TD
  n1["prim-exp"]
  n2["suma-prim"]
  n1 --> n2
  n3["lit-exp"]
  n4["1"]:::hoja
  n3 --> n4
  n1 --> n3
  n5["lit-exp"]
  n6["2"]:::hoja
  n5 --> n6
  n1 --> n5
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** La raíz es `prim-exp`. Su primer hijo es la primitiva (`suma-prim`) y los demás son los argumentos, cada uno un `lit-exp`. Como la primitiva es prefija, el árbol no necesita reglas de precedencia: el orden lo da la gramática.

---

#### Ejemplo 2 — Primitivas de cadena anidadas

**Expresión concreta:**

```scheme
concat("ab", to-string(3))
```

**AST:**

```mermaid
graph TD
  n1["prim-exp"]
  n2["concat-prim"]
  n1 --> n2
  n3["cadena-exp"]
  n4["#quot;ab#quot;"]:::hoja
  n3 --> n4
  n1 --> n3
  n5["prim-exp"]
  n6["to-string-prim"]
  n5 --> n6
  n7["lit-exp"]
  n8["3"]:::hoja
  n7 --> n8
  n5 --> n7
  n1 --> n5
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** `concat` tiene dos argumentos: un `cadena-exp` y otro `prim-exp` con `to-string`. El token de la cadena guarda sus comillas (`"ab"`); `value-of` las quita con `quitar-comillas`. Valor: `"ab3"`.

---

#### Ejemplo 3 — Relacional y booleanas

**Expresión concreta:**

```scheme
and(<(1, 2), not(false))
```

**AST:**

```mermaid
graph TD
  n1["prim-exp"]
  n2["and-prim"]
  n1 --> n2
  n3["prim-exp"]
  n4["menor-prim"]
  n3 --> n4
  n5["lit-exp"]
  n6["1"]:::hoja
  n5 --> n6
  n3 --> n5
  n7["lit-exp"]
  n8["2"]:::hoja
  n7 --> n8
  n3 --> n7
  n1 --> n3
  n9["prim-exp"]
  n10["not-prim"]
  n9 --> n10
  n11["false-exp"]
  n9 --> n11
  n1 --> n9
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** Un `prim-exp` de `and` cuyos dos hijos también son `prim-exp`: `menor-prim` y `not-prim`. `false` es un `false-exp` sin campos, por eso es una hoja con solo el nombre de la variante. Valor: `true`.

---

### 2.2 Ambientes y `let`

#### Ejemplo 4 — Un `let` con dos ligaduras

**Expresión concreta:**

```scheme
let x = 1, y = 2 in +(x, y) end
```

**AST:**

```mermaid
graph TD
  n1["let-exp"]
  n2["x"]:::hoja
  n1 --> n2
  n3["y"]:::hoja
  n1 --> n3
  n4["lit-exp"]
  n5["1"]:::hoja
  n4 --> n5
  n1 --> n4
  n6["lit-exp"]
  n7["2"]:::hoja
  n6 --> n7
  n1 --> n6
  n8["prim-exp"]
  n9["suma-prim"]
  n8 --> n9
  n10["var-exp"]
  n11["x"]:::hoja
  n10 --> n11
  n8 --> n10
  n12["var-exp"]
  n13["y"]:::hoja
  n12 --> n13
  n8 --> n12
  n1 --> n8
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** `let-exp` tiene tres campos: la lista de identificadores (`x`, `y`), la lista de expresiones (`1`, `2`) y el cuerpo. El `separated-list` de la gramática produce las dos listas paralelas. Valor: `3`.

---

#### Ejemplo 5 — Sombra de una variable

**Expresión concreta:**

```scheme
let x = 1 in let x = 2 in x end end
```

**AST:**

```mermaid
graph TD
  n1["let-exp"]
  n2["x"]:::hoja
  n1 --> n2
  n3["lit-exp"]
  n4["1"]:::hoja
  n3 --> n4
  n1 --> n3
  n5["let-exp"]
  n6["x"]:::hoja
  n5 --> n6
  n7["lit-exp"]
  n8["2"]:::hoja
  n7 --> n8
  n5 --> n7
  n9["var-exp"]
  n10["x"]:::hoja
  n9 --> n10
  n5 --> n9
  n1 --> n5
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** El cuerpo del `let` externo es otro `let-exp`. Al evaluar, el ambiente interno liga `x = 2` delante del externo, y `apply-env` encuentra primero la ligadura más reciente. Valor: `2`.

---

#### Ejemplo 6 — Las ligaduras de un `let` no se ven entre sí

**Expresión concreta:**

```scheme
let x = 1 in let x = 2, y = x in y end end
```

**AST:**

```mermaid
graph TD
  n1["let-exp"]
  n2["x"]:::hoja
  n1 --> n2
  n3["lit-exp"]
  n4["1"]:::hoja
  n3 --> n4
  n1 --> n3
  n5["let-exp"]
  n6["x"]:::hoja
  n5 --> n6
  n7["y"]:::hoja
  n5 --> n7
  n8["lit-exp"]
  n9["2"]:::hoja
  n8 --> n9
  n5 --> n8
  n10["var-exp"]
  n11["x"]:::hoja
  n10 --> n11
  n5 --> n10
  n12["var-exp"]
  n13["y"]:::hoja
  n12 --> n13
  n5 --> n12
  n1 --> n5
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** En el `let` interno, la `x` de `y = x` es un `var-exp` que se evalúa en el ambiente de afuera (donde `x = 1`), porque `value-of` calcula todas las expresiones antes de extender el ambiente. Valor: `1`.

---

### 2.3 Almacén: `ref`, `deref` y `set`

#### Ejemplo 7 — Crear, escribir y leer una celda

**Expresión concreta:**

```scheme
let c = ref(0) in begin set c := 5; deref(c) end end
```

**AST:**

```mermaid
graph TD
  n1["let-exp"]
  n2["c"]:::hoja
  n1 --> n2
  n3["ref-exp"]
  n4["lit-exp"]
  n5["0"]:::hoja
  n4 --> n5
  n3 --> n4
  n1 --> n3
  n6["begin-exp"]
  n7["set-exp"]
  n8["var-exp"]
  n9["c"]:::hoja
  n8 --> n9
  n7 --> n8
  n10["lit-exp"]
  n11["5"]:::hoja
  n10 --> n11
  n7 --> n10
  n6 --> n7
  n12["deref-exp"]
  n13["var-exp"]
  n14["c"]:::hoja
  n13 --> n14
  n12 --> n13
  n6 --> n12
  n1 --> n6
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** `ref-exp` reserva la celda; dentro del `begin-exp`, `set-exp` tiene dos hijos (la referencia y el valor nuevo) y `deref-exp` uno. El identificador `c` nunca cambia: lo que cambia es el contenido de la celda. Valor: `5`.

---

#### Ejemplo 8 — `deref` de una referencia recién creada

**Expresión concreta:**

```scheme
deref(ref(true))
```

**AST:**

```mermaid
graph TD
  n1["deref-exp"]
  n2["ref-exp"]
  n3["true-exp"]
  n2 --> n3
  n1 --> n2
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** El árbol más pequeño con almacén: `deref-exp` sobre `ref-exp` sobre `true-exp`. Su tipo es `bool`, porque `ref(true)` es `ref(bool)` y `deref` le quita el `ref`.

---

#### Ejemplo 9 — Una referencia pasada a un procedimiento

**Expresión concreta:**

```scheme
let r = ref(10), f = proc (x: ref(int)) set x := 1 end in begin apply f (r); deref(r) end end
```

**AST:**

```mermaid
graph TD
  n1["let-exp"]
  n2["r"]:::hoja
  n1 --> n2
  n3["f"]:::hoja
  n1 --> n3
  n4["ref-exp"]
  n5["lit-exp"]
  n6["10"]:::hoja
  n5 --> n6
  n4 --> n5
  n1 --> n4
  n7["proc-exp"]
  n8["x"]:::hoja
  n7 --> n8
  n9["ref-tipo"]
  n10["int-tipo"]
  n9 --> n10
  n7 --> n9
  n11["set-exp"]
  n12["var-exp"]
  n13["x"]:::hoja
  n12 --> n13
  n11 --> n12
  n14["lit-exp"]
  n15["1"]:::hoja
  n14 --> n15
  n11 --> n14
  n7 --> n11
  n1 --> n7
  n16["begin-exp"]
  n17["apply-exp"]
  n18["var-exp"]
  n19["f"]:::hoja
  n18 --> n19
  n17 --> n18
  n20["var-exp"]
  n21["r"]:::hoja
  n20 --> n21
  n17 --> n20
  n16 --> n17
  n22["deref-exp"]
  n23["var-exp"]
  n24["r"]:::hoja
  n23 --> n24
  n22 --> n23
  n16 --> n22
  n1 --> n16
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** El parámetro del `proc-exp` lleva su tipo `ref-tipo` → `int-tipo` como hijo. `apply-exp` pasa `r`, y como la referencia es un valor, el procedimiento escribe en la misma celda que ve quien la creó. Valor: `1`.

---

### 2.4 Condicionales y ciclos

#### Ejemplo 10 — `if` con `elif`

**Expresión concreta:**

```scheme
if false then 1 elif true then 2 else 3 end
```

**AST:**

```mermaid
graph TD
  n1["if-exp"]
  n2["false-exp"]
  n1 --> n2
  n3["lit-exp"]
  n4["1"]:::hoja
  n3 --> n4
  n1 --> n3
  n5["true-exp"]
  n1 --> n5
  n6["lit-exp"]
  n7["2"]:::hoja
  n6 --> n7
  n1 --> n6
  n8["lit-exp"]
  n9["3"]:::hoja
  n8 --> n9
  n1 --> n8
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** `if-exp` tiene cinco campos: la prueba, la rama `then`, la lista de pruebas de los `elif`, la lista de sus ramas y el `else`. Aquí cada lista tiene un solo elemento. Valor: `2`.

---

#### Ejemplo 11 — `while` que cuenta hasta 3

**Expresión concreta:**

```scheme
let c = ref(0) in begin while <(deref(c), 3) do set c := +(deref(c), 1) end; deref(c) end end
```

**AST:**

```mermaid
graph TD
  n1["let-exp"]
  n2["c"]:::hoja
  n1 --> n2
  n3["ref-exp"]
  n4["lit-exp"]
  n5["0"]:::hoja
  n4 --> n5
  n3 --> n4
  n1 --> n3
  n6["begin-exp"]
  n7["while-exp"]
  n8["prim-exp"]
  n9["menor-prim"]
  n8 --> n9
  n10["deref-exp"]
  n11["var-exp"]
  n12["c"]:::hoja
  n11 --> n12
  n10 --> n11
  n8 --> n10
  n13["lit-exp"]
  n14["3"]:::hoja
  n13 --> n14
  n8 --> n13
  n7 --> n8
  n15["set-exp"]
  n16["var-exp"]
  n17["c"]:::hoja
  n16 --> n17
  n15 --> n16
  n18["prim-exp"]
  n19["suma-prim"]
  n18 --> n19
  n20["deref-exp"]
  n21["var-exp"]
  n22["c"]:::hoja
  n21 --> n22
  n20 --> n21
  n18 --> n20
  n23["lit-exp"]
  n24["1"]:::hoja
  n23 --> n24
  n18 --> n23
  n15 --> n18
  n7 --> n15
  n6 --> n7
  n25["deref-exp"]
  n26["var-exp"]
  n27["c"]:::hoja
  n26 --> n27
  n25 --> n26
  n6 --> n25
  n1 --> n6
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** `while-exp` tiene dos hijos: la condición (un `prim-exp` de `menor-prim`) y el cuerpo (un `set-exp`). El ciclo devuelve `unit`, por eso el `begin` termina con `deref(c)` para devolver el contador. Valor: `3`.

---

#### Ejemplo 12 — `begin` con `print`

**Expresión concreta:**

```scheme
begin print("a"); 7 end
```

**AST:**

```mermaid
graph TD
  n1["begin-exp"]
  n2["prim-exp"]
  n3["print-prim"]
  n2 --> n3
  n4["cadena-exp"]
  n5["#quot;a#quot;"]:::hoja
  n4 --> n5
  n2 --> n4
  n1 --> n2
  n6["lit-exp"]
  n7["7"]:::hoja
  n6 --> n7
  n1 --> n6
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** `begin-exp` guarda la primera expresión aparte (`primera`) y las demás en la lista `resto`. `print` escribe en la consola y devuelve `unit`; el valor del `begin` es el de la última expresión. Valor: `7`.

---

### 2.5 Procedimientos y recursión

#### Ejemplo 13 — Aplicar un procedimiento anónimo

**Expresión concreta:**

```scheme
apply proc (x: int, y: int) *(x, y) end (3, 4)
```

**AST:**

```mermaid
graph TD
  n1["apply-exp"]
  n2["proc-exp"]
  n3["x"]:::hoja
  n2 --> n3
  n4["y"]:::hoja
  n2 --> n4
  n5["int-tipo"]
  n2 --> n5
  n6["int-tipo"]
  n2 --> n6
  n7["prim-exp"]
  n8["mult-prim"]
  n7 --> n8
  n9["var-exp"]
  n10["x"]:::hoja
  n9 --> n10
  n7 --> n9
  n11["var-exp"]
  n12["y"]:::hoja
  n11 --> n12
  n7 --> n11
  n2 --> n7
  n1 --> n2
  n13["lit-exp"]
  n14["3"]:::hoja
  n13 --> n14
  n1 --> n13
  n15["lit-exp"]
  n16["4"]:::hoja
  n15 --> n16
  n1 --> n15
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** `apply-exp` tiene como operador un `proc-exp` y dos argumentos. El `proc-exp` lleva dos listas paralelas: los parámetros (`x`, `y`) y sus tipos (`int-tipo`, `int-tipo`). Valor: `12`.

---

#### Ejemplo 14 — `letrec` con factorial

**Expresión concreta:**

```scheme
letrec int fact (n: int) = if ==(n, 0) then 1 else *(n, apply fact (-(n, 1))) end in apply fact (5) end
```

**AST:**

```mermaid
graph TD
  n1["letrec-exp"]
  n2["int-tipo"]
  n1 --> n2
  n3["fact"]:::hoja
  n1 --> n3
  n4["n"]:::hoja
  n1 --> n4
  n5["int-tipo"]
  n1 --> n5
  n6["if-exp"]
  n7["prim-exp"]
  n8["igual-prim"]
  n7 --> n8
  n9["var-exp"]
  n10["n"]:::hoja
  n9 --> n10
  n7 --> n9
  n11["lit-exp"]
  n12["0"]:::hoja
  n11 --> n12
  n7 --> n11
  n6 --> n7
  n13["lit-exp"]
  n14["1"]:::hoja
  n13 --> n14
  n6 --> n13
  n15["prim-exp"]
  n16["mult-prim"]
  n15 --> n16
  n17["var-exp"]
  n18["n"]:::hoja
  n17 --> n18
  n15 --> n17
  n19["apply-exp"]
  n20["var-exp"]
  n21["fact"]:::hoja
  n20 --> n21
  n19 --> n20
  n22["prim-exp"]
  n23["resta-prim"]
  n22 --> n23
  n24["var-exp"]
  n25["n"]:::hoja
  n24 --> n25
  n22 --> n24
  n26["lit-exp"]
  n27["1"]:::hoja
  n26 --> n27
  n22 --> n26
  n19 --> n22
  n15 --> n19
  n6 --> n15
  n1 --> n6
  n28["apply-exp"]
  n29["var-exp"]
  n30["fact"]:::hoja
  n29 --> n30
  n28 --> n29
  n31["lit-exp"]
  n32["5"]:::hoja
  n31 --> n32
  n28 --> n31
  n1 --> n28
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** `letrec-exp` tiene seis campos: tipos de retorno, nombres, listas de parámetros, listas de tipos, cuerpos y el cuerpo final. Dentro del cuerpo de `fact` aparece `var-exp fact`: ahí se ve la llamada recursiva. Valor: `120`.

---

#### Ejemplo 15 — `letrec` con recursión mutua

**Expresión concreta:**

```scheme
letrec bool par (n: int) = if ==(n, 0) then true else apply impar (-(n, 1)) end bool impar (n: int) = if ==(n, 0) then false else apply par (-(n, 1)) end in apply par (4) end
```

**AST:**

```mermaid
graph TD
  n1["letrec-exp"]
  n2["bool-tipo"]
  n1 --> n2
  n3["bool-tipo"]
  n1 --> n3
  n4["par"]:::hoja
  n1 --> n4
  n5["impar"]:::hoja
  n1 --> n5
  n6["n"]:::hoja
  n1 --> n6
  n7["n"]:::hoja
  n1 --> n7
  n8["int-tipo"]
  n1 --> n8
  n9["int-tipo"]
  n1 --> n9
  n10["if-exp"]
  n11["prim-exp"]
  n12["igual-prim"]
  n11 --> n12
  n13["var-exp"]
  n14["n"]:::hoja
  n13 --> n14
  n11 --> n13
  n15["lit-exp"]
  n16["0"]:::hoja
  n15 --> n16
  n11 --> n15
  n10 --> n11
  n17["true-exp"]
  n10 --> n17
  n18["apply-exp"]
  n19["var-exp"]
  n20["impar"]:::hoja
  n19 --> n20
  n18 --> n19
  n21["prim-exp"]
  n22["resta-prim"]
  n21 --> n22
  n23["var-exp"]
  n24["n"]:::hoja
  n23 --> n24
  n21 --> n23
  n25["lit-exp"]
  n26["1"]:::hoja
  n25 --> n26
  n21 --> n25
  n18 --> n21
  n10 --> n18
  n1 --> n10
  n27["if-exp"]
  n28["prim-exp"]
  n29["igual-prim"]
  n28 --> n29
  n30["var-exp"]
  n31["n"]:::hoja
  n30 --> n31
  n28 --> n30
  n32["lit-exp"]
  n33["0"]:::hoja
  n32 --> n33
  n28 --> n32
  n27 --> n28
  n34["false-exp"]
  n27 --> n34
  n35["apply-exp"]
  n36["var-exp"]
  n37["par"]:::hoja
  n36 --> n37
  n35 --> n36
  n38["prim-exp"]
  n39["resta-prim"]
  n38 --> n39
  n40["var-exp"]
  n41["n"]:::hoja
  n40 --> n41
  n38 --> n40
  n42["lit-exp"]
  n43["1"]:::hoja
  n42 --> n43
  n38 --> n42
  n35 --> n38
  n27 --> n35
  n1 --> n27
  n44["apply-exp"]
  n45["var-exp"]
  n46["par"]:::hoja
  n45 --> n46
  n44 --> n45
  n47["lit-exp"]
  n48["4"]:::hoja
  n47 --> n48
  n44 --> n47
  n1 --> n44
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** Las mismas seis listas, ahora con dos elementos cada una: `par` e `impar`. Cada cuerpo llama a la otra función; las dos están en el mismo marco recursivo. Valor: `true`.

---

### 2.6 Transacciones

#### Ejemplo 16 — Un bloque que confirma

**Expresión concreta:**

```scheme
atomic 7 onfail (m) 0 end
```

**AST:**

```mermaid
graph TD
  n1["atomic-exp"]
  n2["lit-exp"]
  n3["7"]:::hoja
  n2 --> n3
  n1 --> n2
  n4["m"]:::hoja
  n1 --> n4
  n5["lit-exp"]
  n6["0"]:::hoja
  n5 --> n6
  n1 --> n5
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** `atomic-exp` tiene tres campos: el cuerpo, el identificador del mensaje (`m`) y el manejador. El cuerpo termina normalmente, la transacción se confirma y el bloque vale lo que valió el cuerpo. Valor: `7`.

---

#### Ejemplo 17 — Un bloque que aborta y revierte

**Expresión concreta:**

```scheme
let c = ref(1) in begin atomic begin set c := 9; abort("x") end onfail (m) unit end; deref(c) end end
```

**AST:**

```mermaid
graph TD
  n1["let-exp"]
  n2["c"]:::hoja
  n1 --> n2
  n3["ref-exp"]
  n4["lit-exp"]
  n5["1"]:::hoja
  n4 --> n5
  n3 --> n4
  n1 --> n3
  n6["begin-exp"]
  n7["atomic-exp"]
  n8["begin-exp"]
  n9["set-exp"]
  n10["var-exp"]
  n11["c"]:::hoja
  n10 --> n11
  n9 --> n10
  n12["lit-exp"]
  n13["9"]:::hoja
  n12 --> n13
  n9 --> n12
  n8 --> n9
  n14["abort-exp"]
  n15["cadena-exp"]
  n16["#quot;x#quot;"]:::hoja
  n15 --> n16
  n14 --> n15
  n8 --> n14
  n7 --> n8
  n17["m"]:::hoja
  n7 --> n17
  n18["unit-exp"]
  n7 --> n18
  n6 --> n7
  n19["deref-exp"]
  n20["var-exp"]
  n21["c"]:::hoja
  n20 --> n21
  n19 --> n20
  n6 --> n19
  n1 --> n6
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** El cuerpo es un `begin-exp` con un `set-exp` y un `abort-exp`. El `abort` lanza la señal, el `atomic` revierte la celda a `1` y evalúa el manejador. El `deref` de afuera ve el valor restaurado. Valor: `1`.

---

#### Ejemplo 18 — Anidamiento: el padre atrapa el aborto del manejador

**Expresión concreta:**

```scheme
atomic atomic abort("a") onfail (m) abort("b") end onfail (m2) m2 end
```

**AST:**

```mermaid
graph TD
  n1["atomic-exp"]
  n2["atomic-exp"]
  n3["abort-exp"]
  n4["cadena-exp"]
  n5["#quot;a#quot;"]:::hoja
  n4 --> n5
  n3 --> n4
  n2 --> n3
  n6["m"]:::hoja
  n2 --> n6
  n7["abort-exp"]
  n8["cadena-exp"]
  n9["#quot;b#quot;"]:::hoja
  n8 --> n9
  n7 --> n8
  n2 --> n7
  n1 --> n2
  n10["m2"]:::hoja
  n1 --> n10
  n11["var-exp"]
  n12["m2"]:::hoja
  n11 --> n12
  n1 --> n11
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** Un `atomic-exp` cuyo cuerpo es otro `atomic-exp`. El manejador de la hija vuelve a abortar (`abort("b")`), y como esa transacción ya se cerró, la señal la atrapa el padre, que liga `m2 = "b"`. Valor: `"b"`.

---

### 2.7 Registros

#### Ejemplo 19 — Campos en cualquier orden

**Expresión concreta:**

```scheme
record P { x: int, y: int } field(new P { y = 2, x = 1 }, x)
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]
  n2["a-record"]
  n3["P"]:::hoja
  n2 --> n3
  n4["x"]:::hoja
  n2 --> n4
  n5["y"]:::hoja
  n2 --> n5
  n6["int-tipo"]
  n2 --> n6
  n7["int-tipo"]
  n2 --> n7
  n1 --> n2
  n8["field-exp"]
  n9["new-exp"]
  n10["P"]:::hoja
  n9 --> n10
  n11["y"]:::hoja
  n9 --> n11
  n12["x"]:::hoja
  n9 --> n12
  n13["lit-exp"]
  n14["2"]:::hoja
  n13 --> n14
  n9 --> n13
  n15["lit-exp"]
  n16["1"]:::hoja
  n15 --> n16
  n9 --> n15
  n8 --> n9
  n17["x"]:::hoja
  n8 --> n17
  n1 --> n8
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** Como hay una declaración, la raíz es `un-programa`: primero el `a-record` con sus campos y tipos, luego la expresión. En `new-exp` los campos van en el orden en que se escribieron (`y`, `x`); `evaluar-new` los reordena según la declaración. Valor: `1`.

---

#### Ejemplo 20 — Un campo mutable

**Expresión concreta:**

```scheme
record C { saldo: ref(int) } let c = new C { saldo = ref(10) } in begin set field(c, saldo) := 20; deref(field(c, saldo)) end end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]
  n2["a-record"]
  n3["C"]:::hoja
  n2 --> n3
  n4["saldo"]:::hoja
  n2 --> n4
  n5["ref-tipo"]
  n6["int-tipo"]
  n5 --> n6
  n2 --> n5
  n1 --> n2
  n7["let-exp"]
  n8["c"]:::hoja
  n7 --> n8
  n9["new-exp"]
  n10["C"]:::hoja
  n9 --> n10
  n11["saldo"]:::hoja
  n9 --> n11
  n12["ref-exp"]
  n13["lit-exp"]
  n14["10"]:::hoja
  n13 --> n14
  n12 --> n13
  n9 --> n12
  n7 --> n9
  n15["begin-exp"]
  n16["set-exp"]
  n17["field-exp"]
  n18["var-exp"]
  n19["c"]:::hoja
  n18 --> n19
  n17 --> n18
  n20["saldo"]:::hoja
  n17 --> n20
  n16 --> n17
  n21["lit-exp"]
  n22["20"]:::hoja
  n21 --> n22
  n16 --> n21
  n15 --> n16
  n23["deref-exp"]
  n24["field-exp"]
  n25["var-exp"]
  n26["c"]:::hoja
  n25 --> n26
  n24 --> n25
  n27["saldo"]:::hoja
  n24 --> n27
  n23 --> n24
  n15 --> n23
  n7 --> n15
  n1 --> n7
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** El campo `saldo` es de tipo `ref(int)`, así que `set-exp` escribe en la celda que guarda el registro. `field-exp` tiene dos hijos: la expresión del registro y el nombre del campo. Valor: `20`.

---

#### Ejemplo 21 — Un registro como argumento

**Expresión concreta:**

```scheme
record P { x: int } let f = proc (p: P) field(p, x) end in apply f (new P { x = 3 }) end
```

**AST:**

```mermaid
graph TD
  n1["un-programa"]
  n2["a-record"]
  n3["P"]:::hoja
  n2 --> n3
  n4["x"]:::hoja
  n2 --> n4
  n5["int-tipo"]
  n2 --> n5
  n1 --> n2
  n6["let-exp"]
  n7["f"]:::hoja
  n6 --> n7
  n8["proc-exp"]
  n9["p"]:::hoja
  n8 --> n9
  n10["registro-tipo"]
  n11["P"]:::hoja
  n10 --> n11
  n8 --> n10
  n12["field-exp"]
  n13["var-exp"]
  n14["p"]:::hoja
  n13 --> n14
  n12 --> n13
  n15["x"]:::hoja
  n12 --> n15
  n8 --> n12
  n6 --> n8
  n16["apply-exp"]
  n17["var-exp"]
  n18["f"]:::hoja
  n17 --> n18
  n16 --> n17
  n19["new-exp"]
  n20["P"]:::hoja
  n19 --> n20
  n21["x"]:::hoja
  n19 --> n21
  n22["lit-exp"]
  n23["3"]:::hoja
  n22 --> n23
  n19 --> n22
  n16 --> n19
  n6 --> n16
  n1 --> n6
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** El parámetro `p` tiene tipo `registro-tipo P`: el nombre del registro también es un tipo. El chequeador verifica que `new P { x = 3 }` tenga ese tipo antes de aplicar. Valor: `3`.

---

### 2.8 Tipos en el árbol

#### Ejemplo 22 — Un parámetro de tipo procedimiento

**Expresión concreta:**

```scheme
proc (f: (int -> bool), n: int) apply f (n) end
```

**AST:**

```mermaid
graph TD
  n1["proc-exp"]
  n2["f"]:::hoja
  n1 --> n2
  n3["n"]:::hoja
  n1 --> n3
  n4["proc-tipo"]
  n5["int-tipo"]
  n4 --> n5
  n6["bool-tipo"]
  n4 --> n6
  n1 --> n4
  n7["int-tipo"]
  n1 --> n7
  n8["apply-exp"]
  n9["var-exp"]
  n10["f"]:::hoja
  n9 --> n10
  n8 --> n9
  n11["var-exp"]
  n12["n"]:::hoja
  n11 --> n12
  n8 --> n11
  n1 --> n8
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** El tipo `(int -> bool)` es un `proc-tipo` con dos hijos: la lista de tipos de los argumentos y el tipo de retorno. El chequeador asigna a todo el programa el tipo `((int -> bool), int -> bool)`.

---

#### Ejemplo 23 — Ejemplo 9 del anexo: un programa mal tipado

**Expresión concreta:**

```scheme
let b = ref(true) in set b := 1 end
```

**AST:**

```mermaid
graph TD
  n1["let-exp"]
  n2["b"]:::hoja
  n1 --> n2
  n3["ref-exp"]
  n4["true-exp"]
  n3 --> n4
  n1 --> n3
  n5["set-exp"]
  n6["var-exp"]
  n7["b"]:::hoja
  n6 --> n7
  n5 --> n6
  n8["lit-exp"]
  n9["1"]:::hoja
  n8 --> n9
  n5 --> n8
  n1 --> n5
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** El árbol se construye bien (la sintaxis es correcta), pero el chequeador lo rechaza antes de evaluar: `set` espera que el valor sea `bool`, porque `b` es `ref(bool)`, y encuentra `int`. Mensaje: «Se esperaba bool y se encontro int en: set b := 1».

---

#### Ejemplo 24 — `abort` en una rama del `if`

**Expresión concreta:**

```scheme
if true then abort("x") else 1 end
```

**AST:**

```mermaid
graph TD
  n1["if-exp"]
  n2["true-exp"]
  n1 --> n2
  n3["abort-exp"]
  n4["cadena-exp"]
  n5["#quot;x#quot;"]:::hoja
  n4 --> n5
  n3 --> n4
  n1 --> n3
  n6["lit-exp"]
  n7["1"]:::hoja
  n6 --> n7
  n1 --> n6
  classDef hoja fill:#e8f5e9,stroke:#2e7d32,color:#1b5e20;
```

**Explicación:** El tipo de `abort-exp` es `sin-retorno`, que encaja con cualquier tipo, así que el `if` tiene el tipo de la otra rama: `int`. Al ejecutarlo da error, porque es un `abort` fuera de un bloque `atomic`.

---

## 3. Trazas de evaluación

### 3.1 Alcance léxico: una clausura recuerda su ambiente

**Expresión a evaluar:**

```scheme
let x = 10 in
  let f = proc (y: int) +(x, y) end in
    let x = 100 in
      apply f (1)
    end
  end
end
```

**Ambiente inicial:** $\rho_0 = [\,]$ (`ambiente-vacio`).

**Pasos de la traza:**

1. $\text{value-of}(\texttt{let x = 10 in}\ldots,\ \rho_0)$: se evalúa `10` en $\rho_0$ y se extiende: $\rho_1 = [x = 10]\,\rho_0$.
2. $\quad \rightarrow \text{value-of}(\texttt{let f = proc}\ldots,\ \rho_1)$: el `proc-exp` se evalúa en $\rho_1$ y produce la clausura $\langle (y),\ \texttt{+(x, y)},\ \rho_1\rangle$. Se extiende: $\rho_2 = [f = \langle (y), \texttt{+(x, y)}, \rho_1\rangle]\,\rho_1$.
3. $\quad \rightarrow \text{value-of}(\texttt{let x = 100 in}\ldots,\ \rho_2)$: $\rho_3 = [x = 100]\,\rho_2$.
4. $\quad \rightarrow \text{value-of}(\texttt{apply f (1)},\ \rho_3)$: $\text{apply-env}(\rho_3, f)$ no está en el primer marco y se encuentra en $\rho_2$: es la clausura. El argumento vale $1$.
5. $\quad \rightarrow \text{aplicar-procedimiento}$: el cuerpo se evalúa en el ambiente **de la clausura** extendido, $\rho_4 = [y = 1]\,\rho_1$, y **no** en $\rho_3$.
6. $\quad \rightarrow \text{value-of}(\texttt{+(x, y)},\ \rho_4)$: $\text{apply-env}(\rho_4, x) = 10$ (en $\rho_1$) y $\text{apply-env}(\rho_4, y) = 1$.
7. $\quad \rightarrow 11$.

Si el lenguaje tuviera alcance dinámico, el cuerpo vería $x = 100$ y el
resultado sería $101$. La prueba `alcance lexico` de `pruebas-txlang.rkt`
verifica que da $11$.

**Diagrama de la cadena de ambientes:**

```mermaid
graph LR
  E4["ρ4: y = 1"] -->|extiende| E1
  E3["ρ3: x = 100"] -->|extiende| E2["ρ2: f = clausura (y, +(x, y), ρ1)"]
  E2 -->|extiende| E1["ρ1: x = 10"]
  E1 -->|extiende| V[ambiente-vacio]
  classDef empty fill:#eee,stroke:#888,color:#555;
  class V empty;
```

### 3.2 Transacciones anidadas: la hija aborta y el padre confirma

```scheme
let a = ref(1) in
  atomic
    begin
      set a := 2;
      atomic begin set a := 3; abort("hija") end onfail (m) unit end;
      deref(a)
    end
  onfail (m) 0
  end
end
```

Cada transacción se escribe como `(tamaño-inicial, anteriores)`; la primera de
la pila es la del `atomic` más interno. Los estados se obtuvieron llamando al
TAD del almacén con la misma secuencia de operaciones.

| Paso | Operación | Almacén | Pila de transacciones |
|---|---|---|---|
| 0 | `ref(1)` | `[0: 1]` | vacía |
| 1 | abre el padre | `[0: 1]` | `(1, ())` |
| 2 | `set a := 2`: anota `(0 . 1)` y escribe | `[0: 2]` | `(1, ((0 . 1)))` |
| 3 | abre la hija | `[0: 2]` | `(1, ())`, `(1, ((0 . 1)))` |
| 4 | `set a := 3`: la hija anota `(0 . 2)` | `[0: 3]` | `(1, ((0 . 2)))`, `(1, ((0 . 1)))` |
| 5 | `abort("hija")`: revierte la hija | `[0: 2]` | `(1, ((0 . 1)))` |
| 6 | manejador de la hija: `unit` | `[0: 2]` | `(1, ((0 . 1)))` |
| 7 | `deref(a)` = 2; el padre confirma | `[0: 2]` | vacía |

Valor del programa: **2**. La hija deshizo solo su propia escritura (3 → 2); el
padre siguió y confirmó la suya.

### 3.3 Transacciones anidadas: la hija confirma y luego el padre aborta

```scheme
let a = ref(1), b = ref(5) in
  begin
    atomic
      begin
        set a := 2;
        atomic begin set a := 3; set b := 6 end onfail (m) unit end;
        abort("padre")
      end
    onfail (m) unit
    end;
    +(deref(a), deref(b))
  end
end
```

| Paso | Operación | Almacén | Pila de transacciones |
|---|---|---|---|
| 0 | `ref(1)`, `ref(5)` | `[0: 1, 1: 5]` | vacía |
| 1 | padre: `set a := 2` | `[0: 2, 1: 5]` | `(2, ((0 . 1)))` |
| 2 | hija: `set a := 3`, `set b := 6` | `[0: 3, 1: 6]` | `(2, ((1 . 5) (0 . 2)))`, `(2, ((0 . 1)))` |
| 3 | la hija confirma: pasa sus anotaciones al padre | `[0: 3, 1: 6]` | `(2, ((1 . 5) (0 . 1)))` |
| 4 | `abort("padre")`: revierte el padre | `[0: 1, 1: 5]` | vacía |

Valor del programa: **6** ($1 + 5$). En el paso 3 la anotación `(0 . 2)` de la
hija **no** se pasa, porque el padre ya tenía la celda 0 con un valor más viejo
(`1`). La anotación `(1 . 5)` sí se pasa, porque el padre no había escrito la
celda 1. Así, cuando el padre aborta, se deshace también lo que la hija había
confirmado.

---

## 4. Estado del almacén en una transacción

**Programa:**

```text
let a = ref(1), b = ref(2) in
  begin
    atomic
      begin
        set a := 10;
        let n = ref(99) in abort("x") end
      end
    onfail (m) unit
    end;
    +(deref(a), deref(b))
  end
end
```

**Antes de entrar al bloque:**

```mermaid
graph LR
  subgraph almacen_0 [Almacén al entrar]
    c0["0: 1"]
    c1["1: 2"]
  end
```

**Dentro del bloque, con las escrituras hechas** (justo antes del `abort`):

```mermaid
graph LR
  subgraph almacen_1 [Almacén dentro del bloque]
    d0["0: 10"]
    d1["1: 2"]
    d2["2: 99 (creada adentro)"]
  end
  subgraph diario [Registro de la transacción: tamaño inicial 2]
    r0["0 → 1"]
  end
  classDef nuevo fill:#fff3cd,stroke:#b8860b;
  class d0,d2 nuevo;
```

**Después de revertir:**

```mermaid
graph LR
  subgraph almacen_2 [Almacén tras revertir]
    e0["0: 1"]
    e1["1: 2"]
  end
```

**Explicación:** al entrar, `abrir-transaccion` apila una transacción con
`tamaño-inicial = 2`, porque había dos celdas. El `set a := 10` pasa por
`setref!`, que llama a `anotar-escritura` **antes** de escribir: la celda 0
existía (0 < 2) y no estaba anotada, así que se guarda `(0 . 1)`. El `ref(99)`
crea la celda 2; no se anota, porque su posición es ≥ 2. La celda 1 nunca se
escribe. Al llegar al `abort`, `revertir-transaccion` restaura la celda 0 a `1`
y corta el almacén a sus primeras 2 celdas, así que la celda 2 desaparece. El
almacén queda idéntico al de la entrada y el programa devuelve
$1 + 2 = 3$.

---

## 5. Referencias

- Friedman, D. P., & Wand, M. *Essentials of Programming Languages*,
  3.ª ed., MIT Press, 2008. Secciones 2.4–2.5 (`define-datatype` y sintaxis
  abstracta), 3.2–3.4 (ambientes, `let`, `proc` y `letrec`), 4.2 (almacén y
  referencias explícitas), 5.4 (excepciones) y 7.3 (chequeo de tipos). Apéndice
  B (SLLGEN).
- Enunciado del proyecto final TxLang-UV, FLP 2026-2, Universidad del Valle.
