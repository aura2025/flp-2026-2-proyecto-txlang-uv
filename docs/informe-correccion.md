# Informe de corrección — Proyecto final: TxLang-UV

**Curso:** Fundamentos de Interpretación y Compilación de Lenguajes
de Programación — Universidad del Valle, Sede Tuluá.

**Integrantes del grupo:**

| Nombre | Código | Correo institucional |
|--------|--------|----------------------|
| Juan Felipe Aristizabal | 2459364-3743 | juan.felipe.aristizabal@correounivalle.edu.co |
| Aura Maria Pelaez Luna | 2459422-3743 | aura.pelaez@correounivalle.edu.co |
| Valentina Valencia Lopez | 2459626-3743 | valentina.valencia.lopez@correounivalle.edu.co |

El código que se cita está tomado tal cual de `interprete-txlang.rkt`. Las
afirmaciones sobre resultados de programas están respaldadas por
`pruebas-txlang.rkt` (94 pruebas) y `ejemplos-anexo.rkt` (10 ejemplos), que
pasan todas.

---

## 1. Marco formal

### 1.1 Corrección de programas recursivos

Sea $f : A \to B$ una función y $A$ un conjunto definido
recursivamente. Sea $P_f$ un programa recursivo en Racket que
pretende calcular $f$. Decimos que $P_f$ es correcto con respecto a
su especificación si se cumple:

$$
\forall a \in A \,:\, P_f(a) = f(a)
$$

La estrategia de demostración es la **inducción estructural**
sobre $A$:

- **Caso base:** para cada valor básico $a_0 \in A$ se verifica
  $P_f(a_0) = f(a_0)$.
- **Caso inductivo:** asumiendo la **hipótesis de inducción**
  $P_f(a') = f(a')$ para las subestructuras $a'$ que forman $a$, se
  demuestra $P_f(a) = f(a)$.

### 1.2 Corrección de programas iterativos

Para un programa iterativo se formalizan:

- Un estado $s$ con componentes relevantes.
- Un estado inicial $s_0$.
- Un estado final reconocido por un predicado $\text{es-final?}(s)$.
- Una **invariante** $\text{Inv}(s)$ que se mantiene entre pasos.
- Una transformación $\text{transformar}(s)$.

La corrección se argumenta demostrando:

1. $\text{Inv}(s_0)$ se cumple al inicio.
2. $\text{Inv}(s) \,\land\, \lnot\text{es-final?}(s)\Rightarrow
   \text{Inv}(\text{transformar}(s))$.
3. $\text{Inv}(s) \,\land\, \text{es-final?}(s)\Rightarrow
   \text{respuesta}(s) = f(\text{entrada})$.
4. El proceso termina (argumentar una función de cota estrictamente
   decreciente sobre $\mathbb{N}$).

### 1.3 Notación del almacén

Un almacén es una lista finita $\sigma = [v_0, v_1, \ldots, v_{n-1}]$; su
longitud es $|\sigma| = n$ y $\sigma(\ell) = v_\ell$ para $0 \le \ell < n$.
Una referencia es `(a-ref ℓ)`. Escribimos $\sigma[\ell \mapsto v]$ para la lista
igual a $\sigma$ salvo en la posición $\ell$, que vale $v$, y
$\sigma{\restriction}_k$ para las primeras $k$ celdas de $\sigma$.

Una transacción es un par $T = (k, A)$: $k$ es el tamaño del almacén al
abrirla y $A$ es una lista de pares $(\ell \,.\, v)$, uno por cada celda
anotada. La pila de transacciones es una lista $T_1 T_2 \ldots T_m$, con
$T_1$ la del `atomic` más interno.

---

## 2. Funciones analizadas

### 2.1 Corrección de `unir`

**Especificación.**

- **Tipo:** `unir : Lista(String) × String -> String`
- **Pre-condición:** $\text{Pre}(L, s) \equiv L = [x_1, \ldots, x_n]$ es una
  lista de cadenas y $s$ es una cadena.
- **Post-condición:** $r = x_1 \cdot s \cdot x_2 \cdot s \cdots s \cdot x_n$
  (la concatenación con $s$ entre cada par de elementos), y $r = \texttt{""}$
  si $n = 0$.

**Código.**

```racket
(define unir
  (lambda (lista separador)
    (cond ((null? lista) "")
          ((null? (cdr lista)) (car lista))
          (else (string-append (car lista) separador
                               (unir (cdr lista) separador))))))
```

**Estrategia de demostración:** recursión estructural sobre la lista.

**Demostración.**

- **Caso base 1** ($L = []$): el primer `cond` devuelve `""`, que es lo que
  dice la especificación para $n = 0$.
- **Caso base 2** ($L = [x_1]$): `(cdr lista)` es vacía y se devuelve $x_1$; la
  especificación da $x_1$ porque no hay pares donde poner el separador.
- **Caso inductivo** ($L = [x_1, x_2, \ldots, x_n]$ con $n \ge 2$): por
  hipótesis de inducción, `(unir [x_2 … x_n] s)` $= x_2 \cdot s \cdots s \cdot x_n$.
  Entonces

  $$
  \text{unir}(L, s) = x_1 \cdot s \cdot (x_2 \cdot s \cdots s \cdot x_n)
  = x_1 \cdot s \cdot x_2 \cdots s \cdot x_n .
  $$

- **Terminación.** Cada llamada recursiva recibe `(cdr lista)`, cuya longitud
  es exactamente una menos; la longitud es un natural, así que la recursión
  termina en a lo sumo $n - 1$ llamadas.

**Conclusión:** `unir` es correcta. Es la base de `unparse-params`,
`unparse-ligaduras` y de las listas de argumentos de `unparse-expresion`.

---

### 2.2 Corrección de `unparse` (propiedad de ida y vuelta)

**Especificación.**

- **Tipo:** `unparse : Programa -> String`
- **Pre-condición:** $p$ es un árbol producido por `scan&parse`.
- **Post-condición:** `scan&parse(unparse(p))` es un árbol igual a $p$.

**Código** (extracto de `unparse-expresion`; las demás variantes siguen el
mismo patrón):

```racket
(define unparse-expresion
  (lambda (exp)
    (cases expresion exp
      (lit-exp (n) (number->string n))
      (cadena-exp (c) c)
      (var-exp (id) (symbol->string id))
      (let-exp (ids exps body)
        (string-append "let " (unparse-ligaduras ids exps)
                       " in " (unparse-expresion body) " end"))
      (prim-exp (prim args)
        (string-append (unparse-prim prim)
                       "(" (unir (map unparse-expresion args) ", ") ")"))
      ;; ... una cláusula por cada variante
      )))
```

**Estrategia de demostración:** inducción estructural sobre el árbol.

**Demostración.**

- **Casos base** (hojas: `lit-exp`, `flotante-exp`, `cadena-exp`,
  `caracter-exp`, `true-exp`, `false-exp`, `unit-exp`, `var-exp`): cada uno se
  escribe con el mismo texto que reconoce su token. Para números,
  `number->string` produce un lexema que la regla `numero` o `flotante` vuelve a
  leer como el mismo número, también negativo, porque el `-` queda pegado al
  dígito. Para cadenas y caracteres, el token ya guarda sus comillas y se
  devuelve tal cual.
- **Caso inductivo** (una variante con hijos $e_1, \ldots, e_k$): la cláusula
  escribe las palabras clave y separadores de **su única** producción en el
  mismo orden que la gramática, intercalando `unparse` de cada hijo. Por
  hipótesis de inducción, cada `unparse(e_i)` vuelve a parsear como $e_i$. Como
  cada producción empieza por una palabra clave distinta (o, en `prim-exp`, por
  el símbolo de la primitiva) y termina con un cierre explícito (`end`, `)` o
  `}`), el parser LL(1) elige la misma producción y cada hijo queda delimitado
  igual que antes. Por eso el árbol obtenido es el mismo.
- **Terminación.** Cada llamada recursiva es sobre un hijo estrictamente más
  pequeño (menos nodos) y el árbol es finito.

**Conclusión:** `scan&parse ∘ unparse` es la identidad sobre los árboles. Las 9
pruebas `ida-y-vuelta` de `pruebas-txlang.rkt` cubren `let`, `if` con `elif`,
`proc`, `letrec`, tipos de procedimiento, `atomic`, `abort` y registros.

---

### 2.3 Corrección de `apply-env`

**Especificación.**

- **Tipo:** `apply-env : Ambiente × Símbolo -> Valor`
- **Pre-condición:** $\rho$ es un ambiente bien formado (en cada marco las
  listas de nombres y de valores tienen igual longitud).
- **Post-condición:** devuelve el valor de la ligadura de `var` **más
  reciente** en $\rho$; si no hay ninguna, levanta `eopl:error`.

**Código.**

```racket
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
                  ((null? lids) (apply-env old-env var))
                  ((equal? (car lids) var) (car lvalue))
                  (else (buscar-variable (cdr lids) (cdr lvalue)))))))
          (buscar-variable lids lvalue)))
      (ambiente-extendido-recursivo (procnames idss cuerpos old-env)
        (letrec
            ((buscar-variable
              (lambda (procnames idss cuerpos)
                (cond
                  ((null? procnames) (apply-env old-env var))
                  ((equal? (car procnames) var)
                   (closure (car idss) (car cuerpos) env))
                  (else (buscar-variable (cdr procnames) (cdr idss) (cdr cuerpos)))))))
          (buscar-variable procnames idss cuerpos))))))
```

**Estrategia de demostración:** inducción sobre el número de marcos del
ambiente y, dentro de cada marco, sobre la lista de nombres.

**Demostración.**

- **Caso base** ($\rho$ = `ambiente-vacio`): no hay ligaduras y la función
  levanta el error. Es el único caso en que lo hace.
- **Caso inductivo, marco simple** ($\rho = [x_1 = v_1, \ldots, x_n = v_n]\,\rho'$):
  `buscar-variable` recorre las dos listas a la vez. Si encuentra $x_i =$ `var`
  en la primera posición posible, devuelve $v_i$, que es la ligadura más
  reciente porque este marco es el más nuevo. Si las listas se acaban, llama a
  `apply-env` sobre $\rho'$, que por hipótesis de inducción devuelve la
  ligadura más reciente en $\rho'$ o el error.
- **Caso inductivo, marco recursivo:** igual, pero en lugar de un valor
  guardado devuelve `(closure params cuerpo env)`, donde `env` es **el mismo
  marco recursivo**. Ver 2.10.
- **Terminación.** Dentro de un marco, la lista de nombres se acorta en cada
  paso; entre marcos, se pasa a `old-env`, que tiene un marco menos. El número
  total de marcos más la longitud de la lista actual decrece estrictamente.

**Conclusión:** `apply-env` devuelve la ligadura más reciente y falla solo con
variables no ligadas. La propiedad de sombra se enuncia en 3.1.

**Representación elegida y la alternativa de EOPL.** El ambiente es un
`define-datatype` con tres variantes, y cada marco guarda **dos listas
paralelas** (nombres y valores): un `let` o una aplicación con $n$ ligaduras
agrega un solo marco, no $n$. EOPL presenta dos alternativas:

- **La representación procedimental** (EOPL 2.2.3). Un ambiente es una función
  que recibe el nombre y devuelve el valor, y `extend-env` construye una
  `lambda` que pregunta por su variable y si no, delega en la anterior. Es más
  compacta, pero el ambiente no se puede inspeccionar ni imprimir, y para
  `letrec` hay que armar la clausura dentro de esa `lambda`.
- **La lista de asociación con un marco por variable** (EOPL 2.2.2), que agrega
  un marco por cada ligadura.

Con el `define-datatype`, `cases` distingue con claridad el marco recursivo de
`letrec` (que arma la clausura al buscarla) del marco normal, y la búsqueda en
un marco recorre las dos listas a la vez. Las tres representaciones cumplen la
misma especificación de `apply-env`; la diferencia está en la claridad del
código y en poder depurar el ambiente.

---

### 2.4 Corrección de `newref`, `deref`, `reemplazar-celda` y `setref!`

**Especificación.**

- `newref(v)`: si el almacén es $\sigma$, lo deja en $\sigma \cdot [v]$ y
  devuelve `(a-ref |σ|)`.
- `deref((a-ref ℓ))`: devuelve $\sigma(\ell)$ si $0 \le \ell < |\sigma|$ y, si
  no, levanta `eopl:error`.
- `reemplazar-celda(σ, ℓ, v)` $= \sigma[\ell \mapsto v]$ si $\ell < |\sigma|$;
  error si no.
- `setref!((a-ref ℓ), v)`: deja el almacén en $\sigma[\ell \mapsto v]$ y, si hay
  una transacción abierta, primero llama a `anotar-escritura(ℓ)` (ver 2.5).

**Código.**

```racket
(define newref
  (lambda (valor)
    (let ((siguiente (length el-almacen)))
      (begin
        (set! el-almacen (append el-almacen (list valor)))
        (a-ref siguiente)))))

(define setref!
  (lambda (ref valor)
    (cases referencia ref
      (a-ref (pos)
        (let ((nuevo-almacen (reemplazar-celda el-almacen pos valor)))
          (begin
            (anotar-escritura pos)
            (set! el-almacen nuevo-almacen)))))))

(define reemplazar-celda
  (lambda (celdas pos valor)
    (cond
      ((null? celdas)
       (eopl:error 'setref! "La referencia no apunta a ninguna celda del almacen"))
      ((= pos 0) (cons valor (cdr celdas)))
      (else (cons (car celdas) (reemplazar-celda (cdr celdas) (- pos 1) valor))))))
```

**Demostración de `reemplazar-celda`** (inducción sobre $\ell$):

- **Caso base** ($\ell = 0$, $\sigma = v_0 :: \sigma'$): devuelve
  $v :: \sigma' = \sigma[0 \mapsto v]$.
- **Caso de error** ($\sigma = []$): solo se llega aquí si $\ell \ge |\sigma|$
  original, porque cada paso resta 1 a $\ell$ y a la longitud a la vez; es
  exactamente el caso en que la referencia no es válida.
- **Caso inductivo** ($\ell > 0$, $\sigma = v_0 :: \sigma'$): por hipótesis de
  inducción, la llamada sobre $(\sigma', \ell - 1)$ da $\sigma'[\ell - 1 \mapsto v]$,
  y al anteponer $v_0$ queda $\sigma[\ell \mapsto v]$.
- **Terminación:** $\ell$ decrece en 1 en cada llamada y la recursión para en
  $\ell = 0$ o en la lista vacía.

**`newref`:** la posición devuelta es la longitud **antes** de agregar, que es
el índice que ocupa el nuevo valor al final de la lista. **`deref`** compara la
posición con la longitud y usa `list-ref`, así que devuelve $\sigma(\ell)$ o el
error.

**`setref!`:** el almacén nuevo se calcula **primero**, así que si la referencia
es inválida el error sale antes de anotar nada. Después se anota y por último se
escribe. El orden importa: la anotación lee el valor que hay **antes** de la
escritura (ver 2.5).

---

### 2.5 Corrección de `anotar-escritura`

**Especificación.**

- **Pre-condición:** $0 \le \ell < |\sigma|$ y la pila es $P$.
- **Post-condición:**
  - si $P$ está vacía, nada cambia;
  - si $P = (k, A)\,P'$ y ($\ell \ge k$ o $\ell \in \text{dom}(A)$), nada cambia;
  - si no, la pila queda $(k, (\ell \,.\, \sigma(\ell)) :: A)\,P'$.

**Código.**

```racket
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
```

**Demostración.** No es recursiva: es un análisis de casos que coincide uno a
uno con la post-condición. Lo importante es **por qué** se excluyen dos casos:

- $\ell \ge k$: la celda se creó dentro de la transacción, y al revertir se
  descarta completa al cortar el almacén a $k$ celdas. No hace falta recordar su
  valor.
- $\ell \in \text{dom}(A)$: la celda ya se anotó en una escritura anterior de
  esta transacción, y esa anotación guarda el valor de **antes de la primera
  escritura**, que es el que hay que restaurar. Anotar otra vez guardaría un
  valor tentativo.

Como `setref!` llama a esta función antes de escribir, `(list-ref el-almacen pos)`
es el valor previo a la escritura. **Termina** porque `assv` recorre una lista
finita.

---

### 2.6 Corrección de `revertir-transaccion`

**Especificación.**

- **Pre-condición:** la pila es $(k, A)\,P'$, el almacén es $\sigma$ y
  $|\sigma| \ge k$.
- **Post-condición:** la pila queda $P'$ y el almacén queda
  $\sigma' = \big(\sigma[\ell_1 \mapsto a_1]\cdots[\ell_j \mapsto a_j]\big){\restriction}_k$,
  para $A = ((\ell_1 . a_1) \ldots (\ell_j . a_j))$.

**Código.**

```racket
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

(define primeras-celdas
  (lambda (celdas n)
    (if (or (= n 0) (null? celdas))
        '()
        (cons (car celdas) (primeras-celdas (cdr celdas) (- n 1))))))
```

**Demostración.**

- `restaurar-celdas`, por inducción sobre $A$: con $A$ vacía no cambia nada;
  con $A = (\ell . a) :: A'$ escribe $a$ en $\ell$ (por 2.4) y, por hipótesis de
  inducción, restaura $A'$. Usa `reemplazar-celda` y no `setref!`, así que
  **no anota**: la pila ya se desapiló, y si hay un padre, sus anotaciones no
  deben cambiar.
- `primeras-celdas`, por inducción sobre $n$: devuelve $\sigma{\restriction}_n$.
- Las posiciones de $A$ son todas $< k$ (2.5), así que el corte final no borra
  ninguna celda restaurada.
- **Terminación:** cada recursión acorta una lista finita o reduce $n$.

---

### 2.7 Corrección de `confirmar-transaccion` y `agregar-anteriores`

**Especificación.** Con la pila $(k_h, A_h)\,(k_p, A_p)\,P''$ (hija y padre):
el almacén no cambia, la hija se desapila y el padre queda
$(k_p, A_p')$ con

$$
A_p' = A_p \;\cup\; \{(\ell . a) \in A_h \;:\; \ell < k_p \;\land\; \ell \notin \text{dom}(A_p)\}.
$$

Si no hay padre, las anotaciones de la hija se descartan.

**Código.**

```racket
(define agregar-anteriores
  (lambda (hija padre tamano-padre)
    (cond
      ((null? hija) padre)
      ((or (>= (car (car hija)) tamano-padre)
           (assv (car (car hija)) padre))
       (agregar-anteriores (cdr hija) padre tamano-padre))
      (else (agregar-anteriores (cdr hija)
                                (cons (car hija) padre)
                                tamano-padre)))))
```

**Demostración** (inducción sobre la lista de la hija): en cada paso, la
anotación $(\ell . a)$ se agrega solo si cumple la condición del conjunto; con
la lista vacía se devuelve el padre acumulado. **Por qué es correcto:** si
$\ell \notin \text{dom}(A_p)$ y $\ell < k_p$, el padre no había escrito $\ell$
antes de abrir la hija, así que el valor $a$ que la hija guardó (el de antes de
su primera escritura) es también el valor que $\ell$ tenía al abrir el padre.
**Termina** porque la lista de la hija se acorta en cada llamada.

---

### 2.8 Corrección de `evaluar-secuencia` (`begin`)

**Especificación:** `evaluar-secuencia(e1, [e2 … en], ρ)` evalúa $e_1, \ldots, e_n$
en orden, en el mismo ambiente, y devuelve el valor de $e_n$.

```racket
(define evaluar-secuencia
  (lambda (primera resto amb)
    (let ((valor (value-of primera amb)))
      (if (null? resto)
          valor
          (evaluar-secuencia (car resto) (cdr resto) amb)))))
```

**Demostración** (inducción sobre la longitud de `resto`):

- **Caso base** (`resto` vacío): evalúa $e_1$ y devuelve su valor, que es el
  último.
- **Caso inductivo:** evalúa $e_1$ (sus efectos sobre el almacén quedan hechos)
  y, por hipótesis de inducción, la llamada sobre $(e_2, [e_3 \ldots e_n])$
  evalúa el resto en orden y devuelve el valor de $e_n$.
- **Terminación:** `resto` se acorta en cada llamada (suponiendo que cada
  $e_i$ termina).

---

### 2.9 Corrección de `evaluar-if` y del caso de error de la prueba

**Especificación.** Para
`if p0 then r0 elif p1 then r1 … elif pn then rn else s end`: se evalúan
$p_0, p_1, \ldots$ en orden; si $p_i$ es la primera que vale `#t`, el resultado
es el valor de $r_i$ y no se evalúan las demás; si ninguna vale `#t`, el
resultado es el valor de $s$. Si alguna $p_i$ evaluada no es booleana, se
levanta `eopl:error`, y **solo** en ese caso.

```racket
(define exigir-booleano
  (lambda (valor)
    (if (boolean? valor)
        valor
        (eopl:error 'if "La prueba debe ser booleana y se obtuvo: ~s" valor))))

(define evaluar-if
  (lambda (prueba entonces pruebas-elif entonces-elif sino amb)
    (if (exigir-booleano (value-of prueba amb))
        (value-of entonces amb)
        (if (null? pruebas-elif)
            (value-of sino amb)
            (evaluar-if (car pruebas-elif) (car entonces-elif)
                        (cdr pruebas-elif) (cdr entonces-elif)
                        sino amb)))))
```

**Demostración** (inducción sobre el número $n$ de `elif`):

- **Caso base** ($n = 0$): si $p_0$ no es booleana, `exigir-booleano` levanta el
  error; si es `#t`, se evalúa $r_0$; si es `#f`, se evalúa $s$.
- **Caso inductivo:** si $p_0$ es `#t`, se evalúa $r_0$. Si es `#f`, la llamada
  recursiva trata $p_1$ como prueba principal con $n - 1$ `elif`; por hipótesis
  de inducción cumple la especificación para el resto.
- **El error sale solo cuando debe:** `exigir-booleano` deja pasar exactamente
  los booleanos. No se usa el `if` de Racket directamente sobre el valor, porque
  ese `if` trataría cualquier valor distinto de `#f` como verdadero (por ejemplo
  `if 1 then …`).
- **Terminación:** la lista de `elif` se acorta en cada llamada.

**Flujo de control:** se evalúan solo las pruebas necesarias y una sola rama, y
el `else` es obligatorio en la gramática, así que el `if` siempre produce un
valor.

---

### 2.10 Corrección de `while`

**Código** (cláusula de `value-of`):

```racket
(while-exp (condicion body)
  (letrec ((ciclo (lambda ()
                    (if (exigir-booleano (value-of condicion amb))
                        (begin (value-of body amb) (ciclo))
                        valor-unit))))
    (ciclo)))
```

Aunque está escrito con recursión, es un proceso **iterativo**: la llamada a
`(ciclo)` está en posición de cola y no guarda nada pendiente.

- **Estado:** el almacén $\sigma$ (el ambiente no cambia; lo que cambia de una
  vuelta a otra está en las celdas).
- **Estado inicial:** $\sigma_0$, el almacén al llegar al `while`.
- **Final:** la condición evaluada en el estado actual da `#f`.
- **Invariante:** $\text{Inv}(\sigma_i) \equiv \sigma_i$ es el resultado de
  ejecutar el cuerpo exactamente $i$ veces desde $\sigma_0$, y en cada una de
  esas $i$ vueltas la condición dio `#t`.
- **Transformación:** evaluar el cuerpo.

**Demostración.**

1. $\text{Inv}(\sigma_0)$: con $i = 0$, cero ejecuciones del cuerpo.
2. Si vale $\text{Inv}(\sigma_i)$ y la condición da `#t`, se evalúa el cuerpo y
   el nuevo estado resulta de $i + 1$ ejecuciones con la condición verdadera en
   todas.
3. Si vale $\text{Inv}(\sigma_i)$ y la condición da `#f`, se devuelve `unit`
   con el almacén $\sigma_i$, que es justo lo que define la semántica de un
   `while`.
4. Si la condición da un valor no booleano, se levanta el error de
   `exigir-booleano`.

**Terminación.** En general **no** está garantizada: `while true do unit end` no
termina, y eso es parte de la semántica del lenguaje. Lo que se demuestra es la
**corrección parcial**: si termina, el resultado es el correcto. Para un ciclo
concreto se da una cota. Por ejemplo, en
`while <(deref(c), 3) do set c := +(deref(c), 1) end`, la función
$\beta = \max(0,\, 3 - \sigma(c))$ es un natural que decrece en 1 en cada vuelta,
así que el ciclo termina en 3 vueltas (prueba `while` del anexo).

---

### 2.11 Corrección de `aplicar-procedimiento` y del ambiente recursivo

**Especificación.**
`aplicar-procedimiento(⟨(x1 … xn), cuerpo, ρc⟩, [v1 … vm])`: si $n = m$, el
resultado es el valor de `cuerpo` en $[x_1 = v_1, \ldots, x_n = v_n]\,\rho_c$;
si no, o si el operador no es una clausura, se levanta un error.

```racket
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
```

**Demostración.** Es un análisis de casos directo sobre la especificación. Lo
esencial es que el cuerpo se evalúa en el ambiente **guardado en la clausura**
($\rho_c$, el de su creación) y no en el de quien llama: eso es el **alcance
léxico** (traza completa en el informe de AST, sección 3.1).

**Ambiente recursivo (`letrec`).** Sea
$\rho_r = \text{ambiente-extendido-recursivo}([f_1 \ldots f_k], [P_1 \ldots P_k], [B_1 \ldots B_k], \rho)$.
Por 2.3, $\text{apply-env}(\rho_r, f_i) = \langle P_i, B_i, \rho_r\rangle$. Como
la clausura lleva el mismo $\rho_r$, cuando $B_i$ busca cualquier $f_j$ vuelve a
obtener $\langle P_j, B_j, \rho_r\rangle$, con las mismas $k$ funciones visibles.
Esto da recursión simple ($j = i$) y mutua ($j \ne i$) sin necesidad de
mutación ni de construir un ambiente circular: la clausura se arma **cada vez
que se busca el nombre**, que es la representación de EOPL 3.4.

**Terminación** de una función recursiva: depende del programa. Para `fact`, el
argumento $n \ge 0$ decrece en 1 en cada llamada y el caso `==(n, 0)` corta.

---

### 2.12 Corrección de `evaluar-primitiva`

**Primitivas numéricas** (`+ - * / %`). Cada una pasa por `dos-numeros`, que
exige exactamente dos argumentos numéricos. El chequeador ya garantiza que
ambos sean del mismo tipo (dos `int` o dos `float`), así que no hay mezclas.

```racket
(div-prim ()
  (let ((a (car (dos-numeros '/ args)))
        (b (cadr args)))
    (cond ((zero? b) (eopl:error '/ "Division por cero"))
          ((and (exact? a) (exact? b)) (quotient a b))
          (else (/ a b)))))
(mod-prim ()
  (let ((a (car (dos-numeros '% args)))
        (b (cadr args)))
    (cond ((not (and (exact? a) (exact? b)))
           (eopl:error '% "% solo acepta enteros"))
          ((zero? b) (eopl:error '% "Division por cero"))
          (else (remainder a b)))))
```

- **Diseño y casos límite:**
  - `/` entre enteros es división entera con `quotient`, que trunca hacia 0:
    `/(7, 2) = 3` y `/(-7, 2) = -3`.
  - `%` usa `remainder`, que tiene el signo del dividendo: `%(-7, 2) = -1`.
  - Así se cumple la identidad
    $a = (a \mathbin{/} b)\cdot b + (a \mathbin{\%} b)$ para todo $b \ne 0$:
    $-7 = (-3)\cdot 2 + (-1)$. Con `modulo` daría $1$ y la identidad fallaría.
  - El divisor $0$ se rechaza con `eopl:error` **antes** de dividir, en las dos
    primitivas.
  - Entre flotantes, `/` es la división real: `/(7.0, 2.0) = 3.5`.

**Relacionales y booleanas.**

- `> < >= <=` aplican la comparación de Racket a dos números y devuelven
  `#t`/`#f`.
- `==` y `!=` usan `son-iguales?`: los números se comparan con `=` y lo demás
  con `equal?`, así que dos cadenas con el mismo contenido son iguales.
- `and` y `or` exigen dos booleanos y evalúan ambos argumentos antes de
  operar, porque son primitivas y los argumentos se evalúan primero.
- `not` exige uno.
- **Casos límite:**
  - `==` sobre tipos distintos lo rechaza el chequeador;
  - un número de argumentos distinto de 2 en `==` da error;
  - `>=(2, 2)` es `true`;
  - `not(1)` falla en el chequeador y, si se llegara a evaluar, en
    `evaluar-primitiva`.

**Representación interna de las cadenas.** Una cadena de TxLang-UV es una
cadena de Racket **sin** comillas. El token conserva las comillas y `value-of`
las quita con `quitar-comillas`; un carácter es un `char` de Racket, sacado con
`(string-ref c 1)`. Con eso:

- `concat` usa `string-append` y `length` usa `string-length`;
- `to-string` usa `valor->cadena`, que escribe el valor **sin** comillas;
- `to-number` acepta solo cadenas que representen un **entero exacto**, porque
  el chequeador le asigna el tipo `int`: así el tipo y el valor no se
  contradicen.

`valor->texto`, en cambio, escribe las cadenas **con** comillas: es la forma que
devuelve `correr` y la que comparan las pruebas.

---

### 2.13 Corrección de `verificar-campos`, `evaluar-new` y `evaluar-field`

**Especificación.** Sea $C$ la lista de campos declarados del registro $R$ e
$I$ la lista de campos escritos en `new R { … }`.

- `verificar-campos` falla con «no tiene el campo» si
  $\exists x \in I \setminus C$; con «le falta el campo» si
  $\exists x \in C \setminus I$; con «hay campos repetidos» si
  $I \subseteq C$, $C \subseteq I$ y $|I| \ne |C|$. Si no falla, $I$ es una
  permutación de $C$.
- `evaluar-new` devuelve `(un-registro R C V)`, donde $V_j$ es el valor escrito
  para el campo $C_j$.
- `evaluar-field(r, x)` devuelve el valor de $x$ en $r$, o falla con «no tiene
  el campo».

```racket
(define primero-que-falta
  (lambda (l1 l2)
    (cond ((null? l1) #f)
          ((memq (car l1) l2) (primero-que-falta (cdr l1) l2))
          (else (car l1)))))
```

**Demostración.** `primero-que-falta(l1, l2)` devuelve el primer elemento de
$l_1$ que no está en $l_2$ (inducción sobre $l_1$: lista vacía da `#f`; si la
cabeza está en $l_2$ se sigue con la cola; si no, se devuelve la cabeza).

- Con `sobra = primero-que-falta(I, C)` y `falta = primero-que-falta(C, I)`,
  los dos primeros errores se levantan exactamente cuando la diferencia
  correspondiente no es vacía.
- Si ambas diferencias son vacías, $I$ y $C$ tienen los mismos elementos, y como
  $C$ no tiene repetidos (`agregar-declaracion` lo garantiza), $|I| \ne |C|$
  ocurre exactamente cuando $I$ repite algún campo.
- En `evaluar-new`, cada $V_j$ se toma en la posición `indice-de(C_j, I)`, así
  que los valores quedan en el orden de la declaración aunque se hayan escrito
  en otro.
- **Terminación:** todas recorren listas finitas.

---

### 2.14 Corrección de `evaluar-atomic` y `evaluar-abort`

**Especificación.** Sea $\sigma_0$ el almacén al entrar al bloque.

- Si el cuerpo termina con valor $v$ sin abortar, el bloque vale $v$, las
  escrituras quedan y la transacción se confirma (2.7).
- Si durante el cuerpo se evalúa `abort(s)` (directamente o dentro de un
  `proc`, un `while`, etc.) sin un `atomic` más interno que lo atrape, el
  almacén vuelve a $\sigma_0$ (Teorema 3.3) y el bloque vale lo que vale el
  manejador con `m` ligado a `s`.
- `abort(e)` fuera de todo `atomic`, o con un valor que no sea cadena, es un
  error.

```racket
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

(define evaluar-abort
  (lambda (e amb)
    (let ((mensaje (value-of e amb)))
      (cond
        ((not (string? mensaje))
         (eopl:error 'abort "abort exige una cadena y se obtuvo: ~s" mensaje))
        ((not (hay-transaccion?))
         (eopl:error 'abort "abort fuera de un bloque atomic: ~a" mensaje))
        (else (raise (un-aborto mensaje)))))))
```

**Demostración.**

- `raise` interrumpe la evaluación en curso y el control salta al
  `with-handlers` **dinámicamente más cercano**, que es el del `atomic` más
  interno que todavía esté evaluando su cuerpo. Su transacción es justo la cima
  de la pila, porque cada `atomic` apila al empezar y desapila (confirmando o
  revirtiendo) antes de salir.
- **Caso sin aborto:** `resultado` es un valor (nunca una `senal-aborto`, porque
  ese struct no es un valor del lenguaje), se confirma y se devuelve.
- **Caso con aborto:** `resultado` es la señal; se revierte (la cima es la
  transacción de este bloque) y el manejador se evalúa en el ambiente de afuera
  extendido con `m = s`. El manejador se evalúa **después** de desapilar, así
  que un `abort` dentro del manejador sube al `atomic` padre. Si no hay padre,
  `hay-transaccion?` es falso y se levanta el error. Esto coincide con la regla
  del enunciado para el anidamiento.
- **Las lecturas ven lo tentativo:** las escrituras del cuerpo se aplican
  directamente sobre `el-almacen` (no hay una copia aparte), así que un `deref`
  dentro del cuerpo lee lo que el propio bloque escribió.
- **Terminación:** el bloque termina si su cuerpo y, en su caso, el manejador
  terminan; `abrir`, `confirmar` y `revertir` terminan (2.5–2.7).

---

## 3. Propiedades adicionales

### 3.1 Sombra en los ambientes

**Propiedad.** Para todo ambiente $\rho$, nombre $x$ y valores $v, w$:

$$
\text{apply-env}\big([x = v]\,([x = w]\,\rho),\ x\big) = v .
$$

**Demostración.** Por 2.3, `apply-env` revisa el marco $[x = v]$ antes que
`old-env` y encuentra $x$ en su primera posición, así que devuelve $v$ sin
llegar al marco $[x = w]$. Las pruebas `let: las ligaduras no se ven entre si`
y el ejemplo 2 del informe de AST lo verifican.

### 3.2 Invariante del almacén

**Propiedad.** Si $\sigma' = \text{setref!}(\sigma, \ell, v)$ con
$\ell < |\sigma|$, entonces $\sigma'(\ell) = v$, $\sigma'(\ell') = \sigma(\ell')$
para todo $\ell' \ne \ell$, y $|\sigma'| = |\sigma|$. Además, `newref` es la
única operación del intérprete que **aumenta** la longitud del almacén, y
`revertir-transaccion` la única que la **disminuye**.

**Demostración.** La primera parte es la corrección de `reemplazar-celda`
(2.4), que preserva la longitud porque reconstruye la lista elemento por
elemento. Para la segunda basta revisar el código: las únicas asignaciones
`(set! el-almacen …)` están en `initialize-store!` (al empezar cada programa),
`newref` (agrega una celda), `setref!` y `restaurar-celdas` (reemplazan, misma
longitud) y `revertir-transaccion` (corta a $k$).

### 3.3 Invariante de la transacción

**Teorema.** Sea $\sigma_0$ el almacén al abrir una transacción
$T = (k, A)$ con $k = |\sigma_0|$, y sea $\sigma$ el almacén en el momento de
revertirla. Entonces revertir deja exactamente $\sigma_0$:

$$
\text{revertir}(\sigma, T) = \sigma_0 .
$$

Para demostrarlo usamos el siguiente invariante $\mathcal{I}(\sigma, A)$, que
debe valer **en todo momento** mientras $T$ sea la cima de la pila:

1. $|\sigma| \ge k$;
2. para todo $(\ell . a) \in A$: $\ell < k$ y $a = \sigma_0(\ell)$, y cada
   $\ell$ aparece una sola vez en $A$;
3. para todo $\ell < k$ con $\ell \notin \text{dom}(A)$: $\sigma(\ell) = \sigma_0(\ell)$.

**Lema (el invariante se mantiene).** Por inducción sobre el número de
operaciones del almacén ejecutadas desde que se abrió $T$:

- **Caso base** (cero operaciones): $\sigma = \sigma_0$ y $A = ()$. (1) vale
  porque $|\sigma_0| = k$; (2) vale porque $A$ es vacía; (3) vale porque
  $\sigma = \sigma_0$.
- **Paso `newref`:** $\sigma$ crece en una celda, de posición $|\sigma| \ge k$.
  Las celdas $< k$ y $A$ no cambian, así que (1), (2) y (3) siguen valiendo.
- **Paso `setref!` en $\ell \ge k$:** `anotar-escritura` no anota (2.5) y solo
  cambia una celda $\ge k$, que no aparece en (2) ni en (3).
- **Paso `setref!` en $\ell < k$ con $\ell \in \text{dom}(A)$:** no se anota
  y $\ell$ deja de cumplir (3), pero (3) solo habla de celdas **no** anotadas.
  (2) sigue valiendo porque $A$ no cambia.
- **Paso `setref!` en $\ell < k$ con $\ell \notin \text{dom}(A)$:** antes de
  escribir, por (3), $\sigma(\ell) = \sigma_0(\ell)$. `anotar-escritura` agrega
  $(\ell . \sigma(\ell)) = (\ell . \sigma_0(\ell))$, que cumple (2), y $\ell$ ya
  no es una celda no anotada, así que (3) no se ve afectado por la escritura.
- **Paso: una transacción hija $H$ se abre y se cierra.** Mientras $H$ está
  abierta, $T$ no es la cima; hay que mostrar que al cerrarse $H$ el invariante
  de $T$ vuelve a valer.
  - *Si $H$ revierte:* por este mismo teorema aplicado a $H$ (inducción sobre la
    profundidad de anidamiento), el almacén vuelve al que había al abrir $H$, en
    el cual valía $\mathcal{I}$ para $T$. $A$ no cambió, porque $H$ anotaba en
    su propia lista.
  - *Si $H$ confirma:* sea $\sigma_H$ el almacén al abrir $H$ (donde valía
    $\mathcal{I}(\sigma_H, A)$) y $\sigma$ el almacén al confirmar. Por el
    invariante de $H$, toda celda $\ell < |\sigma_H|$ que cambió entre
    $\sigma_H$ y $\sigma$ está en $A_H$ con su valor $\sigma_H(\ell)$.
    `agregar-anteriores` (2.7) pasa a $A$ las anotaciones $(\ell . a)$ de $A_H$
    con $\ell < k$ y $\ell \notin \text{dom}(A)$. Para ellas, por (3) en
    $\sigma_H$, $a = \sigma_H(\ell) = \sigma_0(\ell)$, así que cumplen (2). Las
    celdas $< k$ que siguen sin anotar en $A$ no las escribió $H$ (si las
    hubiera escrito estarían en $A_H$ y se habrían pasado), así que conservan su
    valor $\sigma_H(\ell) = \sigma_0(\ell)$: (3) vale. (1) vale porque el
    almacén no se acorta al confirmar.

**Demostración del teorema.** Al revertir, el invariante vale. Sea
$\sigma' = \text{revertir}(\sigma, T)$. Por 2.6, $|\sigma'| = k = |\sigma_0|$
(usando (1), $\sigma$ tiene al menos $k$ celdas y se corta a $k$). Para cada
$\ell < k$:

- si $\ell \in \text{dom}(A)$, `restaurar-celdas` escribe su anotación y, por
  (2), $\sigma'(\ell) = \sigma_0(\ell)$;
- si $\ell \notin \text{dom}(A)$, no se toca y, por (3),
  $\sigma'(\ell) = \sigma(\ell) = \sigma_0(\ell)$.

Las celdas con $\ell \ge k$, que se crearon dentro, desaparecen con el corte.
Por lo tanto $\sigma' = \sigma_0$. $\blacksquare$

**Sobre el orden de restauración.** El enunciado describe la reversión «en
orden inverso al de las escrituras». En esta implementación el orden no altera
el resultado, porque cada celda aparece **una sola vez** en $A$ (punto 2) con su
valor de **antes de la primera** escritura. Restaurar en cualquier orden da el
mismo almacén, y en particular el mismo que restaurar en orden inverso.

**Consecuencia: ninguna referencia válida apunta a una celda descartada.** Una
referencia a una celda creada dentro del bloque solo puede salir del cuerpo de
tres maneras:

- **como valor del cuerpo:** imposible, porque el cuerpo abortó;
- **guardada en una celda que ya existía:** esa celda se restaura a su valor de
  entrada;
- **por el mensaje de `abort`:** imposible, porque es una cadena.

La prueba `una celda creada dentro se descarta` lo comprueba.

### 3.4 Efectos reversibles y efectos irreversibles

Un efecto es **reversible** si queda registrado en el estado que la transacción
controla, el almacén, e **irreversible** si sale del intérprete.

- **Reversibles:** `set` (y, a través de él, la escritura de un campo `ref` de
  un registro) y `ref`. El Teorema 3.3 garantiza que los deshace un aborto.
- **Irreversibles:** `print`. Escribe en la consola con `display`, que no forma
  parte de `el-almacen`, así que `revertir-transaccion` no puede deshacerlo; lo
  que ya se imprimió quedó impreso. Por ejemplo,
  `atomic begin print("visible"); abort("x") end onfail (m) 0 end` imprime
  `visible` y vale `0`.
- **Tampoco se revierten** los errores de ejecución (`eopl:error`), que detienen
  el programa: no son abortos del lenguaje y no los atrapa ningún `atomic`.

### 3.5 Valores denotados = valores expresados (contraste con EOPL 4.2)

En TxLang-UV el ambiente liga cada identificador directamente a un **valor
expresado**: $\text{DenVal} = \text{ExpVal}$. En EOPL 4.2 (IMPLICIT-REFS), en
cambio, $\text{DenVal} = \text{Ref}(\text{ExpVal})$: toda variable es una
celda y `set x = e` cambia la variable.

| | EOPL 4.2 (referencias implícitas) | TxLang-UV |
|---|---|---|
| Qué guarda el ambiente | una referencia por variable | el valor |
| Cómo se muta | `set x = e` sobre la variable | `set r := e` sobre una celda explícita |
| Leer una variable | `deref(apply-env(ρ, x))` | `apply-env(ρ, x)` |
| Celdas que se crean | una por cada ligadura | solo las de `ref(E)` |

**Justificación.** Primero, **la reversión es más sencilla y más barata**: la
transacción solo tiene que vigilar las celdas que el programa pidió con `ref`, no
una celda por cada `let`, cada parámetro y cada iteración. Segundo, **el
chequeador es más preciso**: el tipo `ref(T)` dice explícitamente qué es mutable,
y un `int` nunca cambia. Tercero, **el razonamiento es local**: si $x$ no es una
referencia, su valor es el mismo en todo su alcance, y esto es lo que hace
válidas las demostraciones por sustitución de la sección 2. El costo es que la
mutación se escribe a mano (`deref`/`set`), que es justo lo que el enunciado
pide.

### 3.6 Paso por referencia (contraste con EOPL 4.3)

**Propiedad.** Si $r$ es `(a-ref ℓ)` y se aplica `proc (x: ref(T)) set x := e end`
a $r$, entonces después de la aplicación $\sigma(\ell)$ es el valor de $e$, y
quien llamó lo observa con `deref(r)`.

**Demostración.** Por 2.11, el parámetro queda ligado al **mismo valor**
`(a-ref ℓ)`; `set x := e` escribe en la posición $\ell$ (2.4), que es la misma
celda que ve quien llamó. El ejemplo 7 del anexo (dos llamadas a `duplicar`
dejan la celda en 40) lo confirma.

**Contraste.**

- **Paso por valor** (lo que hace TxLang-UV con todo lo que no es `ref`):
  `proc (x: int) …` recibe una copia del valor; como `x` no es una celda, el
  procedimiento no puede cambiar nada de quien llama.
- **Paso por referencia de EOPL 4.3 (CALL-BY-REFERENCE):** si el argumento es
  una variable, el parámetro se liga a **la misma referencia** de esa variable,
  de forma **implícita**: `set x = …` dentro del procedimiento cambia la
  variable de quien llama, sin que el programa lo indique.
- **TxLang-UV** consigue el mismo efecto observable pero de forma **explícita**:
  quien llama decide pasar una referencia (`ref(int)` en el tipo del parámetro),
  y el chequeador lo hace visible. No hace falta una forma sintáctica aparte ni
  distinguir argumentos que son variables de los que son expresiones.

### 3.7 Reglas de tipos

Notación: $\Gamma \vdash e : t$ se lee «en el ambiente de tipos $\Gamma$, la
expresión $e$ tiene tipo $t$». $\bot$ es el tipo de `abort` (`sin-retorno` en
el código) y $t \approx t'$ significa $t = t'$, $t = \bot$ o $t' = \bot$, que es
exactamente la comparación de `check-equal-type!`. $\Delta$ es el conjunto de
declaraciones de registro.

**Literales, variables y almacén:**

$$
\frac{}{\Gamma \vdash n : \texttt{int}} \qquad
\frac{}{\Gamma \vdash f : \texttt{float}} \qquad
\frac{}{\Gamma \vdash s : \texttt{string}} \qquad
\frac{}{\Gamma \vdash \texttt{true} : \texttt{bool}} \qquad
\frac{}{\Gamma \vdash \texttt{unit} : \texttt{unit}} \qquad
\frac{\Gamma(x) = t}{\Gamma \vdash x : t}
$$

$$
\frac{\Gamma \vdash e : t}{\Gamma \vdash \texttt{ref}(e) : \texttt{ref}(t)} \qquad
\frac{\Gamma \vdash e : \texttt{ref}(t)}{\Gamma \vdash \texttt{deref}(e) : t} \qquad
\frac{\Gamma \vdash e_1 : \texttt{ref}(t) \quad \Gamma \vdash e_2 : t' \quad t' \approx t}
     {\Gamma \vdash \texttt{set}\ e_1 := e_2 : \texttt{unit}}
$$

**`let`, `begin`, `if` y `while`:**

$$
\frac{\Gamma \vdash e_i : t_i \ (1 \le i \le n) \qquad \Gamma[x_1 \mapsto t_1, \ldots, x_n \mapsto t_n] \vdash b : t}
     {\Gamma \vdash \texttt{let}\ x_1 = e_1, \ldots, x_n = e_n\ \texttt{in}\ b\ \texttt{end} : t}
\qquad
\frac{\Gamma \vdash e_i : t_i \ (1 \le i \le n)}{\Gamma \vdash \texttt{begin}\ e_1; \ldots; e_n\ \texttt{end} : t_n}
$$

$$
\frac{\Gamma \vdash p_i : t_{p_i},\ t_{p_i} \approx \texttt{bool} \quad \Gamma \vdash r_i : t_i \quad \Gamma \vdash s : t_s \quad t_0 \approx \cdots \approx t_n \approx t_s}
     {\Gamma \vdash \texttt{if}\ p_0\ \texttt{then}\ r_0\ \texttt{elif} \ldots \texttt{else}\ s\ \texttt{end} : \text{común}(t_0, \ldots, t_n, t_s)}
\qquad
\frac{\Gamma \vdash c : t_c,\ t_c \approx \texttt{bool} \quad \Gamma \vdash b : t}
     {\Gamma \vdash \texttt{while}\ c\ \texttt{do}\ b\ \texttt{end} : \texttt{unit}}
$$

donde $\text{común}$ devuelve el tipo que no es $\bot$ (es `tipo-comun`).

**Procedimientos:**

$$
\frac{\Gamma[x_1 \mapsto t_1, \ldots, x_n \mapsto t_n] \vdash b : t \qquad t \ne \bot}
     {\Gamma \vdash \texttt{proc}\,(x_1 : t_1, \ldots, x_n : t_n)\ b\ \texttt{end} : (t_1, \ldots, t_n \to t)}
$$

$$
\frac{\Gamma \vdash f : (t_1, \ldots, t_n \to t) \qquad \Gamma \vdash a_i : t_i' ,\ t_i' \approx t_i \ (1 \le i \le n)}
     {\Gamma \vdash \texttt{apply}\ f\,(a_1, \ldots, a_n) : t}
$$

$$
\frac{\Gamma' = \Gamma[f_j \mapsto (\vec{t}_j \to r_j)]_{j=1}^{k} \qquad
      \Gamma'[\vec{x}_j \mapsto \vec{t}_j] \vdash B_j : r_j' ,\ r_j' \approx r_j \ (1 \le j \le k) \qquad
      \Gamma' \vdash b : t}
     {\Gamma \vdash \texttt{letrec}\ r_1\, f_1(\vec{x}_1 : \vec{t}_1) = B_1 \ldots\ \texttt{in}\ b\ \texttt{end} : t}
$$

En `letrec`, el tipo declarado de **todas** las funciones entra a $\Gamma'$
antes de chequear los cuerpos: por eso una función puede llamarse a sí misma y
a las demás.

**Transacciones:**

$$
\frac{\Gamma \vdash b : t \qquad \Gamma[m \mapsto \texttt{string}] \vdash h : t' \qquad t \approx t'}
     {\Gamma \vdash \texttt{atomic}\ b\ \texttt{onfail}\,(m)\ h\ \texttt{end} : \text{común}(t, t')}
\qquad
\frac{\Gamma \vdash e : t,\ t \approx \texttt{string}}{\Gamma \vdash \texttt{abort}(e) : \bot}
$$

**Registros**, con
$\Delta(R) = (c_1 : t_1, \ldots, c_n : t_n)$:

$$
\frac{\{d_1, \ldots, d_n\} = \{c_1, \ldots, c_n\} \text{ sin repetidos} \qquad \Gamma \vdash e_i : t_i',\ t_i' \approx t_{\pi(i)}}
     {\Gamma \vdash \texttt{new}\ R\ \{\, d_1 = e_1, \ldots, d_n = e_n \,\} : R}
\qquad
\frac{\Gamma \vdash e : R \qquad (c : t) \in \Delta(R)}{\Gamma \vdash \texttt{field}(e, c) : t}
$$

donde $\pi(i)$ es la posición del campo $d_i$ en la declaración.

**Primitivas** ($\tau \in \{\texttt{int}, \texttt{float}\}$):

$$
\frac{\Gamma \vdash e_1 : \tau \quad \Gamma \vdash e_2 : \tau}{\Gamma \vdash \oplus(e_1, e_2) : \tau}\ \ \oplus \in \{+,-,*,/\}
\qquad
\frac{\Gamma \vdash e_1 : \texttt{int} \quad \Gamma \vdash e_2 : \texttt{int}}{\Gamma \vdash \%(e_1, e_2) : \texttt{int}}
\qquad
\frac{\Gamma \vdash e_1 : \tau \quad \Gamma \vdash e_2 : \tau}{\Gamma \vdash \lessgtr(e_1, e_2) : \texttt{bool}}
$$

$$
\frac{\Gamma \vdash e_1 : t \quad \Gamma \vdash e_2 : t}{\Gamma \vdash {==}(e_1, e_2) : \texttt{bool}}
\qquad
\frac{\Gamma \vdash e_i : \texttt{bool}}{\Gamma \vdash \texttt{and}(e_1, e_2) : \texttt{bool}}
\qquad
\frac{\Gamma \vdash e_i : \texttt{string}}{\Gamma \vdash \texttt{concat}(e_1, \ldots) : \texttt{string}}
$$

$$
\frac{\Gamma \vdash e : \texttt{string}}{\Gamma \vdash \texttt{length}(e) : \texttt{int}}
\qquad
\frac{\Gamma \vdash e : t}{\Gamma \vdash \texttt{to-string}(e) : \texttt{string}}
\qquad
\frac{\Gamma \vdash e : \texttt{string}}{\Gamma \vdash \texttt{to-number}(e) : \texttt{int}}
\qquad
\frac{\Gamma \vdash e : t}{\Gamma \vdash \texttt{print}(e) : \texttt{unit}}
$$

con las mismas reglas para `!=` que para `==`, para `or` que para `and`, y
`not` con un operando `bool`. En las reglas de primitivas, un operando de tipo
$\bot$ también se acepta, igual que en `check-equal-type!`.

**Programa:**
$\vdash \texttt{record} \ldots\ e : t$ si las declaraciones no repiten nombres y
$[\,] \vdash e : t$. Si alguna premisa falla, el chequeador reporta el primer
error con «Se esperaba $t$ y se encontro $t'$ en: $e$» y el programa **no se
evalúa** (prueba `un programa mal tipado no se evalua`).

**Solidez (enunciado y argumento).** Decimos que un ambiente de valores $\rho$
**concuerda** con $\Gamma$ (bajo un almacén $\sigma$) si para cada
$x \in \text{dom}(\Gamma)$, $\rho(x)$ es un valor de tipo $\Gamma(x)$. Que un
valor $v$ tenga tipo $t$ significa lo siguiente:

- un entero tiene tipo `int` y un flotante tipo `float`;
- una referencia `(a-ref ℓ)` tiene tipo `ref(t)` si $\sigma(\ell)$ tiene tipo
  $t$;
- una clausura tiene tipo $(\vec{t} \to t)$ si aplicada a argumentos de tipos
  $\vec{t}$ da un valor de tipo $t$ (cuando termina);
- un registro `(un-registro R …)` tiene tipo $R$.

**Afirmación.** Si $\Gamma \vdash e : t$ con $t \ne \bot$, $\rho$ concuerda con
$\Gamma$ y todas las celdas de $\sigma$ tienen el tipo con que se crearon,
entonces, si `value-of(e, ρ)` termina normalmente, su valor tiene tipo $t$ y el
almacén sigue cumpliendo esa condición.

El argumento es por inducción sobre la derivación, regla por regla:

- `ref` crea una celda de tipo $t$;
- `set` escribe en una celda `ref(t)` un valor de tipo $t$, así que la
  condición del almacén se mantiene;
- `apply` extiende el ambiente de la clausura con argumentos de los tipos
  declarados, así que el nuevo ambiente concuerda;
- `atomic` devuelve un valor del cuerpo o del manejador, que tienen el mismo
  tipo, y si revierte, el almacén vuelve a $\sigma_0$ (Teorema 3.3), que cumplía
  la condición.

Las únicas formas de no terminar normalmente son un `abort` que atrapa un
`atomic` (y entonces el valor es el del manejador), un `abort` fuera de todo
bloque, la división por cero, `to-number` con una cadena que no es un entero, o
un ciclo infinito. Ninguno produce un valor del tipo equivocado. Por eso las
verificaciones dinámicas de `value-of` (`como-referencia`, `exigir-booleano`,
`dos-numeros`…) nunca fallan en un programa bien tipado: quedan como una segunda
red de seguridad.

---

## 4. Referencias

- Friedman, D. P., & Wand, M. *Essentials of Programming Languages*,
  3.ª ed., MIT Press, 2008. Secciones 1.2 y 1.3 (inducción estructural),
  3.2–3.4 (ambientes, `proc`, `letrec` y `extend-env-rec`), 4.2 (EXPLICIT-REFS
  e IMPLICIT-REFS), 4.3 (paso por valor y por referencia), 5.4 (excepciones) y
  7.3 (chequeador de tipos).
- Enunciado del proyecto final TxLang-UV, FLP 2026-2, Universidad del Valle.
