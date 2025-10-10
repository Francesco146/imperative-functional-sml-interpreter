# Interprete SML per un Linguaggio Imperativo Funzionale

## Introduzione

Questo progetto implementa un **interprete completo per un linguaggio imperativo funzionale** ispirato a Standard ML, sviluppato in **Moscow ML (MOSML)**.

### Caratteristiche principali

L'interprete implementa:

- **Semantica operazionale a piccoli passi (small-step)** e **a grandi passi (big-step)**
- **Valutazione call-by-value (CBV)** e **call-by-name (CBN)**
- **Costrutti concorrenti**: esecuzione parallela (`||`), scelta non deterministica (`⊕`), sincronizzazione con `await`/`protect`
- **Sistema di tipi strutturale** con sottotipaggio per record e funzioni
- **Downcast espliciti** con controlli a runtime
- **Gestione dello stato mutabile** tramite store e riferimenti
- **Alpha-conversion** per evitare cattura di variabili nelle sostituzioni
- **Ricorsione con punti fissi** (fixpoint) sia in CBV che in CBN

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Architettura del Sistema

### Visione d'insieme

L'interprete è organizzato secondo un'architettura **stratificata e modulare**, dove ogni livello si occupa di una responsabilità specifica nel processo di interpretazione. La separazione dei compiti facilita la comprensione, il testing e l'estensione del sistema.

```mermaid
graph TB
    Main[Main.sml]
    Main --> Core[Core Layer]
    Main --> Utils[Utils Layer]
    Main --> Print[PrettyPrint Layer]
    Main --> Sem[Semantics Layer]
    Main --> Type[TypeSystem Layer]
    Main --> Eval[Evaluation Layer]
    Main --> Test[Tests Layer]
```

### Layer e responsabilità

#### 1. **Core Layer** (`src/Core/`)

Il cuore del sistema, che definisce le **strutture dati fondamentali**:

- **`Types.sml`**: definisce i tipi del linguaggio (int, bool, funzioni, record, riferimenti)
- **`Syntax.sml`**: definisce l'AST (Abstract Syntax Tree) del linguaggio con tutte le espressioni supportate
- **`Values.sml`**: implementa il predicato `is_value` che distingue i valori dalle espressioni riducibili

#### 2. **Semantics Layer** (`src/Semantics/`)

Implementa le **regole di riduzione operazionale**:

- **`SmallStep.sml`**: semantica a piccoli passi con la funzione `reduce : expr * store -> option (expr * store)`
- **`BigStepCBV.sml`**: semantica a grandi passi con valutazione call-by-value
- **`BigStepCBN.sml`**: semantica a grandi passi con valutazione call-by-name
- **`Store.sml`**: gestione dello stato mutabile (heap)
- **`Substitution.sml`**: sostituzione di variabili con alpha-conversion automatica
- **`ValueCast.sml`**: implementazione dei downcast runtime per record e funzioni

#### 3. **TypeSystem Layer** (`src/TypeSystem/`)

Implementa il **sistema di tipi con sottotipaggio**:

- **`Subtyping.sml`**: definisce la relazione di sottotipaggio `<:` con width/depth subtyping per record e varianza per funzioni
- **`TypeChecker.sml`**: inferenza di tipi e controllo di consistenza con la funzione `infertype'`

#### 4. **Evaluation Layer** (`src/Evaluation/`)

Coordina l'**esecuzione e il confronto tra semantiche**:

- **`Evaluator.sml`**: fornisce funzioni di alto livello per eseguire programmi con trace completa
- **`Comparison.sml`**: confronta i risultati delle diverse semantiche (small-step vs big-step, CBV vs CBN)

#### 5. **Utils Layer** (`src/Utils/`)

Fornisce **utility di supporto**:

- **`Random.sml`**: generazione pseudo-casuale per scelte non deterministiche
- **`Fresh.sml`**: generazione di nomi di variabili freschi per alpha-conversion
- **`ListOps.sml`**: operazioni avanzate su liste
- **`Colors.sml`**: colorazione ANSI per output formattato

#### 6. **PrettyPrint Layer** (`src/PrettyPrint/`)

Gestisce la **formattazione dell'output**:

- **`PrintExpr.sml`**: stampa espressioni e AST
- **`PrintStore.sml`**: stampa lo stato dello store
- **`PrintType.sml`**: stampa tipi con supporto per record e funzioni

#### 7. **Tests Layer** (`src/Tests/`)

Contiene **suite di test complete** per validare ogni aspetto dell'interprete

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Flusso dei dati nell'interprete

Il processo di interpretazione segue un percorso ben definito, dalla rappresentazione testuale del programma fino alla sua esecuzione con produzione di output.

```mermaid
sequenceDiagram
    participant User as Utente/Test
    participant Main as Main.sml
    participant Syntax as AST (Syntax)
    participant TC as TypeChecker
    participant Eval as Evaluator
    participant SS as SmallStep
    participant BS as BigStep
    participant Store as Store
    participant Output as Output

    User->>Main: Programma sorgente (AST diretto)
    Main->>Syntax: Costruzione AST
    Syntax-->>Main: expr
    
    Main->>TC: infertype'(expr, store)
    TC->>TC: Analisi tipi + sottotipaggio
    alt Errore di tipo
        TC-->>Main: Errore (tipo inconsistente)
        Main-->>User: Messaggio di errore
    else Tipo valido
        TC-->>Main: tipo inferito
        Main->>Eval: printreduce(expr, store)
        
        loop Finché non è un valore
            Eval->>SS: reduce(expr, store)
            SS->>Store: Lettura/Scrittura riferimenti
            Store-->>SS: store aggiornato
            SS->>SS: Applica regola di riduzione
            alt Espressione riducibile
                SS-->>Eval: SOME(expr', store')
                Eval->>Output: Stampa passo di riduzione
            else Valore o errore
                SS-->>Eval: NONE
            end
        end
        
        Eval->>BS: Valutazione big-step (confronto)
        BS->>BS: Valutazione ricorsiva CBV/CBN
        BS-->>Eval: Risultato finale
        
        Eval->>Output: Stampa risultato + confronto
        Output-->>User: Valore finale + store
    end
```

#### Descrizione del flusso

1. **Input**: L'utente (o test) fornisce un programma già rappresentato come AST (albero sintattico astratto)
2. **Type Checking**: Il `TypeChecker` analizza l'espressione, inferisce i tipi e verifica la consistenza rispetto alle regole di sottotipaggio
3. **Valutazione small-step**: L'`Evaluator` invoca ripetutamente `SmallStep.reduce` che applica una singola regola di riduzione per volta, aggiornando lo store quando necessario
4. **Interazione con lo Store**: Le operazioni di assegnamento (`l := e`) e dereferenziazione (`!l`) modificano e leggono lo stato mutabile
5. **Valutazione big-step**: Parallelamente viene eseguita anche la valutazione a grandi passi (CBV o CBN) per confronto
6. **Output**: Ogni passo di riduzione viene stampato con formattazione colorata, mostrando la transizione `<expr, store> --> <expr', store'>`

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Strutture dati chiave

#### Abstract Syntax Tree (AST)

L'AST è definito come un datatype ricorsivo in `src/Core/Syntax.sml`. Il linguaggio usa un tipo per gli operatori binari (`oper`) e un costruttore `Op` per le operazioni infisse. Ecco la forma attuale principale:

```sml
(* Operatori binari supportati *)
datatype oper = Plus | Minus | Times | Div | Mod | Eq | NEQ | LT | LTEQ | GT | GTEQ | And | Or

(* Espressioni principali del linguaggio *)
datatype expr =
      Integer of int                           (* Letterale intero (es. 5) *)
    | Boolean of bool                          (* Letterale booleano (es. true) *)
    | Op of expr * oper * expr                 (* Operazione binaria: e.g. 5 + 3, a < b, e1 && e2 *)
    | Not of expr                              (* Negazione logica: not e *)
    | If of expr * expr * expr                 (* Condizionale: if e1 then e2 else e3 *)
    | Assign of string * expr                  (* Assegnamento: x := e *)
    | Deref of string                          (* Dereferenziazione / accesso: !x *)
    | Skip                                     (* Istruzione nulla *)
    | Seq of expr * expr                       (* Sequenza: e1; e2 *)
    | While of expr * expr                     (* Ciclo: while e1 do e2 *)
    | Choice of expr * expr                    (* Scelta non-deterministica: e1 ⊕ e2 *)
    | Parallel of expr * expr                  (* Esecuzione parallela: e1 || e2 *)
    | Await of expr * expr                     (* Await-protect: await e1 protect e2 end *)
    | Record of (string * expr) list           (* Record: lista ordinata di (etichetta, espressione) *)
    | Proj of string * expr                    (* Proiezione: #label e *)
    | Cast of type_L1 * expr                   (* Downcast esplicito: (T) e *)
    | Var of string                            (* Variabile: x *)
    | Fn of string * type_L1 * expr            (* fn x : T => e *)
    | App of expr * expr                       (* Applicazione CBV: e_fn e_arg *)
    | AppCBN of expr * expr                    (* Applicazione CBN: e_fn e_arg (arg non valutato) *)
    | Let of string * type_L1 * expr * expr    (* let x : T = e1 in e2 (CBV) *)
    | LetCBN of string * type_L1 * expr * expr (* letCBN x : T = e1 in e2 (CBN) *)
    | Fix of expr                              (* fix e (stile CBN) *)
    | FixV of expr                             (* fix_v e (fixpoint CBV-safe) *)
    | Rec of string * expr                     (* rec f.B (sugar CBN) *)
    | RecV of string * expr                    (* rec_v f.B (sugar CBV) *)
```

Ogni costruttore rappresenta una forma sintattica del linguaggio. L'AST è **immutabile** e viene trasformato passo dopo passo durante la riduzione.

Nota: `Op` usa il tipo `oper` per tutte le operazioni infisse (aritmetiche, relazionali e logiche). `Not` è il corrispondente unario per la negazione booleana.

#### Sistema di tipi

I tipi sono rappresentati da un datatype in `Types.sml`:

```sml
datatype typ =
    IntType                                     (* int *)
  | BoolType                                    (* bool *)
  | UnitType                                    (* unit, per Skip *)
  | FunType of typ * typ                        (* t1 -> t2 *)
  | RecordType of (string * typ) list           (* { l1 : t1, ..., ln : tn } *)
  | RefType of typ                              (* ref t (opzionale) *)
```

Il sistema di tipi supporta:

- **Tipi base**: int, bool, unit
- **Tipi funzionali**: `t1 -> t2` (con varianza)
- **Tipi record**: `{ campo1 : tipo1, ..., campoN : tipoN }` (con sottotipaggio strutturale)

#### Store (memoria mutabile)

Lo store è implementato come una **lista associativa** (string * int) che mappa identificatori di locazione a valori interi:

```sml
type store = (string * int) list
```

Funzioni principali in `Store.sml`:

- `lookup : store -> string -> int option` - recupera il valore associato a una locazione
- `update : store -> string -> int -> store` - aggiorna il valore di una locazione
- `init : string list -> store` - inizializza lo store con valori a 0

Nota: lo store contiene solo **valori interi**, quindi operazioni come `l := true` causano errori a runtime (type safety).

#### Environment (ambiente di valutazione)

Nelle semantiche big-step, l'ambiente associa **variabili a valori** o **espressioni** (nel caso CBN):

```sml
(* Per CBV *)
type env = (string * expr) list  where expr must be a value

(* Per CBN *)
type env = (string * expr) list  where expr can be any expression
```

L'ambiente viene esteso durante la valutazione di `let` e `fn`, e viene consultato quando si valuta una `Var`.

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Design e Scelte Progettuali

### Paradigma interpretativo

Questo interprete adotta un **modello ibrido** che combina due approcci complementari:

#### 1. Interprete ad albero (Tree-walking interpreter)

L'interprete lavora direttamente sull'**Abstract Syntax Tree** senza compilazione intermedia. Questo approccio è semplice e diretto. Ideale per un contesto didattico.

#### 2. Semantica a piccoli passi (Small-step semantics)

La funzione `reduce : expr * store -> option (expr * store)` applica **una singola regola di riduzione** per volta, trasformando gradualmente l'espressione fino a ottenere un valore.

**Motivazione:**

- Permette di **osservare ogni transizione** dello stato del programma
- Rispecchia fedelmente la **semantica operazionale strutturale** (Structural Operational Semantics)

**Regola generale:**

```
Se <e, σ> --> <e', σ'> allora reduce(e, σ) = SOME(e', σ')
Se e è un valore, reduce(e, σ) = NONE
```

### Ordine di valutazione: left-to-right

Tutte le operazioni binarie sono valutate **da sinistra a destra** in modo deterministico:

```sml
(* Esempio da SmallStep.sml *)
| reduce (Plus(e1, e2), s) =
    if Values.is_value e1 andalso Values.is_value e2 then
        (* entrambi valori: esegui l'operazione *)
        ...
    else if Values.is_value e1 then
        (* LEFT IS VALUE: riduci il destro *)
        case reduce(e2, s) of
            SOME(e2', s') => SOME(Plus(e1, e2'), s')
          | NONE => NONE
    else
        (* LEFT NOT VALUE: riduci il sinistro *)
        case reduce(e1, s) of
            SOME(e1', s') => SOME(Plus(e1', e2), s')
          | NONE => NONE
```

Questa scelta garantisce **determinismo** nelle riduzioni sequenziali (eccetto per costrutti esplicitamente non deterministici come `Choice` e `Parallel`).

### Gestione del non-determinismo

I costrutti concorrenti introducono **non-determinismo esplicito**:

#### Scelta casuale (`Choice`)

```sml
| reduce (Choice(e1, e2), s) =
    if Random.rand() then
        SOME(e1, s)  (* scegli il ramo sinistro *)
    else
        SOME(e2, s)  (* scegli il ramo destro *)
```

La scelta è **probabilistica** e dipende da `Random.rand()`. Questo modella scelte non deterministiche in modo concreto, permettendo di testare diversi path di esecuzione.

#### Esecuzione parallela (`Parallel`)

```sml
| reduce (Parallel(e1, e2), s) =
    let
        val can_reduce_left = (not (Values.is_value e1))
        val can_reduce_right = (not (Values.is_value e2))
    in
        if can_reduce_left andalso can_reduce_right then
            (* entrambi riducibili: scelta casuale *)
            if Random.rand() then
                reduce_left()
            else
                reduce_right()
        else if can_reduce_left then
            reduce_left()
        else if can_reduce_right then
            reduce_right()
        else
            (* entrambi valori: Parallel(v1, v2) -> Skip *)
            SOME(Skip, s)
    end
```

Quando entrambi i rami sono riducibili, l'interprete **sceglie casualmente** quale ridurre, modellando l'**interleaving** dell'esecuzione concorrente. Questo permette di osservare **race condition** realistiche.

### Sottotipaggio strutturale

Il sistema di tipi implementa **sottotipaggio nominale** per record e funzioni:

#### Width subtyping (record)

Un record con **più campi** è sottotipo di uno con **meno campi**:

```
{ a : int, b : int, c : bool } <: { a : int, b : int }
```

**Intuizione**: se un contesto richiede un record con campi `{a, b}`, un record con campi `{a, b, c}` può essere usato (i campi extra sono tagliati).

#### Depth subtyping (record)

Il sottotipaggio è **covariante nei tipi dei campi**:

```
Se T1 <: T2 allora { a : T1 } <: { a : T2 }
```

#### Varianza delle funzioni

Le funzioni seguono la regola classica di **controvarianza sugli argomenti** e **covarianza sui risultati**:

```
Se S2 <: S1 e T1 <: T2 allora (S1 -> T1) <: (S2 -> T2)
```

**Intuizione**: una funzione che accetta argomenti **più generali** (S1 ⊒ S2) può essere usata dove è richiesta una funzione con argomenti più specifici.

**Esempio:**

```sml
(* f accetta {p : int}, g richiede {p : int, q : int} *)
let f : {p : int} -> {a : int} = ...
(* Posso chiamare f con {p : int, q : int} perché *)
(* {p : int, q : int} <: {p : int} *)
```

### Downcast con controlli runtime

I **cast espliciti** permettono di restringere il tipo di un'espressione, con controlli a runtime:

```sml
Cast(target_type, expr)
```

**Controlli implementati** in `ValueCast.sml`:

1. **Record**: verifica che tutti i campi richiesti da `target_type` esistano nel valore runtime
2. **Funzioni**: verifica compatibilità di varianza tra tipo sorgente e target

Se il cast fallisce, viene sollevata un'eccezione `Fail` con un messaggio dettagliato.

**Trade-off:**

- **Pro**: permette flessibilità espressiva mantenendo type safety
- **Contro**: errori spostati da compile-time a runtime

### Alpha-conversion automatica

Per evitare **cattura di variabili** durante la sostituzione, l'interprete implementa alpha-conversion in `Substitution.sml`:

```sml
(* Se sostituisco x con v in (fn y => x + y) *)
(* e v contiene y libera, devo rinominare y *)
substitute x v (Fn(y, t, body)) =
    if y = x then
        Fn(y, t, body)  (* y maschera x, non sostituisco *)
    else if y ∈ FV(v) then
        (* CATTURA! Rinomino y in y_fresh *)
        let val y_fresh = Fresh.fresh_var y
        in Fn(y_fresh, t, substitute x v (rename y y_fresh body))
        end
    else
        Fn(y, t, substitute x v body)
```

Questo garantisce **correttezza della sostituzione** preservando la semantica del programma.

### Separazione tra CBV e CBN

L'interprete mantiene **semantiche distinte** per call-by-value e call-by-name:

- **Let vs LetCBN**: il primo valuta il binding prima della sostituzione, il secondo sostituisce l'espressione non valutata
- **App vs AppCBN**: simile per applicazioni di funzione
- **BigStepCBV.sml vs BigStepCBN.sml**: implementazioni separate per confronto diretto

Questo permette di **osservare le differenze** comportamentali, specialmente in presenza di effetti collaterali:

```sml
(* CBV: l'argomento è valutato una volta *)
let x = (l := !l + 1; !l) in x + x
(* Risultato: 2 se l iniziale è 0 *)

(* CBN: l'argomento è valutato a ogni uso *)
letCBN x = (l := !l + 1; !l) in x + x
(* Risultato: 3 se l iniziale è 0 *)
```

### Fixpoint e Ricorsione

Questa sezione descrive i costrutti di punto fisso (fixpoint) e come vengono modellati sia in semantica call-by-name (CBN) sia in call-by-value (CBV). I fixpoint consentono di definire funzioni ricorsive senza introdurre nomi globali e sono fondamentali nella teoria della ricorsione.

#### Concetto di base

Un punto fisso di una funzione `f` è un valore `p` tale che `f(p) = p`. Nei calcoli lambda questo si usa per esprimere ricorsione: un combinatore `fix` ha la proprietà che per ogni termine `M` si ha `fix M → M (fix M)` (CBN).

#### Costruttori e regole operative

- Call-by-name (CBN):

    Definiamo

    ```sml
    A  ≜ fn x : _ => fn y : _ => y (x x y)
    fix ≜ A A
    ```

    Regola operativa (Fix-cbn):

    ```text
    fix e → e (fix e)
    ```

- Call-by-value (CBV) — versione che evita l'espansione infinita:

    Definiamo

    ```sml
    A_v ≜ fn x : _ => fn y : _ => y (fn z => (x x y) z)
    fix_v ≜ A_v A_v
    ```

    Regola operativa (Fix-cbv):

    ```text
    fix_v e → e (fn z => (fix_v e) z)
    ```

    Questa variante ritarda la ricorsione dentro un'astrazione `fn z => ...` (un valore), evitando l'espansione indefinita sotto CBV.

#### Esempio: fattoriale (CBN)

```sml
Fact ≜ fn f : int -> int => fn z : int =>
                     if Op(z, Eq, Integer 0) then Integer 1
                     else Op(Op(z, Times, App(Var "f", Op(z, Minus, Integer 1))), /* omitted */)

fact ≜ Fix Fact
```

Riduzione informale:

```
fact 3 → (fn z => if z = 0 then 1 else z × fact(z − 1)) 3 → 3 × fact 2 → ... → 6
```

### Regola di typing (informale)

Una regola di typing utile per `fix` è:

```
(T-Fix)
Γ ⊢ e : (T1 → T2) → (T1 → T2)
—————————————————————————————
Γ ⊢ fix e : T1 → T2
```

Questa regola richiede che `e` trasformi funzioni `T1 → T2` in funzioni `T1 → T2`.

#### Nota sul comportamento e sull'implementazione

- In CBN `fix` espande pigramente e permette definizioni ricorsive standard.
- In CBV bisogna introdurre la versione `fix_v` che incapsula la ricorsione sotto una lambda per essere un valore; altrimenti il combinatore diverge per espansione immediata.
- Nel repository i costrutti `Fix` e `FixV` (e i suffix sugar `Rec`/`RecV`) sono forniti per distinguere comportamenti CBN/CBV e sono implementati nei moduli semantici (`BigStepCBN.sml`, `BigStepCBV.sml`, `SmallStep.sml`) seguendo le regole illustrate.

Per esempi completi e le implementazioni vedere `src/Semantics/BigStepCBN.sml`, `src/Semantics/BigStepCBV.sml` e `src/Core/Syntax.sml`.

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Funzionamento Interno dei Moduli

### 1. Small-Step Semantics (`SmallStep.sml`)

Il modulo `SmallStep` è il **cuore dell'interprete**, implementando le regole di riduzione operazionale.

#### Funzione principale: `reduce`

```sml
fun reduce (e : expr, s : store) : (expr * store) option
```

**Comportamento:**

- Se `e` può essere ridotto, ritorna `SOME(e', s')` dove `e'` è l'espressione ridotta e `s'` lo store aggiornato
- Se `e` è un valore, ritorna `NONE` (terminazione)
- Se si verifica un errore, solleva eccezione `Fail` con messaggio descrittivo

#### Esempi di regole implementate

**Aritmetica:**

```sml
| reduce (Plus(Integer n1, Integer n2), s) =
    SOME(Integer(n1 + n2), s)

| reduce (Plus(e1, e2), s) =
    if Values.is_value e1 then
        (* e1 è valore, riduci e2 *)
        case reduce(e2, s) of
            SOME(e2', s') => SOME(Plus(e1, e2'), s')
          | NONE => NONE
    else
        (* e1 non è valore, riducilo *)
        case reduce(e1, s) of
            SOME(e1', s') => SOME(Plus(e1', e2), s')
          | NONE => NONE
```

**Assegnamento:**

```sml
| reduce (Assign(loc, Integer n), s) =
    (* assegna n alla locazione loc nello store *)
    SOME(Skip, Store.update s loc n)

| reduce (Assign(loc, e), s) =
    (* prima valuta l'espressione e *)
    case reduce(e, s) of
        SOME(e', s') => SOME(Assign(loc, e'), s')
      | NONE => NONE
```

**Dereferenziazione:**

```sml
| reduce (Deref loc, s) =
    case Store.lookup s loc of
        SOME n => SOME(Integer n, s)
      | NONE => raise Fail ("Locazione " ^ loc ^ " non trovata nello store")
```

**Condizionale:**

```sml
| reduce (If(Boolean true, e_then, _), s) = SOME(e_then, s)
| reduce (If(Boolean false, _, e_else), s) = SOME(e_else, s)
| reduce (If(e_cond, e_then, e_else), s) =
    case reduce(e_cond, s) of
        SOME(e_cond', s') => SOME(If(e_cond', e_then, e_else), s')
      | NONE => NONE
```

**Applicazione di funzione (CBV):**

```sml
| reduce (App(Fn(x, t, body), v), s) =
    if Values.is_value v then
        (* sostituisci v per x nel corpo della funzione *)
        SOME(Substitution.substitute x v body, s)
    else
        (* prima valuta l'argomento *)
        case reduce(v, s) of
            SOME(v', s') => SOME(App(Fn(x, t, body), v'), s')
          | NONE => NONE

| reduce (App(e_fn, e_arg), s) =
    if Values.is_value e_fn then
        (* funzione è valore, riduci argomento *)
        case reduce(e_arg, s) of
            SOME(e_arg', s') => SOME(App(e_fn, e_arg'), s')
          | NONE => NONE
    else
        (* riduci la funzione *)
        case reduce(e_fn, s) of
            SOME(e_fn', s') => SOME(App(e_fn', e_arg), s')
          | NONE => NONE
```

#### Gestione della concorrenza

**Esecuzione parallela:**

```sml
| reduce (Parallel(e1, e2), s) =
    let
        val v1 = Values.is_value e1
        val v2 = Values.is_value e2
    in
        if v1 andalso v2 then
            (* entrambi valori: Parallel(v1, v2) -> Skip *)
            SOME(Skip, s)
        else if (not v1) andalso (not v2) then
            (* entrambi riducibili: scelta casuale *)
            if Random.rand() then
                case reduce(e1, s) of
                    SOME(e1', s') => SOME(Parallel(e1', e2), s')
                  | NONE => NONE
            else
                case reduce(e2, s) of
                    SOME(e2', s') => SOME(Parallel(e1, e2'), s')
                  | NONE => NONE
        else if not v1 then
            (* solo e1 riducibile *)
            case reduce(e1, s) of
                SOME(e1', s') => SOME(Parallel(e1', e2), s')
              | NONE => NONE
        else
            (* solo e2 riducibile *)
            case reduce(e2, s) of
                SOME(e2', s') => SOME(Parallel(e1, e2'), s')
              | NONE => NONE
    end
```

**Await-Protect (sincronizzazione):**

```sml
| reduce (Await(cond, body), s) =
    case reduce(cond, s) of
        SOME(Boolean true, s') =>
            (* condizione vera: esegui body atomicamente *)
            let
                fun eval_atomically(e, st) =
                    if Values.is_value e then (e, st)
                    else
                        case reduce(e, st) of
                            SOME(e', st') => eval_atomically(e', st')
                          | NONE => (e, st)
                val (body_final, s_final) = eval_atomically(body, s')
            in
                SOME(body_final, s_final)
            end
      | SOME(Boolean false, s') =>
            (* condizione falsa: riprova (busy-wait) *)
            SOME(Await(cond, body), s')
      | SOME(cond', s') =>
            (* riduci la condizione *)
            SOME(Await(cond', body), s')
      | NONE => NONE
```

Il costrutto `Await` implementa **sezioni critiche**: quando la condizione diventa vera, il corpo viene eseguito **atomicamente** senza interleaving.

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### 2. Big-Step Semantics (`BigStepCBV.sml`, `BigStepCBN.sml`)

Le semantiche a grandi passi valutano un'espressione **direttamente al valore finale** senza passi intermedi.

#### Call-by-Value (`BigStepCBV.sml`)

```sml
fun eval (env : (string * expr) list, e : expr, s : store) 
    : (expr * store)
```

**Caratteristica**: gli argomenti di funzione e i binding di `let` sono **valutati prima** della sostituzione.

**Esempio - Applicazione:**

```sml
| eval (env, App(e_fn, e_arg), s) =
    let
        val (v_fn, s1) = eval(env, e_fn, s)     (* valuta la funzione *)
        val (v_arg, s2) = eval(env, e_arg, s1)   (* valuta l'argomento *)
    in
        case v_fn of
            Fn(x, t, body) =>
                (* sostituisci il VALORE v_arg per x *)
                let val body' = Substitution.substitute x v_arg body
                in eval(env, body', s2)
                end
          | _ => raise Fail "Applicazione a non-funzione"
    end
```

#### Call-by-Name (`BigStepCBN.sml`)

**Caratteristica**: gli argomenti sono **sostituiti non valutati** (thunk).

**Esempio - Applicazione:**

```sml
| eval (env, AppCBN(e_fn, e_arg), s) =
    let
        val (v_fn, s1) = eval(env, e_fn, s)
    in
        case v_fn of
            Fn(x, t, body) =>
                (* sostituisci l'ESPRESSIONE e_arg per x *)
                let val body' = Substitution.substitute x e_arg body
                in eval(env, body', s1)
                end
          | _ => raise Fail "Applicazione a non-funzione"
    end
```

**Differenza chiave**: in CBN, `e_arg` può essere ricalcolato **ogni volta** che `x` appare nel corpo.

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### 3. Type Checker (`TypeChecker.sml`)

Il type checker implementa **inferenza di tipi** e controllo di **consistenza** con il sottotipaggio.

#### Funzione principale: `infertype'`

```sml
fun infertype' (e : expr, s : store) : typ
```

**Comportamento:**

- Inferisce il tipo di `e` dato lo store `s`
- Se il tipo non è consistente, solleva `Fail` con messaggio di errore
- Usa il sottotipaggio per verificare compatibilità

#### Esempi di regole

**Aritmetica:**

```sml
| infertype' (Plus(e1, e2), s) =
    let
        val t1 = infertype'(e1, s)
        val t2 = infertype'(e2, s)
    in
        if t1 = IntType andalso t2 = IntType then
            IntType
        else
            raise Fail "Plus richiede entrambi gli operandi di tipo int"
    end
```

**Applicazione con sottotipaggio:**

```sml
| infertype' (App(e_fn, e_arg), s) =
    let
        val t_fn = infertype'(e_fn, s)
        val t_arg = infertype'(e_arg, s)
    in
        case t_fn of
            FunType(t_param, t_result) =>
                (* verifica sottotipaggio: t_arg <: t_param *)
                if Subtyping.subtype t_arg t_param then
                    t_result
                else
                    raise Fail ("Tipo argomento incompatibile: " ^
                               "atteso " ^ PrintType.type_to_string t_param ^
                               ", ottenuto " ^ PrintType.type_to_string t_arg)
          | _ => raise Fail "Applicazione a non-funzione"
    end
```

**Record e proiezione:**

```sml
| infertype' (Record fields, s) =
    (* inferisce il tipo di ogni campo *)
    RecordType(map (fn (l, e) => (l, infertype'(e, s))) fields)

| infertype' (Proj(label, e), s) =
    case infertype'(e, s) of
        RecordType fields =>
            (case List.find (fn (l, _) => l = label) fields of
                SOME(_, t) => t
              | NONE => raise Fail ("Campo " ^ label ^ " non trovato"))
      | _ => raise Fail "Proiezione su non-record"
```

**Cast con controlli:**

```sml
| infertype' (Cast(target_type, e), s) =
    let
        val source_type = infertype'(e, s)
    in
        (* il cast è sempre permesso staticamente *)
        (* i controlli vengono fatti a runtime *)
        target_type
    end
```

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### 4. Subtyping (`Subtyping.sml`)

Implementa la relazione di sottotipaggio `<:`.

#### Funzione principale: `subtype`

```sml
fun subtype (t1 : typ, t2 : typ) : bool
```

**Regole implementate:**

```sml
(* Riflessività *)
fun subtype (t, t) = true

(* Record: width subtyping *)
(* { a : T1, b : T2, c : T3 } <: { a : T1, b : T2 } *)
fun subtype (RecordType fields1, RecordType fields2) =
    List.all (fn (label2, type2) =>
        case List.find (fn (label1, _) => label1 = label2) fields1 of
            SOME(_, type1) => subtype(type1, type2)  (* depth *)
          | NONE => false
    ) fields2

(* Funzioni: controvarianza arg, covarianza result *)
(* (S2 -> T1) <: (S1 -> T2) se S1 <: S2 e T1 <: T2 *)
fun subtype (FunType(s1, t1), FunType(s2, t2)) =
    subtype(s2, s1) andalso subtype(t1, t2)

(* Altrimenti: false *)
fun subtype (_, _) = false
```

**Width subtyping**: un record con più campi è sottotipo di uno con meno campi (i campi del supertipo devono essere presenti nel sottotipo).

**Depth subtyping**: i tipi dei campi comuni devono essere in relazione di sottotipaggio.

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### 5. Substitution con Alpha-Conversion (`Substitution.sml`)

La sostituzione `[v/x]e` (sostituisci `x` con `v` in `e`) è implementata con **alpha-conversion automatica**.

#### Funzione principale: `substitute`

```sml
fun substitute (x : string, v : expr, e : expr) : expr
```

#### Gestione della cattura

**Caso critico: lambda**

```sml
| substitute (x, v, Fn(y, t, body)) =
    if y = x then
        (* y maschera x: non sostituire *)
        Fn(y, t, body)
    else if member y (free_vars v) then
        (* CATTURA! y appare libera in v *)
        let
            val y_fresh = Fresh.fresh_var y
            val body_renamed = rename y y_fresh body
        in
            Fn(y_fresh, t, substitute x v body_renamed)
        end
    else
        (* nessuna cattura: sostituisci nel corpo *)
        Fn(y, t, substitute x v body)
```

**Funzione `free_vars`**: calcola le variabili libere di un'espressione.

**Funzione `rename`**: rinomina tutte le occorrenze di una variabile.

**Esempio:**

```sml
(* Sostituisci x con (y + 1) in (fn y => x + y) *)
(* Risultato: (fn y_1 => (y + 1) + y_1) *)
```

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### 6. Value Cast (`ValueCast.sml`)

Implementa i **controlli runtime** per i downcast espliciti.

#### Controlli per record

```sml
fun cast_record_value (source_record : expr, target_type : typ) : expr =
    case (source_record, target_type) of
        (Record src_fields, RecordType target_fields) =>
            let
                (* verifica che ogni campo target esista in source *)
                val checked_fields = map (fn (target_label, target_type) =>
                    case List.find (fn (src_label, _) => src_label = target_label) src_fields of
                        SOME(_, src_expr) =>
                            (* campo trovato: cast ricorsivo *)
                            (target_label, cast_value(src_expr, target_type))
                      | NONE =>
                            raise Fail ("Campo " ^ target_label ^ " mancante nel valore sorgente")
                ) target_fields
            in
                Record checked_fields
            end
      | _ => raise Fail "Cast record: valore non è un record"
```

#### Controlli per funzioni

```sml
fun cast_function_value (source_fn : expr, target_type : typ) : expr =
    case (source_fn, target_type) of
        (Fn(x, src_param_type, body), FunType(target_param_type, target_result_type)) =>
            (* Verifica controvarianza: target_param <: src_param *)
            if Subtyping.subtype target_param_type src_param_type then
                (* OK: posso accettare argomenti più generali *)
                (* Verifica covarianza: result attuale <: target_result *)
                (* (questo richiede eseguire la funzione, rimandato al runtime) *)
                source_fn
            else
                raise Fail ("Controvarianza fallita: " ^
                           "serve " ^ PrintType.type_to_string target_param_type ^
                           " <: " ^ PrintType.type_to_string src_param_type)
      | _ => raise Fail "Cast function: valore non è una funzione"
```

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### 7. Evaluator (`Evaluator.sml`)

Coordina l'esecuzione e la stampa dei passi.

#### Funzione `printreduce`

```sml
fun printreduce (e : expr, s : store, max_steps : int) : unit =
    let
        fun loop (current_e, current_s, step_count) =
            if step_count >= max_steps then
                print "Limite passi raggiunto\n"
            else if Values.is_value current_e then
                (* valore finale raggiunto *)
                print_final_state(current_e, current_s)
            else
                case SmallStep.reduce(current_e, current_s) of
                    SOME(next_e, next_s) =>
                        (* stampa la transizione *)
                        (print_step(current_e, current_s, next_e, next_s);
                         loop(next_e, next_s, step_count + 1))
                  | NONE =>
                        print "Nessuna riduzione possibile (probabile errore)\n"
    in
        print_initial_state(e, s);
        loop(e, s, 0)
    end
```

**Output esempio:**

```
< (5 + 3) , { }> --> < 8 , { }> -/-> (un valore)
```

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Esempi di Esecuzione

### Esempio 1: Assegnamento e Dereferenziazione

**Programma:**

```sml
val prog = Seq(Assign("l1", Integer 3), Deref "l1")
val store = [("l1", 1)]
```

**Esecuzione passo-passo:**

```
< l1 := 3; !l1 , { l1 = 1 }> 
--> < skip; !l1 , { l1 = 3 }>       (* assegnamento completato *)
--> < !l1 , { l1 = 3 }>             (* sequenza ridotta *)
--> < 3 , { l1 = 3 }>               (* dereferenziazione *)
-/-> (un valore)
```

**Spiegazione:**

1. `l1 := 3` valuta il lato destro (già valore), aggiorna lo store e ritorna `Skip`
2. `Seq(Skip, e)` si riduce a `e`
3. `!l1` legge il valore dallo store (3) e lo ritorna come `Integer 3`

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Esempio 2: Loop con Incrementi

**Programma:**

```sml
(* Calcola la somma 3 + 2 + 1 = 6 *)
val prog = 
    Seq(Assign("l1", Integer 3),
    Seq(Assign("l2", Integer 0),
    While(Geq(Deref "l1", Integer 1),
          Seq(Assign("l2", Plus(Deref "l2", Integer 2)),
              Assign("l1", Plus(Deref "l1", Integer ~1))))))
```

**Esecuzione (passi significativi):**

```
< l1 := 3; l2 := 0; while (!l1 >= 1) do ... , { l1 = 0, l2 = 0 }>
--> ...
--> < while (!l1 >= 1) do ... , { l1 = 3, l2 = 0 }>
--> < if (!l1 >= 1) then ...; while ... else skip , { l1 = 3, l2 = 0 }>
--> < if true then ...; while ... else skip , { l1 = 3, l2 = 0 }>
--> < l2 := (!l2 + 2); l1 := (!l1 + ~1); while ... , { l1 = 3, l2 = 0 }>
--> ...
--> < while (!l1 >= 1) do ... , { l1 = 2, l2 = 2 }>  (* prima iterazione *)
--> ...
--> < while (!l1 >= 1) do ... , { l1 = 1, l2 = 4 }>  (* seconda iterazione *)
--> ...
--> < while (!l1 >= 1) do ... , { l1 = 0, l2 = 6 }>  (* terza iterazione *)
--> < if (0 >= 1) then ... else skip , { l1 = 0, l2 = 6 }>
--> < if false then ... else skip , { l1 = 0, l2 = 6 }>
--> < skip , { l1 = 0, l2 = 6 }>
-/-> (un valore)
```

**Spiegazione:**

- Il loop `while` si espande in `if` condizionale
- Ogni iterazione decrementa `l1` e incrementa `l2` di 2
- Quando `l1` diventa 0, la condizione è falsa e il loop termina

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Esempio 3: Race Condition con Esecuzione Parallela

**Programma:**

```sml
val prog = Parallel(
    Assign("l1", Plus(Deref "l1", Integer 1)),
    Assign("l1", Plus(Deref "l1", Integer 1))
)
val store = [("l1", 8)]
```

**Esecuzione (una possibile traccia):**

```
< l1 := (!l1 + 1) || l1 := (!l1 + 1) , { l1 = 8 }>
--> < l1 := (8 + 1) || l1 := (!l1 + 1) , { l1 = 8 }>    (* riduci sinistro *)
--> < l1 := (8 + 1) || l1 := (8 + 1) , { l1 = 8 }>      (* riduci destro *)
--> < l1 := (8 + 1) || l1 := 9 , { l1 = 8 }>            (* riduci destro *)
--> < l1 := (8 + 1) || skip , { l1 = 9 }>               (* assegna destro *)
--> < l1 := (8 + 1) , { l1 = 9 }>                       (* Parallel -> e1 *)
--> < l1 := 9 , { l1 = 9 }>                             (* riduci sinistro *)
--> < skip , { l1 = 9 }>                                (* assegna sinistro *)
-/-> (un valore)
```

**Risultato finale:** `l1 = 9` (invece di 10!)

**Spiegazione della race condition:**

- Entrambi i rami leggono `l1` (valore 8) **prima** che l'altro scriva
- Il ramo destro calcola `8 + 1 = 9` e scrive
- Il ramo sinistro aveva già calcolato `8 + 1 = 9` (usando il vecchio valore) e sovrascrive con 9
- Risultato: un incremento viene "perso"

**Traccia alternativa possibile** (ordine diverso):

```
< l1 := (!l1 + 1) || l1 := (!l1 + 1) , { l1 = 8 }>
--> < l1 := (!l1 + 1) || l1 := (8 + 1) , { l1 = 8 }>    (* riduci destro *)
--> < l1 := (8 + 1) || l1 := (8 + 1) , { l1 = 8 }>      (* riduci sinistro *)
--> < l1 := 9 || l1 := (8 + 1) , { l1 = 8 }>            (* riduci sinistro *)
--> < skip || l1 := (8 + 1) , { l1 = 9 }>               (* assegna sinistro *)
--> < l1 := (8 + 1) , { l1 = 9 }>                       (* Parallel -> e2 *)
--> < l1 := 9 , { l1 = 9 }>                             (* riduci destro *)
--> < skip , { l1 = 9 }>                                (* assegna destro *)
-/-> (un valore)
```

Stesso risultato: il **non-determinismo** di `Parallel` porta comunque a race condition.

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Esempio 4: Mutex con Await-Protect

**Programma:**

```sml
val prog = Seq(
    Assign("mutex", Integer 1),
    Parallel(
        Seq(Await(Geq(Deref "mutex", Integer 1),
                  Assign("mutex", Integer 0)),
            Seq(Assign("x", Plus(Deref "x", Integer 1)),
                Assign("mutex", Integer 1))),
        Seq(Await(Geq(Deref "mutex", Integer 1),
                  Assign("mutex", Integer 0)),
            Seq(Assign("x", Plus(Deref "x", Integer 2)),
                Assign("mutex", Integer 1)))
    ))
```

**Esecuzione (passi chiave):**

```
< mutex := 1; ... , { mutex = 0, x = 0 }>
--> < Parallel(await... || await...) , { mutex = 1, x = 0 }>
--> < Parallel(skip || await...) , { mutex = 0, x = 0 }>      (* ramo sinistro acquisisce *)
    (* Await esegue ATOMICAMENTE: mutex := 0 *)
--> < Parallel(x := (!x + 1); ... || await...) , { mutex = 0, x = 0 }>
    (* ramo destro bloccato: mutex = 0, condizione falsa *)
--> < Parallel(x := 1; mutex := 1 || await...) , { mutex = 0, x = 0 }>
--> < Parallel(skip; mutex := 1 || await...) , { mutex = 0, x = 1 }>
--> < Parallel(mutex := 1 || await...) , { mutex = 0, x = 1 }>
--> < Parallel(skip || await...) , { mutex = 1, x = 1 }>      (* ramo sinistro rilascia *)
--> < await... , { mutex = 1, x = 1 }>                   (* Parallel terminato *)
--> < skip , { mutex = 0, x = 3 }>                       (* ramo destro esegue atomicamente *)
    (* Await esegue: mutex := 0; x := (!x + 2); mutex := 1 *)
-/-> (un valore)
```

**Risultato finale:** `x = 3` (corretto: 1 + 2)

**Spiegazione:**

- `Await` implementa **mutua esclusione**: solo un processo alla volta può entrare nella sezione critica
- Quando `mutex = 0`, la condizione `!mutex >= 1` è falsa → il processo aspetta
- Quando un processo rilascia il mutex (`mutex := 1`), l'altro può acquisirlo
- **Nessuna race condition**: gli incrementi sono serializzati

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Esempio 5: Sottotipaggio con Record

**Programma:**

```sml
val prog = 
    Let("r", RecordType [("a", IntType), ("b", IntType)],
        Record [("a", Integer 5), ("b", Integer 10)],
        Proj("a", Cast(RecordType [("a", IntType)], Var "r")))
```

**Tipo statico:**

```
r : { a : int, b : int }
Cast({ a : int }, r) : { a : int }     (* downcast *)
#a (...) : int
```

**Esecuzione:**

```
< let r : { a : int, b : int } = { a = 5, b = 10 } in #a (({ a : int })r) , { }>
--> < #a (({ a : int }){ a = 5, b = 10 }) , { }>    (* sostituzione *)
--> < #a { a = 5 } , { }>                           (* cast OK: campo 'a' presente *)
--> < 5 , { }>                                      (* proiezione *)
-/-> (un valore)
```

**Controlli runtime del cast:**

1. Verifica che il valore sorgente `{ a = 5, b = 10 }` contenga tutti i campi richiesti da `{ a : int }` → OK (campo `a` presente)
2. Cast ricorsivo sul tipo del campo: `int <: int` → OK
3. Risultato: `{ a = 5 }` (campo `b` scartato)

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Esempio 6: Downcast Fallito

**Programma:**

```sml
val prog = 
    Let("r", RecordType [("a", IntType)],
        Record [("a", Integer 1)],
        Proj("b", Cast(RecordType [("a", IntType), ("b", IntType)], Var "r")))
```

**Esecuzione:**

```
< let r : { a : int } = { a = 1 } in #b (({ a : int, b : int })r) , { }>
--> < #b (({ a : int, b : int }){ a = 1 }) , { }>
--> ❌ Errore: Runtime: downcast fallito: il valore runtime non contiene 
              il campo 'b' richiesto dal tipo target { a : int, b : int }
```

**Spiegazione:**

- Il valore sorgente `{ a = 1 }` non ha il campo `b`
- Il downcast a `{ a : int, b : int }` richiede **entrambi** i campi `a` e `b`
- **Width subtyping è covariante**, non si può "aggiungere" campi con un cast
- Eccezione sollevata con messaggio descrittivo

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Esempio 7: CBV vs CBN con Effetti Collaterali

**Programma CBV:**

```sml
val prog = Seq(
    Assign("a", Integer 0),
    App(Fn("x", IntType, Plus(Var "x", Var "x")),
        Seq(Assign("a", Plus(Deref "a", Integer 1)), Deref "a"))
)
```

**Esecuzione CBV:**

```
< a := 0; ((fn x => x + x) (a := (!a + 1); !a)) , { a = 0 }>
--> < ((fn x => x + x) (a := (!a + 1); !a)) , { a = 0 }>
--> < ((fn x => x + x) (a := 1; !a)) , { a = 0 }>         (* valuta arg *)
--> < ((fn x => x + x) (skip; !a)) , { a = 1 }>
--> < ((fn x => x + x) !a) , { a = 1 }>
--> < ((fn x => x + x) 1) , { a = 1 }>                    (* arg valutato *)
--> < (1 + 1) , { a = 1 }>                                (* sostituisce 1 *)
--> < 2 , { a = 1 }>
-/-> (un valore)
```

**Risultato CBV:** `2` con store `{ a = 1 }`

**Programma CBN (stesso, ma con AppCBN):**

```sml
val prog = Seq(
    Assign("a", Integer 0),
    AppCBN(Fn("x", IntType, Plus(Var "x", Var "x")),
           Seq(Assign("a", Plus(Deref "a", Integer 1)), Deref "a"))
)
```

**Esecuzione CBN:**

```
< a := 0; (CBN (fn x => x + x) (a := (!a + 1); !a)) , { a = 0 }>
--> < (CBN (fn x => x + x) (a := (!a + 1); !a)) , { a = 0 }>
--> < ((a := (!a + 1); !a) + (a := (!a + 1); !a)) , { a = 0 }>  (* sostituzione letterale *)
--> < (a := 1; !a + (a := (!a + 1); !a)) , { a = 0 }>           (* riduci sx *)
--> < (skip; !a + (a := (!a + 1); !a)) , { a = 1 }>
--> < (!a + (a := (!a + 1); !a)) , { a = 1 }>
--> < (1 + (a := (!a + 1); !a)) , { a = 1 }>                    (* prima valutazione *)
--> < (1 + (a := 2; !a)) , { a = 1 }>                           (* riduci dx *)
--> < (1 + (skip; !a)) , { a = 2 }>
--> < (1 + !a) , { a = 2 }>
--> < (1 + 2) , { a = 2 }>                                      (* seconda valutazione *)
--> < 3 , { a = 2 }>
-/-> (un valore)
```

**Risultato CBN:** `3` con store `{ a = 2 }`

**Differenza chiave:**

- **CBV**: l'argomento è valutato **una volta** prima della sostituzione → `a` incrementato 1 volta
- **CBN**: l'argomento è valutato **ogni volta** che la variabile appare nel corpo → `a` incrementato 2 volte (una per ogni `x` in `x + x`)

Questo esempio dimostra come la scelta della strategia di valutazione **cambia il comportamento** in presenza di effetti collaterali.

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Struttura del Progetto

```
sml-full-interpreter/
│
├── Main.sml                 # Entry point: carica l'interprete e termina
├── Interactive.sml          # Interprete principale in modalità interattiva REPL
│
├── src/
│   ├── Core/                # Definizioni fondamentali
│   │   ├── Types.sml        # Sistema di tipi (IntType, BoolType, FunType, RecordType)
│   │   ├── Syntax.sml       # AST del linguaggio (expr datatype)
│   │   └── Values.sml       # Predicato is_value e utility
│   │
│   ├── Utils/               # Utility di supporto
│   │   ├── Random.sml       # Generazione pseudo-casuale per non-determinismo
│   │   ├── Fresh.sml        # Generazione nomi freschi per alpha-conversion
│   │   ├── ListOps.sml      # Operazioni avanzate su liste
│   │   └── Colors.sml       # Colorazione ANSI per output
│   │
│   ├── PrettyPrint/         # Formattazione output
│   │   ├── PrintExpr.sml    # Stampa espressioni e AST
│   │   ├── PrintStore.sml   # Stampa stato dello store
│   │   └── PrintType.sml    # Stampa tipi
│   │
│   ├── Semantics/           # Implementazione semantiche operazionali
│   │   ├── SmallStep.sml    # Semantica a piccoli passi (reduce function)
│   │   ├── BigStepCBV.sml   # Semantica a grandi passi call-by-value
│   │   ├── BigStepCBN.sml   # Semantica a grandi passi call-by-name
│   │   ├── Store.sml        # Gestione memoria mutabile (lookup, update)
│   │   ├── Substitution.sml # Sostituzione variabili con alpha-conversion
│   │   └── ValueCast.sml    # Controlli runtime per downcast espliciti
│   │
│   ├── TypeSystem/          # Sistema di tipi e sottotipaggio
│   │   ├── Subtyping.sml    # Relazione di sottotipaggio (width/depth, varianza)
│   │   └── TypeChecker.sml  # Inferenza tipi e controllo consistenza
│   │
│   ├── Evaluation/          # Coordinamento esecuzione
│   │   ├── Evaluator.sml    # Loop principale con stampa trace
│   │   └── Comparison.sml   # Confronto tra semantiche (small/big, CBV/CBN)
│   │
│   └── Tests/               # Suite di test
│       ├── BasicTests.sml       # Test operazioni base e state
│       ├── ConcurrencyTests.sml # Test concorrenza (Parallel, Choice, Await)
│       ├── ExampleTests.sml     # Esempi completi di programmi
│       ├── OperatorsTests.sml   # Test operatori aritmetici e logici
│       ├── RecursionTests.sml   # Test ricorsione e punti fissi
│       └── SubtypingTests.sml   # Test sottotipaggio e cast
│
├── README.pdf               # Versione PDF di questa documentazione                 
└── README.md                # Questa documentazione
```

### File principali e loro ruolo

#### `Main.sml`

Punto di ingresso che:

- Carica `Interactive.sml`
- Termina l'esecuzione

Usato per eseguire l'interprete come un programma compilato.

#### `Interactive.sml`

Orchestratore principale che:

- Carica i moduli in ordine di dipendenza (bottom-up)
- Inizializza il sistema di test
- Esegue tutti i test stampando risultati formattati
- Gestisce eccezioni globali

**Comando di esecuzione:**

```bash
mosml -quietdec Main.sml
```

#### `src/Core/Syntax.sml`

Definisce il **cuore del linguaggio**: l'AST completo con tutti i costrutti supportati. Ogni variante del datatype `expr` rappresenta una forma sintattica.

**Costrutti principali:**

- Valori base: `Integer`, `Boolean`
- Variabili: `Var`
- Operatori: `Plus`, `Minus`, `Times`, `Geq`
- Controllo flusso: `If`, `While`, `Seq`, `Skip`
- State: `Assign`, `Deref`
- Funzioni: `Let`, `LetCBN`, `Fn`, `App`, `AppCBN`
- Record: `Record`, `Proj`, `Cast`
- Concorrenza: `Parallel`, `Choice`, `Await`

#### `src/Semantics/SmallStep.sml`

Implementa la **semantica operazionale strutturale** con la funzione:

```sml
reduce : expr * store -> (expr * store) option
```

Applica una singola regola di riduzione per volta, permettendo di osservare ogni transizione `<e, σ> --> <e', σ'>`.

#### `src/TypeSystem/TypeChecker.sml`

Implementa **inferenza di tipi** con la funzione:

```sml
infertype' : expr * store -> typ
```

Analizza staticamente il tipo di ogni espressione, verificando consistenza con le regole di sottotipaggio.

#### `src/Evaluation/Evaluator.sml`

Fornisce funzioni di alto livello per **eseguire programmi**:

- `printreduce`: esegue small-step con stampa trace completa
- `evaluate`: esegue big-step senza stampa
- Gestisce limiti di passi per evitare loop infiniti in trace

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Istruzioni per l'Esecuzione

### Prerequisiti

**Moscow ML (MOSML)** deve essere installato sul sistema.

**Installazione su macOS:**

```bash
brew install mosml
```

**Installazione su Linux (Debian/Ubuntu):**

```bash
apt-get install mosml
```

**Verifica installazione:**

```bash
mosml
```

### Esecuzione completa

Per eseguire l'interprete con tutti i test:

```bash
cd sml-full-interpreter
mosml -quietdec Main.sml
```

**Flag spiegati:**

- `-quietdec`: sopprime i messaggi di caricamento dei moduli (output più pulito)

**Output atteso:**

- Banner introduttivo con titolo progetto
- Esempi di programmi con trace complete
- Test base (aritmetica, state, controllo flusso)
- Test concorrenza (Parallel, Choice, Await)
- Test sottotipaggio (record, funzioni, cast)
- Confronti tra semantiche (small-step vs big-step, CBV vs CBN)
- Banner finale di successo

### Esecuzione interattiva

Per sperimentare con l'interprete in modalità REPL:

```bash
mosml
```

Poi all'interno del REPL:

```sml
(* Carica tutti i moduli *)
- use "Interactive.sml";

(* Definisci un programma *)
- val prog = Op(Integer 5, Plus, Integer 3);
- val store = [];

(* Esegui *)
- printreduce(prog, store);
    < (5 + 3) , { }> 
--> < 8 , { }>
-/-> (un valore)
```

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Diagrammi di Sequenza Avanzati

### Diagramma: Gestione di un Cast con Sottotipaggio

Questo diagramma mostra l'interazione tra TypeChecker, SmallStep e ValueCast durante un downcast esplicito.

```mermaid
sequenceDiagram
    participant User as Utente
    participant TC as TypeChecker
    participant SS as SmallStep
    participant VC as ValueCast
    participant ST as Subtyping
    participant Output as Output

    User->>TC: infertype'(Cast(T_target, e), store)
    TC->>TC: infertype'(e, store) → T_source
    Note over TC: Il cast è sempre permesso staticamente<br/>Controlli runtime posticipati
    TC-->>User: T_target (tipo del cast)
    
    User->>SS: reduce(Cast(T_target, e), store)
    
    alt e non è valore
        SS->>SS: reduce(e, store)
        SS-->>User: SOME(Cast(T_target, e'), store')
    else e è valore
        SS->>VC: cast_value(e, T_target)
        
        alt e è Record
            VC->>VC: Verifica campi richiesti
            loop Per ogni campo target
                VC->>VC: Cerca campo in valore sorgente
                alt Campo trovato
                    VC->>ST: subtype(T_campo_src, T_campo_target)
                    alt Sottotipaggio OK
                        ST-->>VC: true
                        VC->>VC: Cast ricorsivo campo
                    else Sottotipaggio fallito
                        ST-->>VC: false
                        VC-->>SS: raise Fail "tipo campo incompatibile"
                        SS-->>User: Errore runtime
                    end
                else Campo mancante
                    VC-->>SS: raise Fail "campo mancante"
                    SS-->>User: Errore runtime
                end
            end
            VC-->>SS: Record con campi target
            SS-->>User: SOME(Record_casted, store)
            
        else e è Funzione
            VC->>ST: subtype(T_param_target, T_param_source)
            Note over VC,ST: Controvarianza parametri:<br/>target deve accettare argomenti<br/>PIÙ GENERALI della source
            
            alt Controvarianza OK
                ST-->>VC: true
                VC-->>SS: Funzione (controlli result posticipati)
                SS-->>User: SOME(Fn_casted, store)
            else Controvarianza fallita
                ST-->>VC: false
                VC-->>SS: raise Fail "parametro incompatibile"
                SS-->>User: Errore runtime
            end
        end
    end
    
    User->>Output: Stampa risultato o errore
```

**Spiegazione del flusso:**

1. **Type checking statico**: il TypeChecker permette sempre il cast, spostando i controlli al runtime
2. **Riduzione del valore**: se l'espressione non è un valore, viene ridotta ulteriormente
3. **Cast runtime per record**:
   - Verifica che tutti i campi richiesti dal tipo target esistano nel valore sorgente
   - Per ogni campo, verifica ricorsivamente il sottotipaggio
   - Se un campo manca o ha tipo incompatibile → errore runtime
4. **Cast runtime per funzioni**:
   - Verifica **controvarianza** sui parametri: `T_param_target <: T_param_source`
   - Questo assicura che la funzione possa accettare argomenti più generali
5. **Output**: risultato del cast (successo) o errore dettagliato

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Diagramma: Esecuzione Parallela con Race Condition

Questo diagramma mostra come `Parallel` gestisce l'interleaving non deterministico.

```mermaid
sequenceDiagram
    participant Eval as Evaluator
    participant SS as SmallStep
    participant Rand as Random
    participant Store as Store
    participant Output as Output

    Note over Eval,Output: Programma: x := (!x + 1) || x := (!x + 1)<br/>Store iniziale: { x = 8 }

    Eval->>SS: reduce(Parallel(e1, e2), store)
    SS->>SS: Verifica is_value(e1), is_value(e2)
    Note over SS: Entrambi non valori → scegli casualmente
    
    SS->>Rand: rand()
    Rand-->>SS: true (scegli sinistro)
    
    SS->>SS: reduce(e1 = x := (!x + 1), store)
    SS->>SS: reduce(!x, store)
    SS->>Store: lookup(store, "x")
    Store-->>SS: 8
    SS->>SS: reduce(x := (8 + 1), store)
    SS-->>Eval: SOME(Parallel(x := 9, e2), store)
    
    Eval->>Output: Stampa passo
    Output-->>Eval: < Parallel(x := 9, x := (!x + 1)) , { x = 8 }>
    
    Eval->>SS: reduce(Parallel(x := 9, x := (!x + 1)), store)
    SS->>Rand: rand()
    Rand-->>SS: false (scegli destro)
    
    SS->>SS: reduce(e2 = x := (!x + 1), store)
    SS->>Store: lookup(store, "x")
    Note over SS,Store: ATTENZIONE: store ancora non modificato!<br/>Legge il VECCHIO valore
    Store-->>SS: 8
    SS->>SS: reduce(x := (8 + 1), store)
    SS-->>Eval: SOME(Parallel(x := 9, x := 9), store)
    
    Eval->>Output: Stampa passo
    Output-->>Eval: < Parallel(x := 9, x := 9) , { x = 8 }>
    
    Eval->>SS: reduce(Parallel(x := 9, x := 9), store)
    SS->>Rand: rand()
    Rand-->>SS: true (scegli sinistro)
    
    SS->>Store: update(store, "x", 9)
    Store-->>SS: store' = { x = 9 }
    SS-->>Eval: SOME(Parallel(Skip, x := 9), store')
    
    Eval->>Output: Stampa passo
    Output-->>Eval: < Parallel(Skip, x := 9) , { x = 9 }>
    
    Eval->>SS: reduce(Parallel(Skip, x := 9), store')
    SS->>SS: Solo destro riducibile
    SS->>Store: update(store', "x", 9)
    Note over Store: SOVRASCRIVE con stesso valore!<br/>Incremento perso
    Store-->>SS: store'' = { x = 9 }
    SS-->>Eval: SOME(Parallel(Skip, Skip), store'')
    
    Eval->>SS: reduce(Parallel(Skip, Skip), store'')
    Note over SS: Entrambi valori → Parallel(v1, v2) → Skip
    SS-->>Eval: SOME(Skip, store'')
    
    Eval->>Output: Risultato finale
    Output-->>Eval: < Skip , { x = 9 }>
    Note over Eval,Output: Race condition: risultato 9 invece di 10!<br/>Un incremento è andato perso
```

**Analisi della race condition:**

1. **Lettura concorrente**: entrambi i rami leggono `x = 8` **prima** che uno dei due scriva
2. **Calcolo indipendente**: entrambi calcolano `8 + 1 = 9`
3. **Scrittura sequenzializzata**: anche se i calcoli sono paralleli, le scritture sullo store sono **sequenziali**
4. **Sovrascrittura**: il secondo ramo sovrascrive con lo stesso valore calcolato in base al vecchio stato
5. **Risultato errato**: invece di `8 + 1 + 1 = 10`, otteniamo `9`

Questo comportamento dimostra perché la **sincronizzazione** (con `Await`) è necessaria per accessi concorrenti a stato condiviso.

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Approfondimenti Teorici

### Semantica operazionale strutturale (SOS)

L'interprete implementa fedelmente le regole SOS, dove ogni regola ha la forma:

```
Premesse
────────── (NomeRegola)
Conclusione
```

**Esempio: regola per Plus**

```
<e1, σ> --> <e1', σ'>
─────────────────────────── (Plus-Left)
<e1 + e2, σ> --> <e1' + e2, σ'>

<e2, σ> --> <e2', σ'>
─────────────────────────── (Plus-Right, se e1 è valore)
<v1 + e2, σ> --> <v1 + e2', σ'>

n3 = n1 + n2
───────────────────── (Plus-Value)
<n1 + n2, σ> --> <n3, σ>
```

Nel codice:

```sml
| reduce (Plus(e1, e2), s) =
    if Values.is_value e1 andalso Values.is_value e2 then
        (* Plus-Value *)
        let val Integer n1 = e1
            val Integer n2 = e2
        in SOME(Integer(n1 + n2), s)
        end
    else if Values.is_value e1 then
        (* Plus-Right *)
        case reduce(e2, s) of
            SOME(e2', s') => SOME(Plus(e1, e2'), s')
          | NONE => NONE
    else
        (* Plus-Left *)
        case reduce(e1, s) of
            SOME(e1', s') => SOME(Plus(e1', e2), s')
          | NONE => NONE
```

La corrispondenza uno-a-uno tra regole formali e codice rende l'interprete un **modello eseguibile** della semantica.

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Type safety e Progress/Preservation

Il sistema di tipi garantisce due proprietà fondamentali:

#### Progress

**Enunciato**: Se `⊢ e : T` e `e` non è un valore, allora esiste `e'` tale che `<e, σ> --> <e', σ'>`.

**Significato**: un programma ben tipato non si "blocca" (a meno di errori espliciti come divisione per zero).

**Nel codice**: se `infertype'(e, s)` non solleva eccezione, allora `reduce(e, s)` ritorna `SOME` oppure `e` è un valore.

#### Preservation

**Enunciato**: Se `⊢ e : T` e `<e, σ> --> <e', σ'>`, allora `⊢ e' : T`.

**Significato**: la riduzione **preserva i tipi** (subject reduction).

**Nel codice**: se un'espressione ha tipo `T` e viene ridotta, l'espressione risultante ha ancora tipo `T` (o un suo sottotipo).
