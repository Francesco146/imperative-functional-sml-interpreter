# Interprete SML per un Linguaggio Imperativo Funzionale

## Introduzione

Questo progetto implementa un **interprete completo per un linguaggio imperativo funzionale** ispirato a Standard ML, sviluppato in **Moscow ML (MOSML)**.

### Caratteristiche principali

- **Semantica operazionale a piccoli passi (small-step)** e **a grandi passi (big-step)**
- **Valutazione call-by-value (CBV)** e **call-by-name (CBN)**
- **Costrutti concorrenti**: esecuzione parallela (`||`), scelta non deterministica (`⊕`), sincronizzazione con `await`/`protect`
- **Sistema di tipi strutturale** con sottotipaggio per record e funzioni
- **Downcast espliciti** con controlli a runtime
- **Gestione dello stato mutabile** tramite store e riferimenti
- **Ricorsione con punti fissi** (fixpoint) sia in CBV che in CBN
- **Riferimenti generali (refT Extension)** con allocazione dinamica della memoria e tipi `ref T`

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Architettura del Sistema

### Visione d'insieme

L'interprete è organizzato secondo un'architettura **stratificata e modulare**. Un aspetto chiave è il **layer Operations**, che contiene componenti condivisi tra le diverse strategie di valutazione (SmallStep, BigStepCBV, BigStepCBN), garantendo comportamento consistente ed evitando duplicazione di codice.

```mermaid
graph TB
    Main[Main.sml<br/>Entry Point]
    
    Main --> Core[Core Layer<br/>Strutture Dati]
    Main --> Utils[Utils Layer<br/>Utility]
    Main --> Print[PrettyPrint Layer<br/>Output]
    Main --> Ops[Operations Layer<br/>Componenti Condivisi]
    Main --> Sem[Semantics Layer<br/>Riduzione]
    Main --> Type[TypeSystem Layer<br/>Tipi]
    Main --> Eval[Evaluation Layer<br/>Coordinamento]
    Main --> Test[Tests Layer<br/>Validazione]
    
    Sem -.usa.-> Ops
    Eval -.usa.-> Ops
    Sem -.usa.-> Core
    Type -.usa.-> Core
    Ops -.usa.-> Core
    
    style Ops stroke:#0066cc,stroke-width:3px
    style Main stroke:#cc0000,stroke-width:2px
```

### Descrizione dei Layer

#### 1. Core Layer (`src/Core/`)

Strutture dati fondamentali del linguaggio:

- **`Syntax.sml`**: AST con tutti i costrutti (if, while, fn, record, parallel, ecc.)
- **`Types.sml`**: sistema di tipi (IntType, BoolType, FunType, RecordType)
- **`Values.sml`**: predicato `is_value` per distinguere valori da espressioni riducibili

#### 2. Operations Layer (`src/Operations/`)

**Componenti condivisi** tra le strategie di valutazione:

- **`Operators.sml`**: operatori (Plus, Minus, Times, And, Or, Eq, LT, ecc.) come funzioni pure
- **`Records.sml`**: valutazione campi, ricerca e proiezione nei record
- **`Casts.sml`**: downcast runtime con controlli di tipo dinamici
- **`Fixpoint.sml`**: utilità per costrutti ricorsivi (Fix, FixV, Rec, RecV)
- **`SharedEvaluationCore.sml`**: logica indipendente dalla strategia (es. `await`)

**Beneficio:** Centralizza logica comune, evita duplicazioni e garantisce consistenza semantica.

#### 3. Semantics Layer (`src/Semantics/`)

Regole di riduzione operazionale:

- **`SmallStep.sml`**: semantica a piccoli passi
- **`BigStepCBV.sml`**: semantica a grandi passi call-by-value
- **`BigStepCBN.sml`**: semantica a grandi passi call-by-name
- **`Store.sml`**: gestione memoria mutabile
- **`Substitution.sml`**: sostituzione con alpha-conversion

#### 4. TypeSystem Layer (`src/TypeSystem/`)

Sistema di tipi con sottotipaggio:

- **`TypeChecker.sml`**: inferenza tipi
- **`Subtyping.sml`**: relazione `<:` (width/depth subtyping, varianza)

#### 5. Evaluation Layer (`src/Evaluation/`)

Coordinamento esecuzione:

- **`Evaluator.sml`**: loop principale con trace
- **`Comparison.sml`**: confronto tra semantiche

#### 6. Utils, PrettyPrint e Tests

- **Utils**: Random, Fresh, ListOps, Colors
- **PrettyPrint**: PrintExpr, PrintStore, PrintType
- **Tests**: suite complete di test

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

### Flusso di Esecuzione

```mermaid
sequenceDiagram
    participant User as Programma
    participant TC as TypeChecker
    participant Eval as Evaluator
    participant SS as SmallStep
    participant Ops as Operations
    participant Store as Store

    User->>TC: infertype'(expr, store)
    TC->>TC: Analisi tipi + sottotipaggio
    
    alt Tipo valido
        TC-->>Eval: tipo inferito
        
        loop Finché non è un valore
            Eval->>SS: reduce(expr, store)
            SS->>Ops: Usa operatori/records/casts condivisi
            Ops-->>SS: Risultato operazione
            SS->>Store: Leggi/Scrivi riferimenti
            Store-->>SS: Store aggiornato
            SS-->>Eval: (expr', store')
            Eval->>Eval: Stampa passo riduzione
        end
        
        Eval-->>User: Valore finale + store
    else Errore tipo
        TC-->>User: Messaggio errore
    end
```

**Punti chiave:**

1. **Type checking** prima dell'esecuzione
2. **Riduzione iterativa** passo-dopo-passo
3. **Operations layer** fornisce funzioni pure condivise
4. **Store** gestisce stato mutabile
5. **Trace completa** di ogni transizione

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Strutture Dati Principali

### Abstract Syntax Tree (AST)

```sml
datatype oper = Plus | Minus | Times | Div | Mod | Eq | NEQ | LT | LTEQ | GT | GTEQ | And | Or

datatype expr =
      Integer of int                           (* 5 *)
    | Boolean of bool                          (* true *)
    | Op of expr * oper * expr                 (* 5 + 3, a < b *)
    | Not of expr                              (* not e *)
    | If of expr * expr * expr                 (* if e1 then e2 else e3 *)
    | Assign of string * expr                  (* x := e *)
    | Deref of string                          (* !x *)
    | Skip                                     (* istruzione nulla *)
    | Seq of expr * expr                       (* e1; e2 *)
    | While of expr * expr                     (* while e1 do e2 *)
    | Choice of expr * expr                    (* e1 ⊕ e2 *)
    | Parallel of expr * expr                  (* e1 || e2 *)
    | Await of expr * expr                     (* await e1 protect e2 end *)
    | Record of (string * expr) list           (* { l1 = e1, ..., ln = en } *)
    | Proj of string * expr                    (* #label e *)
    | Cast of type_L1 * expr                   (* (T) e *)
    | Var of string                            (* x *)
    | Fn of string * type_L1 * expr            (* fn x : T => e *)
    | App of expr * expr                       (* e1 e2 (CBV) *)
    | AppCBN of expr * expr                    (* e1 e2 (CBN) *)
    | Let of string * type_L1 * expr * expr    (* let x : T = e1 in e2 *)
    | LetCBN of string * type_L1 * expr * expr (* letCBN x : T = e1 in e2 *)
    | Fix of expr                              (* fix e *)
    | FixV of expr                             (* fix_v e *)
    | Rec of string * expr                     (* rec f.B *)
    | RecV of string * expr                    (* rec_v f.B *)
    | Loc of string                            (* l (location) *)
    | Ref of expr                              (* ref e *)
    | DerefExpr of expr                        (* !e *)
    | AssignExpr of expr * expr                (* e1 := e2 *)
```

### Sistema di Tipi

```sml
datatype typ =
    IntType                                     (* int *)
  | BoolType                                    (* bool *)
  | UnitType                                    (* unit *)
  | FunType of typ * typ                        (* t1 -> t2 *)
  | RecordType of (string * typ) list           (* { l1 : t1, ..., ln : tn } *)
  | RefType of typ                              (* ref t *)
```

**Sottotipaggio:**

- **Width subtyping**: `{ a : int, b : bool, c : int } <: { a : int, b : bool }`
- **Depth subtyping**: Se `T1 <: T2` allora `{ a : T1 } <: { a : T2 }`
- **Varianza funzioni**: Se `S2 <: S1` e `T1 <: T2` allora `(S1 -> T1) <: (S2 -> T2)`

### Store (memoria mutabile)

```sml
(* Lo store mappa locazioni (stringhe) a valori del linguaggio.
    I valori possono essere interi, booleani, unit, record, chiusure, locazioni, ecc.
    Qui indichiamo informalmente il tipo `value` per chiarezza; la definizione
    concreta è fornita nel modulo `src/Core/Values.sml`.) *)

type value = (* Integer of int | Boolean of bool | Unit | Closure of ... | Record of (string * value) list | Loc of string | ... *)

type store = (string * value) list

(* Operazioni principali *)
- lookup : store -> string -> value option      (* restituisce NONE se la locazione non esiste *)
- update : store -> string -> value -> store    (* aggiorna il contenuto di una locazione esistente *)
- alloc  : store -> value -> (string * store)   (* alloca una nuova locazione fresca contenente il valore e restituisce la locazione e lo store aggiornato *)
```

### Riferimenti Generali (refT Extension)

L'interprete supporta **riferimenti generali** con allocazione dinamica:

**Costrutti:**

- `ref e`: alloca una nuova locazione contenente il valore di `e`
- `!e`: dereferenzia un riferimento (restituisce il valore contenuto)
- `e1 := e2`: assegna il valore di `e2` alla locazione `e1`
- `l`: locazione (valore)

**Tipi:**

- `ref T`: tipo riferimento a valori di tipo `T`

**Regole di tipaggio:**

```sml
Γ ⊢ e : T
─────────────────        (ref)
Γ ⊢ ref e : ref T

Γ ⊢ e1 : ref T    Γ ⊢ e2 : T
───────────────────────────────        (assign)
Γ ⊢ e1 := e2 : unit

Γ ⊢ e : ref T
──────────────        (deref)
Γ ⊢ !e : T
```

**Semantica operazionale:**

```sml
⟨ref v, s⟩ → ⟨l, s[l ↦ v]⟩    dove l ∉ dom(s)    (allocazione)
⟨!l, s⟩ → ⟨v, s⟩              dove s(l) = v      (dereferenziazione)
⟨l := v, s⟩ → ⟨skip, s[l ↦ v]⟩                   (assegnamento)
```

**Caratteristiche:**

- Allocazione dinamica di memoria a runtime
- Funzioni possono astrarre su riferimenti: `fn x : ref T => !x`
- Supporto per riferimenti annidati: `ref (ref 3)`
- Store mappa locazioni a valori arbitrari (non solo interi)

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Scelte Progettuali Chiave

### 1. Paradigma Interpretativo

**Tree-walking interpreter** con **semantica a piccoli passi**:

- Lavora direttamente sull'AST senza compilazione intermedia
- Una regola di riduzione per volta: `<e, σ> --> <e', σ'>`
- Permette di osservare ogni transizione
- Ideale per scopi didattici

### 2. Ordine di Valutazione

**Left-to-right deterministico** per operazioni binarie:

```sml
(* Plus valuta prima il sinistro, poi il destro *)
| reduce (Op(e1, Plus, e2), s) =
    if is_value e1 andalso is_value e2 then
        (* entrambi valori: esegui operazione *)
        SOME(apply_operator(Plus, e1, e2), s)
    else if is_value e1 then
        (* sinistro valore: riduci destro *)
        ...
    else
        (* riduci sinistro *)
        ...
```

### 3. Non-Determinismo Esplicito

**Choice** e **Parallel** introducono scelte probabilistiche:

```sml
(* Scelta casuale *)
| reduce (Choice(e1, e2), s) =
    if Random.rand() then SOME(e1, s) else SOME(e2, s)

(* Interleaving parallelo *)
| reduce (Parallel(e1, e2), s) =
    if can_reduce_both then
        if Random.rand() then reduce_left() else reduce_right()
    ...
```

Questo modella **race condition** realistiche.

### 4. Sottotipaggio Strutturale

Width e depth subtyping per record, varianza per funzioni:

```sml
{ a : int, b : int, c : bool } <: { a : int, b : int }  (width)
{ a : T1 } <: { a : T2 }  se T1 <: T2                   (depth)
(S1 -> T1) <: (S2 -> T2)  se S2 <: S1 e T1 <: T2        (varianza)
```

### 5. Downcast con Controlli Runtime

Cast espliciti verificati a runtime:

```sml
(* Esempio: cast da { a : int, b : int } a { a : int, b : int, c : bool } *)
Cast(RecordType [("a", IntType), ("b", IntType), ("c", BoolType)], 
     Record [("a", Integer 1), ("b", Integer 2)])
(* FALLISCE: campo 'c' mancante *)
```

### 6. Alpha-Conversion Automatica

Previene cattura di variabili durante sostituzione:

```sml
(* Sostituisci x con (y + 1) in (fn y => x + y) *)
(* Risultato: (fn y_1 => (y + 1) + y_1) *)
```

### 7. Separazione CBV/CBN

Costrutti distinti per osservare differenze comportamentali:

```sml
(* CBV: argomento valutato una volta *)
let x = (l := !l + 1; !l) in x + x
(* Risultato: 2 (se l = 0) *)

(* CBN: argomento valutato a ogni uso *)
letCBN x = (l := !l + 1; !l) in x + x
(* Risultato: 3 (se l = 0) *)
```

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Esempi di Esecuzione

### Esempio 1: Assegnamento e Dereferenziazione

```sml
val prog = Seq(Assign("l1", Integer 3), Deref "l1")
val store = [("l1", 1)]
```

**Trace:**

```sml
< l1 := 3; !l1 , { l1 = 1 }> 
--> < skip; !l1 , { l1 = 3 }>
--> < !l1 , { l1 = 3 }>
--> < 3 , { l1 = 3 }>
-/-> (valore finale)
```

### Esempio 2: Race Condition con Parallel

```sml
val prog = Parallel(
    Assign("l1", Op(Deref "l1", Plus, Integer 1)),
    Assign("l1", Op(Deref "l1", Plus, Integer 1))
)
val store = [("l1", 8)]
```

**Trace (una possibile):**

```sml
< l1 := (!l1 + 1) || l1 := (!l1 + 1) , { l1 = 8 }>
--> < l1 := (8 + 1) || l1 := (!l1 + 1) , { l1 = 8 }>    (* riduci sinistro *)
--> < l1 := (8 + 1) || l1 := (8 + 1) , { l1 = 8 }>      (* riduci destro *)
--> < l1 := 9 || l1 := 9 , { l1 = 8 }>
--> < skip || l1 := 9 , { l1 = 9 }>
--> < l1 := 9 , { l1 = 9 }>
--> < skip , { l1 = 9 }>
-/-> (valore finale)
```

**Risultato:** `l1 = 9` invece di 10! Un incremento è perso (race condition).

### Esempio 3: Mutex con Await

```sml
val prog = Seq(
    Assign("mutex", Integer 1),
    Parallel(
        Seq(Await(Op(Deref "mutex", GTEQ, Integer 1),
                  Assign("mutex", Integer 0)),
            Seq(Assign("x", Op(Deref "x", Plus, Integer 1)),
                Assign("mutex", Integer 1))),
        Seq(Await(Op(Deref "mutex", GTEQ, Integer 1),
                  Assign("mutex", Integer 0)),
            Seq(Assign("x", Op(Deref "x", Plus, Integer 2)),
                Assign("mutex", Integer 1)))
    ))
```

**Risultato:** `x = 3` (corretto). `Await` implementa **mutua esclusione**, serializzando gli accessi.

### Esempio 4: CBV vs CBN

```sml
(* CBV *)
val prog = Seq(
    Assign("a", Integer 0),
    App(Fn("x", IntType, Op(Var "x", Plus, Var "x")),
        Seq(Assign("a", Op(Deref "a", Plus, Integer 1)), Deref "a"))
)
(* Risultato: 2, { a = 1 } *)

(* CBN *)
val prog = Seq(
    Assign("a", Integer 0),
    AppCBN(Fn("x", IntType, Op(Var "x", Plus, Var "x")),
           Seq(Assign("a", Op(Deref "a", Plus, Integer 1)), Deref "a"))
)
(* Risultato: 3, { a = 2 } *)
```

**CBV**: argomento valutato una volta → `a` incrementato 1 volta  
**CBN**: argomento valutato a ogni uso (due `x` in `x + x`) → `a` incrementato 2 volte

### Esempio 5: Riferimenti Generali

```sml
(* Allocazione dinamica *)
val prog = Seq(
    Ref(Integer 5),
    Ref(Boolean true)
)
(* Crea due locazioni: { l1 = 5, l2 = true } *)

(* Funzioni su riferimenti *)
val incr = Fn("r", RefType IntType,
              AssignExpr(Var "r", 
                         Op(DerefExpr(Var "r"), Plus, Integer 1)))
val prog = Seq(
    Let("x", RefType IntType, Ref(Integer 0),
        Seq(App(incr, Var "x"),
            DerefExpr(Var "x")))
)
(* Risultato: 1 *)

(* Riferimenti annidati *)
val prog = Ref(Ref(Integer 42))
(* Tipo: ref (ref int) *)
```

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Ricorsione e Fixpoint

### Concetto

Un **punto fisso** di `f` è `p` tale che `f(p) = p`. Nei calcoli lambda, questo permette ricorsione: `fix M → M (fix M)`.

### Costrutti

**Call-by-name (CBN):**

```sml
Fix e   (* espande pigramente *)
Rec f.B (* zucchero sintattico *)
```

Regola: `fix e → e (fix e)`

**Call-by-value (CBV):**

```sml
FixV e   (* ritarda ricorsione con lambda *)
RecV f.B (* zucchero sintattico *)
```

Regola: `fix_v e → e (fn z => (fix_v e) z)`

### Esempio: Fattoriale (CBN)

```sml
val Fact = Fn("f", FunType(IntType, IntType),
              Fn("z", IntType,
                 If(Op(Var "z", Eq, Integer 0),
                    Integer 1,
                    Op(Var "z", Times, 
                       App(Var "f", Op(Var "z", Minus, Integer 1))))))
val fact = Fix Fact
```

```sml
fact 3 → (fn z => if z = 0 then 1 else z × fact(z − 1)) 3
       → 3 × fact 2
       → 3 × 2 × fact 1
       → 3 × 2 × 1 × fact 0
       → 3 × 2 × 1 × 1
       → 6
```

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Struttura del Progetto

```sml
sml-full-interpreter/
├── Main.sml                 # Entry point
├── Interactive.sml          # REPL interattivo
├── src/
│   ├── Core/                # Strutture dati fondamentali
│   │   └── ...
│   ├── Operations/          # Componenti condivisi
│   │   └── ...
│   ├── Semantics/           # Regole di riduzione
│   │   └── ...
│   ├── TypeSystem/          # Sistema di tipi
│   │   └── ...
│   ├── Evaluation/          # Coordinamento
│   │   └── ...
│   ├── Utils/               # Utility
│   │   └── ...
│   ├── PrettyPrint/         # Formattazione
│   │   └── ...
│   └── Tests/               # Suite di test
│       └── ...
└── README.md / README.pdf   # Questa documentazione
```

![divider](https://raw.githubusercontent.com/andreasbm/readme/master/assets/lines/aqua.png)

## Istruzioni per l'Esecuzione

### Prerequisiti

**Moscow ML (MOSML)** deve essere installato.

**macOS:**

```bash
brew install mosml
```

**Linux (Debian/Ubuntu):**

```bash
apt-get install mosml
```

### Esecuzione completa

```bash
cd sml-full-interpreter
mosml -quietdec Main.sml
```

### Esecuzione interattiva (REPL)

```bash
mosml
```

All'interno del REPL:

```sml
(* Carica moduli ed esegue i test *)
- use "Interactive.sml";

(* Definisci programma *)
- val prog = Op(Integer 5, Plus, Integer 3);
- val store = [];

(* Esegui *)
- printreduce(prog, store);
< (5 + 3) , { }> 
--> < 8 , { }>
-/-> (valore finale)
```
