/-
A model of Hew's cleanup-under-failure rules, checked by Lean 4.
Run `make prove-linear-cleanup`. `README.md` maps each rule to the spec and
lists what is not modelled.

Part 1 is one frame of one actor: linear values, vectors of them, tasks,
actor state, sends, faults. Part 2 composes actors: mailboxes, turns, stop,
crash and restart. Part 3 is the arithmetic of the cleanup reserve.
-/

namespace LinearCleanup

abbrev Var := Nat
abbrev Id := Nat
abbrev Actor := Nat

/-! ## Part 1: a frame -/

inductive Cmd where
  | skip
  | call                                  -- any operation that may trap
  | panic                                 -- never returns normally
  | seq (a b : Cmd)
  | choice (a b : Cmd)                    -- `if` / `match`
  | loop (c : Cmd)                        -- zero or more iterations
  | new (x : Var)                         -- create a linear value
  | consume (x : Var)                     -- a consuming call, `x.commit()`
  | abandon (x : Var)                     -- `abandon(x)`
  | handle (c : Cmd)                      -- a frame that settles a fault in `c`
  | fork (x : Var) (c : Cmd)              -- `fork f(x)`: a task that owns `x`
  | newVec (v : Var)                      -- `Vec.new()`
  | push (v x : Var)                      -- `v.push(x)`
  | pop (v x : Var) (some none : Cmd)     -- `if v.is_empty() { none } else { let x = v.pop(); some }`
  | drain (v x : Var) (body : Cmd)        -- `for x in v.into_iter() { body }`
  | abandonVec (v : Var)                  -- `abandon(v)`
  | send (b : Actor) (x : Var)            -- a send; if it fails the payload is abandoned
  | trySend (b : Actor) (x : Var) (ok fail : Cmd)  -- a `mailbox` send that hands `x` back when refused
  | stash (x : Var)                       -- move `x` into this actor's state
  | unstash (x : Var) (some none : Cmd)   -- take a value out of this actor's state

inductive Kind where
  | consumed | abandoned
  deriving DecidableEq

structure Event where
  kind : Kind
  id : Id

structure St where
  owned : List (Var × Id)         -- linear values the running frame holds
  colls : List (Var × List Id)    -- vectors the running frame holds
  stash : List (Actor × Id)       -- actor state, tagged by its actor
  mail : List (Actor × Id)        -- queued messages, tagged by their receiver
  alive : Actor → Bool
  next : Id                       -- the next fresh identity
  log : List Event                -- every finalization so far

inductive Out where
  | ok | fault

/-- Abandonment of each of `l`, in order. -/
def ab (l : List Id) : List Event := l.map fun i => ⟨.abandoned, i⟩

def flat : List (Var × List Id) → List Id
  | [] => []
  | (_, l) :: k => l ++ flat k

/-- The runtime's release of a faulted frame: every owner is abandoned, the
members of each vector included (aggregates release their members). -/
def relFrame (s : St) : List Event := ab (s.owned.map Prod.snd) ++ ab (flat s.colls)

inductive Step (me : Actor) : Cmd → St → Out → St → Prop where
  /-- A panic, cancellation or deadline may strike before any command. -/
  | interrupt (c s) : Step me c s .fault s
  | skip (s) : Step me .skip s .ok s
  | call (s) : Step me .call s .ok s
  | seqOk {a b s s₁ o s₂} : Step me a s .ok s₁ → Step me b s₁ o s₂ → Step me (.seq a b) s o s₂
  | seqFault {a b s s₁} : Step me a s .fault s₁ → Step me (.seq a b) s .fault s₁
  | choiceL {a b s o s'} : Step me a s o s' → Step me (.choice a b) s o s'
  | choiceR {a b s o s'} : Step me b s o s' → Step me (.choice a b) s o s'
  | loopDone (c s) : Step me (.loop c) s .ok s
  | loopStep {c s s₁ o s₂} :
      Step me c s .ok s₁ → Step me (.loop c) s₁ o s₂ → Step me (.loop c) s o s₂
  | loopFault {c s s₁} : Step me c s .fault s₁ → Step me (.loop c) s .fault s₁
  | new (x s) : x ∉ s.owned.map Prod.fst →
      Step me (.new x) s .ok { s with owned := (x, s.next) :: s.owned, next := s.next + 1 }
  | consume (x i l₁ l₂ s) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step me (.consume x) s .ok { s with owned := l₁ ++ l₂, log := ⟨.consumed, i⟩ :: s.log }
  /-- A consuming method that faults part-way still consumes its receiver: the
  value is not abandoned again. -/
  | consumeFault (x i l₁ l₂ s) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step me (.consume x) s .fault { s with owned := l₁ ++ l₂, log := ⟨.consumed, i⟩ :: s.log }
  | abandon (x i l₁ l₂ s) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step me (.abandon x) s .ok { s with owned := l₁ ++ l₂, log := ⟨.abandoned, i⟩ :: s.log }
  | handleOk {c s s₁} : Step me c { s with owned := [], colls := [] } .ok s₁ →
      Step me (.handle c) s .ok
        { s₁ with owned := s₁.owned ++ s.owned, colls := s₁.colls ++ s.colls }
  /-- A fault leaving the frame abandons everything the frame still holds. -/
  | handleFault {c s s₁} : Step me c { s with owned := [], colls := [] } .fault s₁ →
      Step me (.handle c) s .ok
        { s₁ with owned := s.owned, colls := s.colls, log := relFrame s₁ ++ s₁.log }
  | forkOk {c s s₁} (x i l₁ l₂) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step me c { s with owned := [(x, i)], colls := [] } .ok s₁ →
      Step me (.fork x c) s .ok
        { s₁ with owned := s₁.owned ++ (l₁ ++ l₂), colls := s₁.colls ++ s.colls }
  /-- A task that traps or is cancelled abandons what it holds. -/
  | forkFault {c s s₁} (x i l₁ l₂) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step me c { s with owned := [(x, i)], colls := [] } .fault s₁ →
      Step me (.fork x c) s .ok
        { s₁ with owned := l₁ ++ l₂, colls := s.colls, log := relFrame s₁ ++ s₁.log }
  | newVec (v s) : v ∉ s.colls.map Prod.fst →
      Step me (.newVec v) s .ok { s with colls := (v, []) :: s.colls }
  | push (v x i l₁ l₂ m k₁ k₂ s) : s.owned = l₁ ++ (x, i) :: l₂ →
      s.colls = k₁ ++ (v, m) :: k₂ →
      Step me (.push v x) s .ok { s with owned := l₁ ++ l₂, colls := k₁ ++ (v, m ++ [i]) :: k₂ }
  | popSome {a b s o s'} (v x i m k₁ k₂) : s.colls = k₁ ++ (v, m ++ [i]) :: k₂ →
      x ∉ s.owned.map Prod.fst →
      Step me a { s with owned := (x, i) :: s.owned, colls := k₁ ++ (v, m) :: k₂ } o s' →
      Step me (.pop v x a b) s o s'
  | popNone {a b s o s'} (v x k₁ k₂) : s.colls = k₁ ++ (v, []) :: k₂ →
      Step me b s o s' → Step me (.pop v x a b) s o s'
  /-- `into_iter` yields from the front; the cursor is settled when it reports
  its end. -/
  | drainDone (v x c k₁ k₂ s) : s.colls = k₁ ++ (v, []) :: k₂ →
      Step me (.drain v x c) s .ok { s with colls := k₁ ++ k₂ }
  | drainStep {c s s₁ o s₂} (v x i m k₁ k₂) : s.colls = k₁ ++ (v, i :: m) :: k₂ →
      x ∉ s.owned.map Prod.fst →
      Step me c { s with owned := (x, i) :: s.owned, colls := k₁ ++ (v, m) :: k₂ } .ok s₁ →
      Step me (.drain v x c) s₁ o s₂ → Step me (.drain v x c) s o s₂
  /-- A fault in the body leaves the rest of the vector to the frame's release. -/
  | drainFault {c s s₁} (v x i m k₁ k₂) : s.colls = k₁ ++ (v, i :: m) :: k₂ →
      x ∉ s.owned.map Prod.fst →
      Step me c { s with owned := (x, i) :: s.owned, colls := k₁ ++ (v, m) :: k₂ } .fault s₁ →
      Step me (.drain v x c) s .fault s₁
  | abandonVec (v m k₁ k₂ s) : s.colls = k₁ ++ (v, m) :: k₂ →
      Step me (.abandonVec v) s .ok { s with colls := k₁ ++ k₂, log := ab m ++ s.log }
  | sendOk (b x i l₁ l₂ s) : s.owned = l₁ ++ (x, i) :: l₂ → s.alive b = true →
      Step me (.send b x) s .ok { s with owned := l₁ ++ l₂, mail := s.mail ++ [(b, i)] }
  /-- A message to a stopped actor, or one an interceptor refuses, abandons
  its payload. -/
  | sendLost (b x i l₁ l₂ s) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step me (.send b x) s .ok { s with owned := l₁ ++ l₂, log := ⟨.abandoned, i⟩ :: s.log }
  | trySendOk {a c s o s'} (b x i l₁ l₂) : s.owned = l₁ ++ (x, i) :: l₂ → s.alive b = true →
      Step me a { s with owned := l₁ ++ l₂, mail := s.mail ++ [(b, i)] } o s' →
      Step me (.trySend b x a c) s o s'
  /-- A refused `mailbox` send hands the payload back. The language returns it
  sealed, to retry or abandon; here it is an ordinary value again, which admits
  more programs than the language does. -/
  | trySendFail {a c s o s'} (b x) : Step me c s o s' → Step me (.trySend b x a c) s o s'
  | stash (x i l₁ l₂ s) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step me (.stash x) s .ok { s with owned := l₁ ++ l₂, stash := (me, i) :: s.stash }
  | unstashSome {a b s o s'} (x i t₁ t₂) : s.stash = t₁ ++ (me, i) :: t₂ →
      x ∉ s.owned.map Prod.fst →
      Step me a { s with owned := (x, i) :: s.owned, stash := t₁ ++ t₂ } o s' →
      Step me (.unstash x a b) s o s'
  | unstashNone {a b s o s'} (x) : Step me b s o s' → Step me (.unstash x a b) s o s'

/-! ### Counting -/

/-- How many times identity `i` has been finalized. -/
def fin (lg : List Event) (i : Id) : Nat := (lg.map Event.id).count i

def cnt {α : Type} (l : List (α × Id)) (i : Id) : Nat := (l.map Prod.snd).count i

def ccnt (k : List (Var × List Id)) (i : Id) : Nat := (flat k).count i

/-- How many places hold identity `i`: a frame, a vector, actor state, a
mailbox. -/
def held (s : St) (i : Id) : Nat := cnt s.owned i + ccnt s.colls i + cnt s.stash i + cnt s.mail i

/-- Every identity issued so far is held in one place or finalized once, never
both and never twice; no other identity appears. `h` counts what enclosing
frames hold. -/
def Inv (s : St) (h : Id → Nat) : Prop :=
  ∀ i, fin s.log i + held s i + h i = if i < s.next then 1 else 0

@[simp] theorem fin_nil (i : Id) : fin [] i = 0 := rfl
@[simp] theorem fin_cons (k : Kind) (j : Id) (lg : List Event) (i : Id) :
    fin (⟨k, j⟩ :: lg) i = fin lg i + if j = i then 1 else 0 := by
  simp [fin, List.count_cons]
@[simp] theorem fin_ab (l : List Id) (i : Id) : fin (ab l) i = l.count i := by
  simp [fin, ab, Function.comp_def]
@[simp] theorem fin_append (a b : List Event) (i : Id) : fin (a ++ b) i = fin a i + fin b i := by
  simp [fin, List.count_append]
@[simp] theorem cnt_nil {α : Type} (i : Id) : cnt ([] : List (α × Id)) i = 0 := rfl
@[simp] theorem cnt_cons {α : Type} (a : α) (j : Id) (l : List (α × Id)) (i : Id) :
    cnt ((a, j) :: l) i = cnt l i + if j = i then 1 else 0 := by
  simp [cnt, List.count_cons]
@[simp] theorem cnt_append {α : Type} (a b : List (α × Id)) (i : Id) :
    cnt (a ++ b) i = cnt a i + cnt b i := by
  simp [cnt, List.count_append]
@[simp] theorem ccnt_nil (i : Id) : ccnt [] i = 0 := rfl
@[simp] theorem ccnt_cons (v : Var) (l : List Id) (k : List (Var × List Id)) (i : Id) :
    ccnt ((v, l) :: k) i = l.count i + ccnt k i := by
  simp [ccnt, flat, List.count_append]
@[simp] theorem ccnt_append (a b : List (Var × List Id)) (i : Id) :
    ccnt (a ++ b) i = ccnt a i + ccnt b i := by
  induction a with
  | nil => simp
  | cons p a ih => obtain ⟨v, l⟩ := p; simp [ih]; omega
@[simp] theorem count_cons' (j : Id) (l : List Id) (i : Id) :
    (j :: l).count i = l.count i + if j = i then 1 else 0 := by
  simp [List.count_cons]

@[simp] theorem fin_relFrame (s : St) (i : Id) :
    fin (relFrame s) i = cnt s.owned i + ccnt s.colls i := by
  simp [relFrame, cnt, ccnt]

/-- Exactly-once holds at every step of every execution, checked or not. -/
theorem step_inv {me c s o s'} (hstep : Step me c s o s') : ∀ h, Inv s h → Inv s' h := by
  induction hstep with
  | interrupt => intro h hI; exact hI
  | skip => intro h hI; exact hI
  | call => intro h hI; exact hI
  | loopDone => intro h hI; exact hI
  | seqOk _ _ ih₁ ih₂ => intro h hI; exact ih₂ h (ih₁ h hI)
  | seqFault _ ih => intro h hI; exact ih h hI
  | choiceL _ ih => intro h hI; exact ih h hI
  | choiceR _ ih => intro h hI; exact ih h hI
  | loopStep _ _ ih₁ ih₂ => intro h hI; exact ih₂ h (ih₁ h hI)
  | loopFault _ ih => intro h hI; exact ih h hI
  | new x s _ =>
    intro h hI i
    have e := hI i
    simp only [held, cnt_cons] at e ⊢
    by_cases hi : s.next = i
    · subst hi; simp at e ⊢; omega
    · simp only [hi, ↓reduceIte] at ⊢
      by_cases h1 : i < s.next
      · have h2 : i < s.next + 1 := Nat.lt_succ_of_lt h1
        simp only [h1, h2, ↓reduceIte] at e ⊢; omega
      · have h2 : ¬ i < s.next + 1 := fun h' =>
          (Nat.lt_succ_iff_lt_or_eq.mp h').elim h1 (fun e => hi e.symm)
        simp only [h1, h2, ↓reduceIte] at e ⊢; omega
  | consume x i l₁ l₂ s hs =>
    intro h hI j; have e := hI j; simp [held, hs] at e ⊢; omega
  | consumeFault x i l₁ l₂ s hs =>
    intro h hI j; have e := hI j; simp [held, hs] at e ⊢; omega
  | abandon x i l₁ l₂ s hs =>
    intro h hI j; have e := hI j; simp [held, hs] at e ⊢; omega
  | @handleOk c s s₁ _ ih =>
    intro h hI j
    have e := ih (fun j => cnt s.owned j + ccnt s.colls j + h j)
      (by intro j; have e := hI j; simp [held] at e ⊢; omega) j
    simp [held] at e ⊢; omega
  | @handleFault c s s₁ _ ih =>
    intro h hI j
    have e := ih (fun j => cnt s.owned j + ccnt s.colls j + h j)
      (by intro j; have e := hI j; simp [held] at e ⊢; omega) j
    simp [held, fin_relFrame] at e ⊢; omega
  | @forkOk c s s₁ x i l₁ l₂ hs _ ih =>
    intro h hI j
    have e := ih (fun j => cnt (l₁ ++ l₂) j + ccnt s.colls j + h j)
      (by intro j; have e := hI j; simp [held, hs] at e ⊢; omega) j
    simp [held] at e ⊢; omega
  | @forkFault c s s₁ x i l₁ l₂ hs _ ih =>
    intro h hI j
    have e := ih (fun j => cnt (l₁ ++ l₂) j + ccnt s.colls j + h j)
      (by intro j; have e := hI j; simp [held, hs] at e ⊢; omega) j
    simp [held, fin_relFrame] at e ⊢; omega
  | newVec v s _ => intro h hI j; have e := hI j; simp [held] at e ⊢; omega
  | push v x i l₁ l₂ m k₁ k₂ s hs hk =>
    intro h hI j; have e := hI j; simp [held, hs, hk] at e ⊢; omega
  | popSome v x i m k₁ k₂ hk _ _ ih =>
    intro h hI
    exact ih h (by intro j; have e := hI j; simp [held, hk] at e ⊢; omega)
  | popNone v x k₁ k₂ _ _ ih => intro h hI; exact ih h hI
  | drainDone v x c k₁ k₂ s hk =>
    intro h hI j; have e := hI j; simp [held, hk] at e ⊢; omega
  | drainStep v x i m k₁ k₂ hk _ _ _ ih₁ ih₂ =>
    intro h hI
    exact ih₂ h (ih₁ h (by intro j; have e := hI j; simp [held, hk] at e ⊢; omega))
  | drainFault v x i m k₁ k₂ hk _ _ ih =>
    intro h hI
    exact ih h (by intro j; have e := hI j; simp [held, hk] at e ⊢; omega)
  | abandonVec v m k₁ k₂ s hk =>
    intro h hI j; have e := hI j; simp [held, hk] at e ⊢; omega
  | sendOk b x i l₁ l₂ s hs _ =>
    intro h hI j; have e := hI j; simp [held, hs] at e ⊢; omega
  | sendLost b x i l₁ l₂ s hs =>
    intro h hI j; have e := hI j; simp [held, hs] at e ⊢; omega
  | trySendOk b x i l₁ l₂ hs _ _ ih =>
    intro h hI
    exact ih h (by intro j; have e := hI j; simp [held, hs] at e ⊢; omega)
  | trySendFail b x _ ih => intro h hI; exact ih h hI
  | stash x i l₁ l₂ s hs =>
    intro h hI j; have e := hI j; simp [held, hs] at e ⊢; omega
  | unstashSome x i t₁ t₂ ht _ _ ih =>
    intro h hI
    exact ih h (by intro j; have e := hI j; simp [held, ht] at e ⊢; omega)
  | unstashNone x _ ih => intro h hI; exact ih h hI

/-! ### The linear check -/

/-- `Typed Γ Κ c Δ Κ'`: started holding exactly the values `Γ` and vectors
`Κ`, a normal exit of `c` holds exactly `Δ` and `Κ'`. A vector of linear
values is itself linear: the only ways to be rid of one are to drain it to its
end or to abandon it. There is no `clear`, element assignment or early exit
from `drain`: the check refuses them (`E_OWN_ELEMENT_RELEASE`, `E_MUST_CONSUME`). -/
inductive Typed : List Var → List Var → Cmd → List Var → List Var → Prop where
  | skip (Γ Κ) : Typed Γ Κ .skip Γ Κ
  | call (Γ Κ) : Typed Γ Κ .call Γ Κ
  | panic (Γ Κ Δ Κ') : Typed Γ Κ .panic Δ Κ'
  | seq {Γ Κ Δ Λ Θ Μ a b} : Typed Γ Κ a Δ Λ → Typed Δ Λ b Θ Μ → Typed Γ Κ (.seq a b) Θ Μ
  | choice {Γ Κ Δ Λ a b} : Typed Γ Κ a Δ Λ → Typed Γ Κ b Δ Λ → Typed Γ Κ (.choice a b) Δ Λ
  | loop {Γ Κ c} : Typed Γ Κ c Γ Κ → Typed Γ Κ (.loop c) Γ Κ
  | new {Γ Κ x} : x ∉ Γ → Typed Γ Κ (.new x) (x :: Γ) Κ
  | consume {Γ Κ x} : x ∈ Γ → Typed Γ Κ (.consume x) (Γ.erase x) Κ
  | abandon {Γ Κ x} : x ∈ Γ → Typed Γ Κ (.abandon x) (Γ.erase x) Κ
  | handle {Γ Κ c} : Typed [] [] c [] [] → Typed Γ Κ (.handle c) Γ Κ
  | fork {Γ Κ x c} : x ∈ Γ → Typed [x] [] c [] [] → Typed Γ Κ (.fork x c) (Γ.erase x) Κ
  | newVec {Γ Κ v} : v ∉ Κ → Typed Γ Κ (.newVec v) Γ (v :: Κ)
  | push {Γ Κ v x} : x ∈ Γ → v ∈ Κ → Typed Γ Κ (.push v x) (Γ.erase x) Κ
  | pop {Γ Κ Δ Λ v x a b} : v ∈ Κ → x ∉ Γ →
      Typed (x :: Γ) Κ a Δ Λ → Typed Γ Κ b Δ Λ → Typed Γ Κ (.pop v x a b) Δ Λ
  | drain {Γ Κ v x c} : v ∈ Κ → x ∉ Γ →
      Typed (x :: Γ) Κ c Γ Κ → Typed Γ Κ (.drain v x c) Γ (Κ.erase v)
  | abandonVec {Γ Κ v} : v ∈ Κ → Typed Γ Κ (.abandonVec v) Γ (Κ.erase v)
  | send {Γ Κ b x} : x ∈ Γ → Typed Γ Κ (.send b x) (Γ.erase x) Κ
  | trySend {Γ Κ Δ Λ b x a c} : x ∈ Γ →
      Typed (Γ.erase x) Κ a Δ Λ → Typed Γ Κ c Δ Λ → Typed Γ Κ (.trySend b x a c) Δ Λ
  | stash {Γ Κ x} : x ∈ Γ → Typed Γ Κ (.stash x) (Γ.erase x) Κ
  | unstash {Γ Κ Δ Λ x a b} : x ∉ Γ →
      Typed (x :: Γ) Κ a Δ Λ → Typed Γ Κ b Δ Λ → Typed Γ Κ (.unstash x a b) Δ Λ

theorem map_fst_remove {β : Type} {x : Var} {b : β} {l₁ l₂ : List (Var × β)}
    (hn : ((l₁ ++ (x, b) :: l₂).map Prod.fst).Nodup) :
    (l₁ ++ l₂).map Prod.fst = ((l₁ ++ (x, b) :: l₂).map Prod.fst).erase x := by
  induction l₁ with
  | nil => simp
  | cons p l ih =>
    simp only [List.cons_append, List.map_cons, List.nodup_cons] at hn
    have hne : p.1 ≠ x := by
      intro e
      exact hn.1 (by simp [e])
    simp [List.erase_cons, hne, ih hn.2]

theorem rem_ok {β : Type} {l l₁ l₂ : List (Var × β)} {x : Var} {b : β} {Γ : List Var}
    (hs : l = l₁ ++ (x, b) :: l₂) (hg : l.map Prod.fst = Γ) (hn : Γ.Nodup) :
    (l₁ ++ l₂).map Prod.fst = Γ.erase x ∧ (Γ.erase x).Nodup := by
  subst hg; subst hs
  exact ⟨map_fst_remove hn, hn.erase x⟩

theorem upd_ok {β : Type} {l k₁ k₂ : List (Var × β)} {v : Var} {m m' : β} {Κ : List Var}
    (hk : l = k₁ ++ (v, m) :: k₂) (hg : l.map Prod.fst = Κ) :
    (k₁ ++ (v, m') :: k₂).map Prod.fst = Κ := by
  subst hg; subst hk; simp

theorem map_nil {β : Type} {l : List (Var × β)} (h : l.map Prod.fst = []) : l = [] := by
  simpa using h

/-- On a normal exit the frame holds exactly what the check computed. -/
theorem sound {me c s o s'} (hstep : Step me c s o s') :
    ∀ Γ Κ Δ Λ, Typed Γ Κ c Δ Λ → o = .ok →
      s.owned.map Prod.fst = Γ → s.colls.map Prod.fst = Κ → Γ.Nodup → Κ.Nodup →
      s'.owned.map Prod.fst = Δ ∧ s'.colls.map Prod.fst = Λ ∧ Δ.Nodup ∧ Λ.Nodup := by
  induction hstep with
  | interrupt => intro Γ Κ Δ Λ _ ho; cases ho
  | seqFault _ _ => intro Γ Κ Δ Λ _ ho; cases ho
  | loopFault _ _ => intro Γ Κ Δ Λ _ ho; cases ho
  | consumeFault => intro Γ Κ Δ Λ _ ho; cases ho
  | drainFault => intro Γ Κ Δ Λ _ ho; cases ho
  | skip => intro Γ Κ Δ Λ ht _ hg hk hn hm; cases ht; exact ⟨hg, hk, hn, hm⟩
  | call => intro Γ Κ Δ Λ ht _ hg hk hn hm; cases ht; exact ⟨hg, hk, hn, hm⟩
  | loopDone => intro Γ Κ Δ Λ ht _ hg hk hn hm; cases ht; exact ⟨hg, hk, hn, hm⟩
  | seqOk _ _ ih₁ ih₂ =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | seq ha hb =>
      obtain ⟨a1, a2, a3, a4⟩ := ih₁ _ _ _ _ ha rfl hg hk hn hm
      exact ih₂ _ _ _ _ hb ho a1 a2 a3 a4
  | choiceL _ ih =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | choice ha hb => exact ih _ _ _ _ ha ho hg hk hn hm
  | choiceR _ ih =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | choice ha hb => exact ih _ _ _ _ hb ho hg hk hn hm
  | loopStep _ _ ih₁ ih₂ =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | loop hc =>
      obtain ⟨a1, a2, a3, a4⟩ := ih₁ _ _ _ _ hc rfl hg hk hn hm
      exact ih₂ _ _ _ _ (.loop hc) ho a1 a2 a3 a4
  | new x s _ =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht with
    | new hx => exact ⟨by simp [hg], hk, List.nodup_cons.mpr ⟨hx, hn⟩, hm⟩
  | consume x i l₁ l₂ s hs =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht
    obtain ⟨a1, a2⟩ := rem_ok hs hg hn
    exact ⟨a1, hk, a2, hm⟩
  | abandon x i l₁ l₂ s hs =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht
    obtain ⟨a1, a2⟩ := rem_ok hs hg hn
    exact ⟨a1, hk, a2, hm⟩
  | @handleOk c s s₁ _ ih =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht with
    | handle hc =>
      obtain ⟨a1, a2, _, _⟩ := ih _ _ _ _ hc rfl rfl rfl List.nodup_nil List.nodup_nil
      simp [map_nil a1, map_nil a2, hg, hk, hn, hm]
  | handleFault _ _ =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht
    exact ⟨hg, hk, hn, hm⟩
  | @forkOk c s s₁ x i l₁ l₂ hs _ ih =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht with
    | fork hx hc =>
      obtain ⟨a1, a2, _, _⟩ := ih _ _ _ _ hc rfl rfl rfl (by simp) List.nodup_nil
      obtain ⟨b1, b2⟩ := rem_ok hs hg hn
      simp [map_nil a1, map_nil a2, b1, b2, hk, hm]
  | forkFault x i l₁ l₂ hs _ _ =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht
    obtain ⟨b1, b2⟩ := rem_ok hs hg hn
    exact ⟨b1, hk, b2, hm⟩
  | newVec v s _ =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht with
    | newVec hv => exact ⟨hg, by simp [hk], hn, List.nodup_cons.mpr ⟨hv, hm⟩⟩
  | push v x i l₁ l₂ m k₁ k₂ s hs hc =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht
    obtain ⟨a1, a2⟩ := rem_ok hs hg hn
    exact ⟨a1, upd_ok hc hk, a2, hm⟩
  | popSome v x i m k₁ k₂ hc _ _ ih =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | pop hv hx ha hb =>
      exact ih _ _ _ _ ha ho (by simp [hg]) (upd_ok hc hk) (List.nodup_cons.mpr ⟨hx, hn⟩) hm
  | popNone v x k₁ k₂ _ _ ih =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | pop hv hx ha hb => exact ih _ _ _ _ hb ho hg hk hn hm
  | drainDone v x c k₁ k₂ s hc =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht
    obtain ⟨a1, a2⟩ := rem_ok hc hk hm
    exact ⟨hg, a1, hn, a2⟩
  | drainStep v x i m k₁ k₂ hc _ _ _ ih₁ ih₂ =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | drain hv hx hb =>
      obtain ⟨a1, a2, a3, a4⟩ :=
        ih₁ _ _ _ _ hb rfl (by simp [hg]) (upd_ok hc hk) (List.nodup_cons.mpr ⟨hx, hn⟩) hm
      exact ih₂ _ _ _ _ (.drain hv hx hb) ho a1 a2 a3 a4
  | abandonVec v m k₁ k₂ s hc =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht
    obtain ⟨a1, a2⟩ := rem_ok hc hk hm
    exact ⟨hg, a1, hn, a2⟩
  | sendOk b x i l₁ l₂ s hs _ =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht
    obtain ⟨a1, a2⟩ := rem_ok hs hg hn
    exact ⟨a1, hk, a2, hm⟩
  | sendLost b x i l₁ l₂ s hs =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht
    obtain ⟨a1, a2⟩ := rem_ok hs hg hn
    exact ⟨a1, hk, a2, hm⟩
  | trySendOk b x i l₁ l₂ hs _ _ ih =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | trySend hx ha hc =>
      obtain ⟨a1, a2⟩ := rem_ok hs hg hn
      exact ih _ _ _ _ ha ho a1 hk a2 hm
  | trySendFail b x _ ih =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | trySend hx ha hc => exact ih _ _ _ _ hc ho hg hk hn hm
  | stash x i l₁ l₂ s hs =>
    intro Γ Κ Δ Λ ht _ hg hk hn hm
    cases ht
    obtain ⟨a1, a2⟩ := rem_ok hs hg hn
    exact ⟨a1, hk, a2, hm⟩
  | unstashSome x i t₁ t₂ _ _ _ ih =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | unstash hx ha hb =>
      exact ih _ _ _ _ ha ho (by simp [hg]) hk (List.nodup_cons.mpr ⟨hx, hn⟩) hm
  | unstashNone x _ ih =>
    intro Γ Κ Δ Λ ht ho hg hk hn hm
    cases ht with
    | unstash hx ha hb => exact ih _ _ _ _ hb ho hg hk hn hm

/-! ## Part 2: actors -/

/-- State and queued messages belong to live actors only. -/
def Live (s : St) : Prop := ∀ p, p ∈ s.stash ++ s.mail → s.alive p.1 = true

/-- A frame never changes which actors are alive, and files state and
messages only under live actors. -/
theorem step_live {me c s o s'} (hstep : Step me c s o s') :
    s.alive me = true → Live s → s'.alive = s.alive ∧ Live s' := by
  induction hstep with
  | interrupt => intro _ hl; exact ⟨rfl, hl⟩
  | skip => intro _ hl; exact ⟨rfl, hl⟩
  | call => intro _ hl; exact ⟨rfl, hl⟩
  | loopDone => intro _ hl; exact ⟨rfl, hl⟩
  | seqOk _ _ ih₁ ih₂ =>
    intro hm hl
    obtain ⟨a1, a2⟩ := ih₁ hm hl
    obtain ⟨b1, b2⟩ := ih₂ (by rw [a1]; exact hm) a2
    exact ⟨b1.trans a1, b2⟩
  | seqFault _ ih => exact ih
  | choiceL _ ih => exact ih
  | choiceR _ ih => exact ih
  | loopStep _ _ ih₁ ih₂ =>
    intro hm hl
    obtain ⟨a1, a2⟩ := ih₁ hm hl
    obtain ⟨b1, b2⟩ := ih₂ (by rw [a1]; exact hm) a2
    exact ⟨b1.trans a1, b2⟩
  | loopFault _ ih => exact ih
  | new => intro _ hl; exact ⟨rfl, hl⟩
  | consume => intro _ hl; exact ⟨rfl, hl⟩
  | consumeFault => intro _ hl; exact ⟨rfl, hl⟩
  | abandon => intro _ hl; exact ⟨rfl, hl⟩
  | handleOk _ ih => intro hm hl; exact ih hm hl
  | handleFault _ ih => intro hm hl; exact ih hm hl
  | forkOk x i l₁ l₂ _ _ ih => intro hm hl; exact ih hm hl
  | forkFault x i l₁ l₂ _ _ ih => intro hm hl; exact ih hm hl
  | newVec => intro _ hl; exact ⟨rfl, hl⟩
  | push => intro _ hl; exact ⟨rfl, hl⟩
  | popSome v x i m k₁ k₂ _ _ _ ih => intro hm hl; exact ih hm hl
  | popNone v x k₁ k₂ _ _ ih => exact ih
  | drainDone => intro _ hl; exact ⟨rfl, hl⟩
  | drainStep v x i m k₁ k₂ _ _ _ _ ih₁ ih₂ =>
    intro hm hl
    obtain ⟨a1, a2⟩ := ih₁ hm hl
    obtain ⟨b1, b2⟩ := ih₂ (by rw [a1]; exact hm) a2
    exact ⟨b1.trans a1, b2⟩
  | drainFault v x i m k₁ k₂ _ _ _ ih => intro hm hl; exact ih hm hl
  | abandonVec => intro _ hl; exact ⟨rfl, hl⟩
  | sendOk b x i l₁ l₂ s _ hb =>
    intro _ hl
    refine ⟨rfl, fun p hp => ?_⟩
    simp only [List.mem_append, List.mem_singleton] at hp
    rcases hp with hp | hp | hp
    · exact hl p (List.mem_append.mpr (Or.inl hp))
    · exact hl p (List.mem_append.mpr (Or.inr hp))
    · subst hp; exact hb
  | sendLost => intro _ hl; exact ⟨rfl, hl⟩
  | @trySendOk a c s o s' b x i l₁ l₂ _ hb _ ih =>
    intro hm hl
    exact ih hm (fun p hp => by
      simp only [List.mem_append, List.mem_singleton] at hp
      rcases hp with hp | hp | hp
      · exact hl p (List.mem_append.mpr (Or.inl hp))
      · exact hl p (List.mem_append.mpr (Or.inr hp))
      · subst hp; exact hb)
  | trySendFail b x _ ih => exact ih
  | stash x i l₁ l₂ s _ =>
    intro hm hl
    refine ⟨rfl, fun p hp => ?_⟩
    simp only [List.cons_append, List.mem_cons] at hp
    rcases hp with hp | hp
    · subst hp; exact hm
    · exact hl p hp
  | @unstashSome a b s o s' x i t₁ t₂ ht _ _ ih =>
    intro hm hl
    exact ih hm (fun p hp => hl p (by
      rw [ht]
      simp only [List.mem_append, List.mem_cons] at hp ⊢
      rcases hp with (hp | hp) | hp
      · exact Or.inl (Or.inl hp)
      · exact Or.inl (Or.inr (Or.inr hp))
      · exact Or.inr hp))
  | unstashNone x _ ih => exact ih

/-- A system: each actor's message handler, with the payload bound to
variable 0, and a body it may run with no payload (`main`, an initializer, a
timer). -/
structure Sys where
  handler : Actor → Cmd
  entry : Actor → Cmd

def keep (a : Actor) (l : List (Actor × Id)) : List (Actor × Id) := l.filter fun p => p.1 != a
def drop (a : Actor) (l : List (Actor × Id)) : List (Actor × Id) := l.filter fun p => p.1 == a

/-- An actor ends: its state and every message still queued for it are
abandoned. -/
def kill (a : Actor) (s : St) : St :=
  { s with
    stash := keep a s.stash
    mail := keep a s.mail
    alive := fun b => if b = a then false else s.alive b
    log := ab ((drop a s.stash).map Prod.snd) ++ ab ((drop a s.mail).map Prod.snd) ++ s.log }

/-- What a turn leaves when its frame is gone. A checked body leaves nothing
in the frame (`sound`); an unchecked one would lose it here. -/
def settle (s : St) : St := { s with owned := [], colls := [] }

inductive Trans (S : Sys) : St → St → Prop where
  /-- A handler runs to completion on a delivered message. -/
  | deliver {s s₁} (a i m₁ m₂) : s.mail = m₁ ++ (a, i) :: m₂ → s.alive a = true →
      Step a (S.handler a) { s with owned := [(0, i)], colls := [], mail := m₁ ++ m₂ } .ok s₁ →
      Trans S s (settle s₁)
  /-- A handler faults: the frame is released and the actor crashes. -/
  | crash {s s₁} (a i m₁ m₂) : s.mail = m₁ ++ (a, i) :: m₂ → s.alive a = true →
      Step a (S.handler a) { s with owned := [(0, i)], colls := [], mail := m₁ ++ m₂ } .fault s₁ →
      Trans S s (kill a (settle { s₁ with log := relFrame s₁ ++ s₁.log }))
  | run {s s₁} (a) : s.alive a = true →
      Step a (S.entry a) { s with owned := [], colls := [] } .ok s₁ → Trans S s (settle s₁)
  | runCrash {s s₁} (a) : s.alive a = true →
      Step a (S.entry a) { s with owned := [], colls := [] } .fault s₁ →
      Trans S s (kill a (settle { s₁ with log := relFrame s₁ ++ s₁.log }))
  /-- Stop or terminate, from anywhere. -/
  | stop {s} (a) : Trans S s (kill a s)
  /-- A supervisor restarts the actor with fresh state. -/
  | restart {s} (a) : Trans S s { s with alive := fun b => if b = a then true else s.alive b }

inductive Reach (S : Sys) : St → Prop where
  | init (alive : Actor → Bool) : Reach S ⟨[], [], [], [], alive, 0, []⟩
  | step {s s'} : Reach S s → Trans S s s' → Reach S s'

/-- Every handler and entry body passes the linear check. -/
def Checked (S : Sys) : Prop :=
  (∀ a, Typed [0] [] (S.handler a) [] []) ∧ ∀ a, Typed [] [] (S.entry a) [] []

theorem cnt_keep_drop (a : Actor) (l : List (Actor × Id)) (i : Id) :
    cnt (keep a l) i + ((drop a l).map Prod.snd).count i = cnt l i := by
  induction l with
  | nil => simp [keep, drop, cnt]
  | cons p l ih =>
    obtain ⟨b, j⟩ := p
    by_cases hb : b = a
    · subst hb
      simp only [keep, drop, cnt, List.filter_cons, bne_self_eq_false, beq_self_eq_true,
        Bool.false_eq_true, ↓reduceIte, List.map_cons, List.count_cons, beq_iff_eq] at ih ⊢
      omega
    · have h1 : (b != a) = true := by simpa using hb
      have h2 : (b == a) = false := by simpa using hb
      simp only [keep, drop, cnt, List.filter_cons, h1, h2, Bool.false_eq_true, ↓reduceIte,
        List.map_cons, List.count_cons, beq_iff_eq] at ih ⊢
      omega

def Empty (s : St) : Prop := s.owned = [] ∧ s.colls = []

theorem kill_inv {a : Actor} {s : St} (he : Empty s) (hI : Inv s fun _ => 0) :
    Inv (kill a s) fun _ => 0 := by
  intro i
  have e := hI i
  have e1 := cnt_keep_drop a s.stash i
  have e2 := cnt_keep_drop a s.mail i
  simp only [kill, held, he.1, he.2, cnt_nil, ccnt_nil, fin_ab, fin_append] at e ⊢
  omega

theorem kill_live {a : Actor} {s : St} (hl : Live s) : Live (kill a s) := by
  intro p hp
  simp only [kill, keep, List.mem_append, List.mem_filter, bne_iff_ne, ne_eq] at hp
  have hne : p.1 ≠ a := by rcases hp with hp | hp <;> exact hp.2
  have := hl p (List.mem_append.mpr (hp.imp And.left And.left))
  simp [kill, hne, this]

theorem kill_empty {a : Actor} {s : St} (he : Empty s) : Empty (kill a s) := he

/-- The three facts that hold between turns. -/
def Good (s : St) : Prop := Empty s ∧ Live s ∧ Inv s fun _ => 0

theorem settle_ok {s : St} (h1 : s.owned = []) (h2 : s.colls = []) : settle s = s := by
  cases s; simp_all [settle]

theorem trans_good {S : Sys} (hS : Checked S) {s s' : St} (ht : Trans S s s') :
    Good s → Good s' := by
  intro ⟨he, hl, hI⟩
  cases ht with
  | @deliver s₁ a i m₁ m₂ hm ha hstep =>
    have hI' := step_inv hstep (fun _ => 0)
      (by intro j; have e := hI j; simp [held, he.1, he.2, hm] at e ⊢; omega)
    have hl' := step_live hstep ha (fun p hp => hl p (by
      rw [hm]; simp only [List.mem_append, List.mem_cons] at hp ⊢
      rcases hp with hp | hp | hp
      · exact Or.inl hp
      · exact Or.inr (Or.inl hp)
      · exact Or.inr (Or.inr (Or.inr hp))))
    obtain ⟨a1, a2, _, _⟩ := sound hstep _ _ _ _ (hS.1 a) rfl rfl rfl (by simp) List.nodup_nil
    rw [settle_ok (map_nil a1) (map_nil a2)]
    exact ⟨⟨map_nil a1, map_nil a2⟩, hl'.2, hI'⟩
  | @crash s₁ a i m₁ m₂ hm ha hstep =>
    have hI' := step_inv hstep (fun _ => 0)
      (by intro j; have e := hI j; simp [held, he.1, he.2, hm] at e ⊢; omega)
    have hl' := step_live hstep ha (fun p hp => hl p (by
      rw [hm]; simp only [List.mem_append, List.mem_cons] at hp ⊢
      rcases hp with hp | hp | hp
      · exact Or.inl hp
      · exact Or.inr (Or.inl hp)
      · exact Or.inr (Or.inr (Or.inr hp))))
    have hE : Empty (settle { s₁ with log := relFrame s₁ ++ s₁.log }) := ⟨rfl, rfl⟩
    refine ⟨kill_empty hE, kill_live hl'.2, kill_inv hE ?_⟩
    intro j; have e := hI' j; simp [settle, held, fin_relFrame] at e ⊢; omega
  | @run s₁ a ha hstep =>
    have hs : ({ s with owned := [], colls := [] } : St) = s := by
      cases s; simp_all [Empty]
    rw [hs] at hstep
    have hI' := step_inv hstep (fun _ => 0) hI
    have hl' := step_live hstep ha hl
    obtain ⟨a1, a2, _, _⟩ :=
      sound hstep _ _ _ _ (hS.2 a) rfl (by simp [he.1]) (by simp [he.2]) List.nodup_nil
        List.nodup_nil
    rw [settle_ok (map_nil a1) (map_nil a2)]
    exact ⟨⟨map_nil a1, map_nil a2⟩, hl'.2, hI'⟩
  | @runCrash s₁ a ha hstep =>
    have hs : ({ s with owned := [], colls := [] } : St) = s := by
      cases s; simp_all [Empty]
    rw [hs] at hstep
    have hI' := step_inv hstep (fun _ => 0) hI
    have hl' := step_live hstep ha hl
    have hE : Empty (settle { s₁ with log := relFrame s₁ ++ s₁.log }) := ⟨rfl, rfl⟩
    refine ⟨kill_empty hE, kill_live hl'.2, kill_inv hE ?_⟩
    intro j; have e := hI' j; simp [settle, held, fin_relFrame] at e ⊢; omega
  | stop a => exact ⟨kill_empty he, kill_live hl, kill_inv he hI⟩
  | restart a =>
    refine ⟨he, fun p hp => ?_, hI⟩
    have := hl p hp
    by_cases h : p.1 = a <;> simp [h, this]

theorem reach_good {S : Sys} (hS : Checked S) {s : St} (hr : Reach S s) : Good s := by
  induction hr with
  | init alive => exact ⟨⟨rfl, rfl⟩, fun p hp => by simp at hp, fun i => by simp [held]⟩
  | step _ ht ih => exact trans_good hS ht ih

/-- **In transit, nothing is lost or duplicated.** In every reachable state
of a checked system, each linear value ever created is in exactly one place
(one actor's state or one mailbox) or has been finalized exactly once. -/
theorem system_inv {S : Sys} (hS : Checked S) {s : St} (hr : Reach S s) (i : Id) :
    fin s.log i + cnt s.stash i + cnt s.mail i = if i < s.next then 1 else 0 := by
  obtain ⟨he, _, hI⟩ := reach_good hS hr
  have e := hI i
  simp [held, he.1, he.2] at e
  omega

/-- **Guaranteed cleanup across actors.** Once every actor of a checked
system has stopped or crashed, every linear value ever created, by any actor,
on any interleaving, with any faults, cancellations and lost messages, has
been finalized exactly once. -/
theorem system_exactly_once {S : Sys} (hS : Checked S) {s : St} (hr : Reach S s)
    (hdead : ∀ a, s.alive a = false) (i : Id) :
    fin s.log i = if i < s.next then 1 else 0 := by
  obtain ⟨_, hl, _⟩ := reach_good hS hr
  have hst : s.stash = [] := by
    cases h : s.stash with
    | nil => rfl
    | cons p t =>
      have := hl p (by simp [h])
      rw [hdead] at this; cases this
  have hml : s.mail = [] := by
    cases h : s.mail with
    | nil => rfl
    | cons p t =>
      have := hl p (by simp [h])
      rw [hdead] at this; cases this
  have e := system_inv hS hr i
  simpa [hst, hml] using e

/-! ## Part 3: the cleanup reserve -/

structure Account where
  limit : Nat      -- `#[max_heap(N)]`
  reserve : Nat    -- 512 bytes in the implementation
  used : Nat
  window : Bool    -- open while a fault, cancellation or deadline is settled

def Account.cap (a : Account) : Nat := if a.window then a.limit + a.reserve else a.limit

def Account.alloc (a : Account) (n : Nat) : Option Account :=
  if a.used + n ≤ a.cap then some { a with used := a.used + n } else none

/-- Opening is a cap, not a refill: opening an open window changes nothing. -/
def Account.openWindow (a : Account) : Account := { a with window := true }

theorem open_idempotent (a : Account) : a.openWindow.openWindow = a.openWindow := rfl

/-- Run a cleanup's allocations in order; `none` if any is refused. -/
def Account.allocs (a : Account) : List Nat → Option Account
  | [] => some a
  | n :: ns => (a.alloc n).bind fun a' => a'.allocs ns

/-- While the window is open, cleanup whose allocations fit under
`limit + reserve` is never refused. -/
theorem cleanup_fits_open (ns : List Nat) : ∀ (b : Account), b.window = true →
    b.used + ns.sum ≤ b.limit + b.reserve → ∃ b', b.allocs ns = some b' := by
  induction ns with
  | nil => intro b _ _; exact ⟨b, rfl⟩
  | cons n ns ih =>
    intro b hw hb
    simp only [List.sum_cons] at hb
    have hfit : b.used + n ≤ b.cap := by simp [Account.cap, hw]; omega
    simp only [Account.allocs, Account.alloc, hfit, ite_true, Option.bind_some]
    exact ih _ hw (by simp; omega)

/-- In particular, if the account was within its limit when the fault struck,
cleanup that allocates no more than the reserve in total is never refused. -/
theorem cleanup_fits (a : Account) (ns : List Nat)
    (hu : a.used ≤ a.limit) (hs : ns.sum ≤ a.reserve) :
    ∃ a', a.openWindow.allocs ns = some a' :=
  cleanup_fits_open ns a.openWindow rfl (by simp [Account.openWindow]; omega)

/-- With the window closed the budget is unchanged: an account at or above its
limit admits nothing. -/
theorem closed_over_limit_refuses (a : Account) (n : Nat)
    (hw : a.window = false) (ho : a.limit ≤ a.used) (hn : 0 < n) : a.alloc n = none := by
  simp [Account.alloc, Account.cap, hw]; omega

/-- The reserve is bounded: no allocation ever takes the account past
`limit + reserve`. -/
theorem alloc_bounded (a a' : Account) (n : Nat) (h : a.alloc n = some a') :
    a'.used ≤ a'.limit + a'.reserve := by
  unfold Account.alloc at h
  split at h
  · rename_i hc
    cases h
    simp only [Account.cap] at hc
    split at hc <;> simp <;> omega
  · cases h

/-! ## The model is not vacuous

`let t = Txn{}; work(); t.commit()` passes the check, and has one execution
that commits `t` and one in which `work()` faults and the runtime abandons it.
A two-actor system then moves a value through a mailbox into a vector held as
actor state, and stops. -/

def w0 : St := ⟨[], [], [], [], fun _ => true, 0, []⟩

def demo : Cmd := .seq (.new 0) (.seq .call (.consume 0))

example : Typed [] [] demo [] [] :=
  .seq (.new (by simp)) (.seq (.call _ _) (.consume (by simp)))

example : Step 0 (.handle demo) w0 .ok { w0 with next := 1, log := [⟨.abandoned, 0⟩] } :=
  .handleFault (.seqOk (.new 0 _ (by simp)) (.seqOk (.call _) (.interrupt _ _)))

example : Step 0 (.handle demo) w0 .ok { w0 with next := 1, log := [⟨.consumed, 0⟩] } :=
  .handleOk (.seqOk (.new 0 _ (by simp)) (.seqOk (.call _) (.consume 0 0 [] [] _ rfl)))

/-- Actor 0 creates a value and sends it to actor 1, which keeps it. -/
def pair : Sys where
  handler := fun _ => .stash 0
  entry := fun _ => .seq (.new 0) (.send 1 0)

example : Checked pair :=
  ⟨fun _ => .stash (by simp), fun _ => .seq (.new (by simp)) (.send (by simp))⟩

example : Reach pair (kill 1 { w0 with stash := [(1, 0)], next := 1 }) :=
  .step (.step (.step (.init _)
    (.run 0 rfl (.seqOk (.new 0 _ (by simp)) (.sendOk 1 0 0 [] [] _ rfl rfl))))
    (.deliver 1 0 [] [] rfl rfl (.stash 0 0 [] [] _ rfl)))
    (.stop 1)

end LinearCleanup

#print axioms LinearCleanup.step_inv
#print axioms LinearCleanup.sound
#print axioms LinearCleanup.system_inv
#print axioms LinearCleanup.system_exactly_once
#print axioms LinearCleanup.cleanup_fits_open
