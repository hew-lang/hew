/-
A model of the core of Hew's cleanup-under-failure rules, checked by Lean 4.
Run `make prove-linear-cleanup`.

Part 1 models linear values in one actor: creation, explicit consuming calls
(which may themselves fault part-way), sending, calls that may trap, branches,
loops, frame boundaries that settle a fault, and a fault or cancellation that
may strike before any command. It proves:

* `step_inv`: at every point of every execution, each identity issued is
  either held once or finalized once, never both, never twice.
* `sound`: the linear check leaves a normal exit holding exactly what it
  computed, so a checked program holds nothing when it ends (D641).
* `exactly_once`: a checked program inside a frame boundary ends, on every
  terminating execution, with every value it created finalized exactly once
  (D637, D-A rules 3-5).

Part 2 is the arithmetic of the cleanup reserve (D638, D639).

Limits of the model:

* It models the rules, not the compiler or runtime. It shows the rules are
  sound and says nothing about whether the implementation follows them.
* Delivery of a message counts as a finalization: the receiver's handling of
  the value is a separate run of the same model, not composed here.
* The semantics is big-step, so the theorems cover terminating executions.
* An abandonment action is atomic; a fault inside one is not modelled.
* Frame bodies are closed, so a value crosses a frame only by `send`; `fork`
  with a linear argument is not expressible.
* Not modelled: receiver protection (D640), collections and nested members,
  actor state, maps (D642, D643), `dyn` erasure (D644), generators (D645).
* Part 2 is not linked to Part 1: it bounds allocation, and does not prove
  that the actions of Part 1 run within that bound.
-/

namespace LinearCleanup

abbrev Var := Nat
abbrev Id := Nat

/-! ## Part 1: linear values -/

inductive Cmd where
  | skip
  | new (x : Var)        -- create a linear value and bind it to `x`
  | consume (x : Var)    -- an explicit consuming call, e.g. `x.commit()`
  | send (x : Var)       -- move `x` into a message; delivery may fail
  | call                 -- any operation that may trap
  | panic                -- never returns normally
  | seq (a b : Cmd)
  | choice (a b : Cmd)   -- `if` / `match`
  | loop (c : Cmd)       -- zero or more iterations
  | handle (c : Cmd)     -- a frame boundary that settles a fault in `c`

inductive Kind where
  | consumed | delivered | abandoned
  deriving DecidableEq

structure Event where
  kind : Kind
  id : Id

structure St where
  owned : List (Var × Id)   -- linear values the running frame holds
  next : Id                 -- the next fresh identity
  log : List Event          -- every finalization so far

inductive Out where
  | ok | fault

/-- The runtime's release of a faulted frame: each owner is abandoned. -/
def abandonAll (o : List (Var × Id)) : List Event :=
  o.map fun p => ⟨.abandoned, p.2⟩

inductive Step : Cmd → St → Out → St → Prop where
  /-- A panic, cancellation or deadline may strike before any command. -/
  | interrupt (c s) : Step c s .fault s
  | skip (s) : Step .skip s .ok s
  | new (x s) : x ∉ s.owned.map Prod.fst →
      Step (.new x) s .ok ⟨(x, s.next) :: s.owned, s.next + 1, s.log⟩
  | consume (x i l₁ l₂ s) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step (.consume x) s .ok ⟨l₁ ++ l₂, s.next, ⟨.consumed, i⟩ :: s.log⟩
  /-- A consuming method that faults part-way still consumes its receiver: the
  value is not abandoned again (D-A rule 5). -/
  | consumeFault (x i l₁ l₂ s) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step (.consume x) s .fault ⟨l₁ ++ l₂, s.next, ⟨.consumed, i⟩ :: s.log⟩
  | sendOk (x i l₁ l₂ s) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step (.send x) s .ok ⟨l₁ ++ l₂, s.next, ⟨.delivered, i⟩ :: s.log⟩
  /-- An undelivered or discarded message abandons its payload. -/
  | sendLost (x i l₁ l₂ s) : s.owned = l₁ ++ (x, i) :: l₂ →
      Step (.send x) s .ok ⟨l₁ ++ l₂, s.next, ⟨.abandoned, i⟩ :: s.log⟩
  | call (s) : Step .call s .ok s
  | seqOk {a b s s₁ o s₂} : Step a s .ok s₁ → Step b s₁ o s₂ → Step (.seq a b) s o s₂
  | seqFault {a b s s₁} : Step a s .fault s₁ → Step (.seq a b) s .fault s₁
  | choiceL {a b s o s'} : Step a s o s' → Step (.choice a b) s o s'
  | choiceR {a b s o s'} : Step b s o s' → Step (.choice a b) s o s'
  | loopDone (c s) : Step (.loop c) s .ok s
  | loopStep {c s s₁ o s₂} : Step c s .ok s₁ → Step (.loop c) s₁ o s₂ → Step (.loop c) s o s₂
  | loopFault {c s s₁} : Step c s .fault s₁ → Step (.loop c) s .fault s₁
  | handleOk {c s s₁} : Step c ⟨[], s.next, s.log⟩ .ok s₁ →
      Step (.handle c) s .ok ⟨s₁.owned ++ s.owned, s₁.next, s₁.log⟩
  /-- A fault leaving the frame abandons everything the frame still holds. -/
  | handleFault {c s s₁} : Step c ⟨[], s.next, s.log⟩ .fault s₁ →
      Step (.handle c) s .ok ⟨s.owned, s₁.next, abandonAll s₁.owned ++ s₁.log⟩

/-- How many times identity `i` has been finalized. -/
def fin (lg : List Event) (i : Id) : Nat := (lg.map Event.id).count i

/-- Every identity issued so far is either held once or finalized once, never
both and never twice; no other identity appears. `H` is what enclosing frames
hold. -/
def Inv (s : St) (H : List Id) : Prop :=
  ∀ i, fin s.log i + (s.owned.map Prod.snd ++ H).count i = if i < s.next then 1 else 0

theorem fin_cons (k : Kind) (j : Id) (lg : List Event) (i : Id) :
    fin (⟨k, j⟩ :: lg) i = fin lg i + if j = i then 1 else 0 := by
  simp [fin, List.count_cons]

theorem fin_abandonAll (o : List (Var × Id)) (lg : List Event) (i : Id) :
    fin (abandonAll o ++ lg) i = (o.map Prod.snd).count i + fin lg i := by
  simp [fin, abandonAll, List.count_append, Function.comp_def]

theorem inv_remove {x : Var} {j : Id} {l₁ l₂ : List (Var × Id)} {s : St} {H : List Id}
    (k : Kind) (hs : s.owned = l₁ ++ (x, j) :: l₂) (hI : Inv s H) :
    Inv ⟨l₁ ++ l₂, s.next, ⟨k, j⟩ :: s.log⟩ H := by
  intro i
  have h := hI i
  rw [hs] at h
  simp only [fin_cons, List.map_append, List.map_cons, List.count_append, List.count_cons,
    beq_iff_eq] at h ⊢
  omega

/-- Exactly-once holds at every step of every execution, typed or not. -/
theorem step_inv {c s o s'} (h : Step c s o s') : ∀ H, Inv s H → Inv s' H := by
  induction h with
  | interrupt => intro H hI; exact hI
  | skip => intro H hI; exact hI
  | call => intro H hI; exact hI
  | loopDone => intro H hI; exact hI
  | new x s _ =>
    intro H hI i
    have h := hI i
    simp only [List.map_cons, List.cons_append, List.count_cons, beq_iff_eq] at h ⊢
    by_cases hi : s.next = i
    · subst hi; simp at h ⊢; omega
    · simp only [hi, ↓reduceIte] at ⊢
      by_cases h1 : i < s.next
      · have h2 : i < s.next + 1 := Nat.lt_succ_of_lt h1
        simp only [h1, h2, ↓reduceIte] at h ⊢; omega
      · have h2 : ¬ i < s.next + 1 := fun h' =>
          (Nat.lt_succ_iff_lt_or_eq.mp h').elim h1 (fun e => hi e.symm)
        simp only [h1, h2, ↓reduceIte] at h ⊢; omega
  | consume x i l₁ l₂ s hs => intro H hI; exact inv_remove _ hs hI
  | consumeFault x i l₁ l₂ s hs => intro H hI; exact inv_remove _ hs hI
  | sendOk x i l₁ l₂ s hs => intro H hI; exact inv_remove _ hs hI
  | sendLost x i l₁ l₂ s hs => intro H hI; exact inv_remove _ hs hI
  | seqOk _ _ ih₁ ih₂ => intro H hI; exact ih₂ H (ih₁ H hI)
  | seqFault _ ih => intro H hI; exact ih H hI
  | choiceL _ ih => intro H hI; exact ih H hI
  | choiceR _ ih => intro H hI; exact ih H hI
  | loopStep _ _ ih₁ ih₂ => intro H hI; exact ih₂ H (ih₁ H hI)
  | loopFault _ ih => intro H hI; exact ih H hI
  | @handleOk c s s₁ _ ih =>
    intro H hI i
    have h := ih (s.owned.map Prod.snd ++ H) (by intro j; simpa [Inv] using hI j) i
    simpa [List.append_assoc] using h
  | @handleFault c s s₁ _ ih =>
    intro H hI i
    have h := ih (s.owned.map Prod.snd ++ H) (by intro j; simpa [Inv] using hI j) i
    simp only [fin_abandonAll, List.count_append] at h ⊢
    omega

/-! ### The linear check -/

/-- `Typed Γ c Δ`: started holding exactly `Γ`, a normal exit of `c` holds
exactly `Δ`. A program must end holding nothing (`E_MUST_CONSUME`). -/
inductive Typed : List Var → Cmd → List Var → Prop where
  | skip (Γ) : Typed Γ .skip Γ
  | new {Γ x} : x ∉ Γ → Typed Γ (.new x) (x :: Γ)
  | consume {Γ x} : x ∈ Γ → Typed Γ (.consume x) (Γ.erase x)
  | send {Γ x} : x ∈ Γ → Typed Γ (.send x) (Γ.erase x)
  | call (Γ) : Typed Γ .call Γ
  | panic (Γ Δ) : Typed Γ .panic Δ
  | seq {Γ Δ Θ a b} : Typed Γ a Δ → Typed Δ b Θ → Typed Γ (.seq a b) Θ
  | choice {Γ Δ a b} : Typed Γ a Δ → Typed Γ b Δ → Typed Γ (.choice a b) Δ
  | loop {Γ c} : Typed Γ c Γ → Typed Γ (.loop c) Γ
  | handle {Γ c} : Typed [] c [] → Typed Γ (.handle c) Γ

theorem map_fst_remove {x : Var} {i : Id} {l₁ l₂ : List (Var × Id)}
    (hn : ((l₁ ++ (x, i) :: l₂).map Prod.fst).Nodup) :
    (l₁ ++ l₂).map Prod.fst = ((l₁ ++ (x, i) :: l₂).map Prod.fst).erase x := by
  induction l₁ with
  | nil => simp
  | cons p l ih =>
    simp only [List.cons_append, List.map_cons, List.nodup_cons] at hn
    have hne : p.1 ≠ x := by
      intro e
      exact hn.1 (by simp [e])
    simp [List.erase_cons, hne, ih hn.2]

/-- On a normal exit the frame holds exactly what the check computed. -/
theorem sound {c s o s'} (h : Step c s o s') :
    ∀ Γ Δ, Typed Γ c Δ → o = .ok → s.owned.map Prod.fst = Γ → Γ.Nodup →
      s'.owned.map Prod.fst = Δ ∧ Δ.Nodup := by
  induction h with
  | interrupt => intro Γ Δ _ ho; cases ho
  | skip => intro Γ Δ ht _ hs hn; cases ht; exact ⟨hs, hn⟩
  | call => intro Γ Δ ht _ hs hn; cases ht; exact ⟨hs, hn⟩
  | loopDone => intro Γ Δ ht _ hs hn; cases ht; exact ⟨hs, hn⟩
  | new x s _ =>
    intro Γ Δ ht _ hs hn
    cases ht with
    | new hx => exact ⟨by simp [hs], List.nodup_cons.mpr ⟨hx, hn⟩⟩
  | consume x i l₁ l₂ s hs =>
    intro Γ Δ ht _ hg hn
    cases ht
    subst hg
    rw [hs] at hn ⊢
    exact ⟨map_fst_remove hn, hn.erase x⟩
  | sendOk x i l₁ l₂ s hs =>
    intro Γ Δ ht _ hg hn
    cases ht
    subst hg
    rw [hs] at hn ⊢
    exact ⟨map_fst_remove hn, hn.erase x⟩
  | sendLost x i l₁ l₂ s hs =>
    intro Γ Δ ht _ hg hn
    cases ht
    subst hg
    rw [hs] at hn ⊢
    exact ⟨map_fst_remove hn, hn.erase x⟩
  | seqOk _ _ ih₁ ih₂ =>
    intro Γ Δ ht ho hs hn
    cases ht with
    | seq ha hb =>
      have h₁ := ih₁ _ _ ha rfl hs hn
      exact ih₂ _ _ hb ho h₁.1 h₁.2
  | seqFault _ _ => intro Γ Δ _ ho; cases ho
  | consumeFault => intro Γ Δ _ ho; cases ho
  | choiceL _ ih =>
    intro Γ Δ ht ho hs hn
    cases ht with
    | choice ha hb => exact ih _ _ ha ho hs hn
  | choiceR _ ih =>
    intro Γ Δ ht ho hs hn
    cases ht with
    | choice ha hb => exact ih _ _ hb ho hs hn
  | loopStep _ _ ih₁ ih₂ =>
    intro Γ Δ ht ho hs hn
    cases ht with
    | loop hc =>
      have h₁ := ih₁ _ _ hc rfl hs hn
      exact ih₂ _ _ (.loop hc) ho h₁.1 h₁.2
  | loopFault _ _ => intro Γ Δ _ ho; cases ho
  | @handleOk c s s₁ _ ih =>
    intro Γ Δ ht _ hs hn
    cases ht with
    | handle hc =>
      have h₁ := ih _ _ hc rfl rfl List.nodup_nil
      have : s₁.owned = [] := by simpa using h₁.1
      simp [this, hs, hn]
  | handleFault _ _ =>
    intro Γ Δ ht _ hs hn
    cases ht
    exact ⟨hs, hn⟩

/-- A checked consuming call always finds its value: the check rules out use
after move and double consumption. -/
theorem consume_enabled {Γ Δ x} {s : St} (ht : Typed Γ (.consume x) Δ)
    (hs : s.owned.map Prod.fst = Γ) : ∃ s', Step (.consume x) s .ok s' := by
  cases ht with
  | consume hx =>
    rw [← hs] at hx
    obtain ⟨⟨y, i⟩, hmem, rfl⟩ := List.mem_map.mp hx
    obtain ⟨l₁, l₂, hsplit⟩ := List.append_of_mem hmem
    exact ⟨_, .consume y i l₁ l₂ s hsplit⟩

def init : St := ⟨[], 0, []⟩

/-- **Guaranteed cleanup.** A checked program run inside a frame boundary, on
any execution — any branch, any number of iterations, a fault or cancellation
at any point, any message lost — ends holding nothing, with every linear
value it created finalized exactly once. -/
theorem exactly_once {c o s'} (ht : Typed [] c []) (h : Step (.handle c) init o s') :
    s'.owned = [] ∧ ∀ i, fin s'.log i = if i < s'.next then 1 else 0 := by
  have hinv : Inv s' [] := step_inv h [] (by intro i; simp [init, fin])
  have hown : s'.owned = [] := by
    cases h with
    | interrupt => rfl
    | handleOk hc =>
      have h₁ := sound hc _ _ ht rfl rfl List.nodup_nil
      have : ∀ l : List (Var × Id), l.map Prod.fst = [] → l = [] := by intro l hl; simpa using hl
      simp [this _ h₁.1, init]
    | handleFault _ => rfl
  refine ⟨hown, fun i => ?_⟩
  have := hinv i
  simpa [hown] using this

/-! ### No implicit release on a normal edge (D641) -/

/-- Code with no send and no handler of its own. -/
def Plain : Cmd → Prop
  | .send _ => False
  | .handle _ => False
  | .seq a b => Plain a ∧ Plain b
  | .choice a b => Plain a ∧ Plain b
  | .loop c => Plain c
  | _ => True

/-- A run of plain code adds no abandonment. This holds by construction of the
rules: abandonment is logged only where a frame is left by a fault or a
message is lost. `sound` is the substantive half of D641. -/
theorem plain_no_abandon {c s o s'} (h : Step c s o s') (hp : Plain c) :
    ∀ e ∈ s'.log, e.kind = .abandoned → e ∈ s.log := by
  induction h with
  | interrupt => intro e he _; exact he
  | skip => intro e he _; exact he
  | call => intro e he _; exact he
  | loopDone => intro e he _; exact he
  | new => intro e he _; exact he
  | consume x i l₁ l₂ s hs =>
    intro e he hk
    cases he with
    | head => cases hk
    | tail _ h => exact h
  | consumeFault x i l₁ l₂ s hs =>
    intro e he hk
    cases he with
    | head => cases hk
    | tail _ h => exact h
  | sendOk => exact absurd hp id
  | sendLost => exact absurd hp id
  | seqOk _ _ ih₁ ih₂ => intro e he hk; exact ih₁ hp.1 e (ih₂ hp.2 e he hk) hk
  | seqFault _ ih => exact ih hp.1
  | choiceL _ ih => exact ih hp.1
  | choiceR _ ih => exact ih hp.2
  | loopStep _ _ ih₁ ih₂ => intro e he hk; exact ih₁ hp e (ih₂ hp e he hk) hk
  | loopFault _ ih => exact ih hp
  | handleOk => exact absurd hp id
  | handleFault => exact absurd hp id

/-! ## Part 2: the cleanup reserve (D638, D639) -/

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

`let t = Txn{}; work(); t.commit()` passes the check, and has an execution in
which `work()` faults and the runtime abandons `t`. -/

def demo : Cmd := .seq (.new 0) (.seq .call (.consume 0))

example : Typed [] demo [] :=
  .seq (.new (by simp)) (.seq (.call _) (.consume (by simp)))

example : Step (.handle demo) init .ok ⟨[], 1, [⟨.abandoned, 0⟩]⟩ :=
  .handleFault (.seqOk (.new 0 _ (by simp)) (.seqOk (.call _) (.interrupt _ _)))

example : Step (.handle demo) init .ok ⟨[], 1, [⟨.consumed, 0⟩]⟩ :=
  .handleOk (.seqOk (.new 0 _ (by simp)) (.seqOk (.call _) (.consume 0 0 [] [] _ rfl)))

end LinearCleanup

#print axioms LinearCleanup.exactly_once
#print axioms LinearCleanup.step_inv
#print axioms LinearCleanup.sound
#print axioms LinearCleanup.plain_no_abandon
#print axioms LinearCleanup.cleanup_fits
