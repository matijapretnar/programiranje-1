theorem prvi_izrek (P : Prop) : P → P := by
  intro h
  exact h

variable (P Q R : Prop)

theorem tranzitivnost : (P → Q) → (Q → R) → (P → R) := by
  intro h1 h2 h3
  apply h2
  apply h1
  assumption

theorem ali_komutativnost : P ∨ Q → Q ∨ P := by
  intro h
  cases h with
  | inl hp =>
      apply (Or.inr hp)
  | inr hq =>
      left
      assumption

theorem in_komutativnost : P ∧ Q → Q ∧ P := by
  intro h
  -- apply And.symm
  -- exact h
  cases h with
  | intro hp hq =>
      constructor
      · assumption
      · assumption


theorem modus_tollens : (P → Q) → ¬Q → ¬P := by
  intro h1 h2
  intro h3
  apply h2
  apply h1
  assumption

theorem plus_nic {m : Nat} : m + 0 = m := by
  rfl


theorem nic_plus {n : Nat} : 0 + n = n := by
  induction n with
  | zero => apply plus_nic
  | succ n' ih =>
      rewrite [Nat.add_succ]
      rewrite [ih]
      rfl

theorem plus_asociativnost {k m n : Nat} : (k + m) + n = k + (m + n) := by
  induction n with
  | zero => rfl
  | succ n' ih =>
      calc
        (k + m) + (n' + 1)
        _ = ((k + m) + n') + 1 := by rfl
        _ = (k + (m + n')) + 1 := by rw [ih]
        _ = k + (m + (n' + 1)) := by rfl


theorem plus_komutativnost {m n : Nat} : m + n = n + m := by
  induction n with
  | zero =>
      rewrite [nic_plus]
      rfl
  | succ n' ih =>
      have lema : m + 1 = 1 + m := by
        sorry
      rewrite [plus_asociativnost]
      rewrite [←lema]
      rewrite [←plus_asociativnost]
      rewrite [←plus_asociativnost]
      rewrite [ih]
      rfl

theorem paradoks_brivca {Č : Type} {B : Č → Č → Prop} :
  ¬ (∃ (b : Č), ∀ (č : Č), B b č ↔ ¬ B č č) :=
  by
    intro hObstajaBrivec
    cases hObstajaBrivec with
    | intro b hBBrijeVseKiSeNeBrijejoSami
    have kdajSeBrijeB := hBBrijeVseKiSeNeBrijejoSami b
    cases kdajSeBrijeB with
    | intro h1 h2 =>
        have bSeNeBrije : ¬ B b b := by
          intro kajPaCeBiSe
          have bSeNeBrije := h1 kajPaCeBiSe
          contradiction
        apply bSeNeBrije
        apply h2
        assumption

theorem paradoks_pivca {G : Type} {P : G → Prop} :
  (g : G) → ∃ (p : G), (P p → ∀ (x : G), P x) :=
  by
    intro nekGost
    cases Classical.em (∀ g, P g) with
    | inl vsiPijejo =>
        exists nekGost
        intro gostPije
        exact vsiPijejo
    | inr nePijejoVsi =>
        have h := Classical.not_forall.mp nePijejoVsi
        apply Exists.elim h
        intro taKiNePije taKiNePijeDejanskoNePije
        exists taKiNePije
        intro taKiNePijeBajePije
        contradiction

inductive SeznamNaravnih where
  | Prazen : SeznamNaravnih
  | Sestavljen : Nat -> SeznamNaravnih -> SeznamNaravnih

inductive Seznam (A : Type) : Type where
  | Prazen : Seznam A
  | Sestavljen : A -> Seznam A -> Seznam A

inductive Vektor (A : Type) : Nat -> Type where
  | Prazen : Vektor A 0
  | Sestavljen : A -> Vektor A n -> Vektor A (n + 1)

def mojVektor : Vektor Nat 3 :=
  Vektor.Sestavljen 1 (Vektor.Sestavljen 2 (Vektor.Sestavljen 3 Vektor.Prazen))

def stakni : Seznam A -> Seznam A -> Seznam A
  | .Prazen, ys => ys
  | .Sestavljen x xs, ys => .Sestavljen x (stakni xs ys)

theorem stakni_prazen (xs : Seznam A) : stakni .Prazen xs = xs :=
  by
    rfl

theorem stakni_prazen' (xs : Seznam A) : stakni xs .Prazen = xs :=
  by
    sorry
