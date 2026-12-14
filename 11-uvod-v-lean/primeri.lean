theorem prvi_izrek (P : Prop) : P → P := by
  sorry

variable (P Q R : Prop)

theorem tranzitivnost : (P → Q) → (Q → R) → (P → R) := by
  sorry

theorem ali_komutativnost : P ∨ Q → Q ∨ P := by
  sorry

theorem in_komutativnost : P ∧ Q → Q ∧ P := by
  sorry

theorem modus_tollens : (P → Q) → ¬Q → ¬P := by
  sorry

theorem plus_nic {m : Nat} : m + 0 = m := by
  sorry

theorem nic_plus {n : Nat} : 0 + n = n := by
  sorry

theorem plus_asociativnost {k m n : Nat} : (k + m) + n = k + (m + n) := by
  sorry

theorem paradoks_brivca {Č : Type} {B : Č → Č → Prop} :
  ¬ (∃ (b : Č), ∀ (č : Č), B b č ↔ ¬ B č č) :=
  by
    sorry

theorem paradoks_pivca {G : Type} {P : G → Prop} :
  (g : G) → ∃ (p : G), (P p → ∀ (x : G), P x) :=
  by
    sorry
