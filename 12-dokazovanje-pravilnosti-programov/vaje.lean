-- Priprave na izomorfizme (dokazali jih bomo kasneje)

-- Za vaje so pomembne 1, 2, 5, 6
-- V pomoč naj bodo:
-- https://lean-lang.org/doc/reference/latest/Terms/Pattern-Matching/
-- https://lean-lang.org/doc/reference/latest/Terms/Functions/

def phi1 {A B : Type} : (A × B) → (B × A) :=
  sorry

def psi1 {A B : Type} : (B × A) → (A × B) :=
  sorry

-- A ⊕ B ≅ B ⊕ A

def phi2 {A B : Type} : (A ⊕ B) → (B ⊕ A) :=
  sorry

def psi2 {A B : Type} : (B ⊕ A) → (A ⊕ B) :=
  sorry

-- (A × B) × C ≅ A × (B × C)

def phi3 {A B C : Type} : ((A × B) × C) → (A × (B × C)) :=
  sorry

def psi3 {A B C : Type} : (A × (B × C)) → ((A × B) × C) :=
  sorry
-- (A ⊕ B) ⊕ C ≅ A ⊕ (B ⊕ C)

def phi4 {A B C : Type} : (A ⊕ (B ⊕ C)) → ((A ⊕ B) ⊕ C) :=
  sorry

def psi4 {A B C : Type} : ((A ⊕ B) ⊕ C) → (A ⊕ (B ⊕ C)) :=
  sorry

-- A × (B ⊕ C) ≅ (A × B) ⊕ (A × C)

def phi5 {A B C : Type} : (A × (B ⊕ C)) → ((A × B) ⊕ (A × C)) :=
  sorry

def psi5 {A B C : Type} : ((A × B) ⊕ (A × C)) → (A × (B ⊕ C)) :=
  sorry

-- (B ⊕ C) → A ≅ (B → A) × (C → A)

def phi6 {A B C : Type u} : ((B ⊕ C) → A) → ((B → A) × (C → A)) :=
  sorry

def psi6 {A B C : Type u} : ((B → A) × (C → A)) → ((B ⊕ C) → A) :=
  sorry

-- C → (A × B) ≅ (C → A) × (C → B)

def phi7 {A B C : Type u} : (C → (A × B)) → ((C → A) × (C → B)) :=
  sorry

def psi7 {A B C : Type u} : ((C → A) × (C → B)) → (C → (A × B)) :=
  sorry

--

inductive Seznam (A : Type) : Type where
  | Prazen : Seznam A
  | Sestavljen : A -> Seznam A -> Seznam A

def stakni : Seznam A -> Seznam A -> Seznam A
  | .Prazen, ys => ys
  | .Sestavljen x xs, ys => .Sestavljen x (stakni xs ys)

infixl :65 " +++ " => stakni

theorem stakni_assoc (xs ys zs : Seznam A) : (xs +++ ys) +++ zs = xs +++ (ys +++ zs) := by
  induction xs with
  | Prazen => rfl
  | Sestavljen x xs' ih => calc
      ((.Sestavljen x xs') +++ ys) +++ zs
      _ = (.Sestavljen x (xs' +++ ys)) +++ zs := rfl
      _ = .Sestavljen x ((xs' +++ ys) +++ zs) := rfl
      _ = .Sestavljen x (xs' +++ (ys +++ zs)) := by
        rewrite [ih]
        rfl
      _ = (.Sestavljen x xs') +++ (ys +++ zs) := rfl
