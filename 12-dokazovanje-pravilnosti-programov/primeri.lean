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

def element : Seznam A -> A -> Bool := sorry

def stakni : Seznam A -> Seznam A -> Seznam A
  | .Prazen, ys => ys
  | .Sestavljen x xs, ys => .Sestavljen x (stakni xs ys)

infixl :65 " +++ " => stakni

def stakni' : Seznam A -> Seznam A -> Seznam A
  | _, _ => .Prazen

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
