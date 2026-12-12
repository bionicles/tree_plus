import Init
/-!
# Proofs and definitions
A theorem name in prose, append preservation, and a nested comment
/- theorem phantom : False := by sorry -/
-/
namespace Demo
-- TODO: check bounds
private def message : String := "end Fake /- theorem bogus -/"
def «quoted := name» (s : String := "--") : String := s
def tick' (c : Char := '"') : Char := c
inductive Choice
  | left
  | right

def Tree.left : List Nat → Nat
  | [] => 0
  | n :: _ => n

@[simp]
theorem Tree.left_cons (x : Nat) (xs : List Nat) :
    Tree.left (x :: xs) = x := rfl

private theorem agrees (x : Nat) :
    let y := x + 1
    y = Nat.succ x := by
  rfl

theorem singleton (v : Nat) :
    ([v] : List Nat).length = 1 := by
  have trivialFact : True := by trivial
  rfl

section
variable {α : Type}
class Pointed (α : Type) where
  point : α

instance : Pointed Nat where
  point := 0

example (x : α) : x = x := by rfl
axiom identical (x : α) : x = x
end

-- Like DriftZQCDNLQ.zqCdclStep_spec, the result itself is a match.
theorem next_spec (xs : List Nat) :
    match xs.find? (fun x => x == 0) with
    | none => True
    | some _ => True := by
  split <;> trivial

-- Like zqCdclRunSteps_add, the next outdented pipe begins the proof.
theorem step_spec :
    ∀ n : Nat,
      match n with
      | 0 => True
      | _ + 1 => True
  | 0 => trivial
  | _ + 1 => trivial

end Demo
