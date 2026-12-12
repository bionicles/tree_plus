-- Lean 4.36.0, excerpts of sat/drift/DriftCore.lean (working tree blob
-- d8a8cb3445513266be2c88322de3dd70a5e4f7e3), including the migrated List.mem_cons_self proof.
import Init
namespace Drift
set_option linter.unusedVariables false

/-! ### 1. Bit-Vectors over F_2^n and Bridge to `Toggle.W n` -/

abbrev Vec (n : Nat) := Fin n → Bool

def zeroVec (n : Nat) : Vec n := fun _ => false

def xorVec {n : Nat} (x y : Vec n) : Vec n := fun i => xor (x i) (y i)

def unitVec {n : Nat} (k : Fin n) : Vec n := fun i => decide (i = k)

theorem xorVec_comm {n : Nat} (x y : Vec n) : xorVec x y = xorVec y x := by
  funext i; unfold xorVec; cases x i <;> cases y i <;> rfl

theorem xorVec_assoc {n : Nat} (x y z : Vec n) :
    xorVec (xorVec x y) z = xorVec x (xorVec y z) := by
  funext i; unfold xorVec; cases x i <;> cases y i <;> cases z i <;> rfl

theorem xorVec_zero_right {n : Nat} (x : Vec n) : xorVec x (zeroVec n) = x := by
  funext i; unfold xorVec zeroVec; cases x i <;> rfl

/-- Bridge between `List Bool` assignments and `Toggle.W n`. -/
def getBit : List Bool → Nat → Bool
  | [], _ => false
  | b :: _, 0 => b
  | _ :: bs, i + 1 => getBit bs i

/-! ### 2. Discrete Directional Derivative & Cocycle Identity -/

def deriv {n : Nat} (f : Vec n → Bool) (d : Vec n) (x : Vec n) : Bool :=
  xor (f (xorVec x d)) (f x)

theorem deriv_xor {n : Nat} (f : Vec n → Bool) (u v x : Vec n) :
    deriv f (xorVec u v) x = xor (deriv f u x) (deriv f v (xorVec x u)) := by
  unfold deriv
  rw [xorVec_assoc]
  generalize f (xorVec x (xorVec u v)) = a
  generalize f (xorVec x u) = b
  generalize f x = c
  cases a <;> cases b <;> cases c <;> rfl

theorem f_xor_of_deriv_false {n : Nat} {f : Vec n → Bool} {d x : Vec n}
    (h : deriv f d x = false) : f (xorVec x d) = f x := by
  unfold deriv at h
  cases h1 : f (xorVec x d) <;> cases h2 : f x <;> rw [h1, h2] at h <;> cases h <;> rfl

/-! ### 3. Linear Span & Triangular Drift Systems -/

inductive InSpan {n : Nat} : List (Vec n) → Vec n → Prop where
  | zero : InSpan [] (zeroVec n)
  | cons (b : Bool) (d : Vec n) (ds : List (Vec n)) (v : Vec n)
      (hv : InSpan ds v) :
      InSpan (d :: ds) (if b then xorVec d v else v)

theorem inSpan_zero {n : Nat} : ∀ (ds : List (Vec n)), InSpan ds (zeroVec n)
  | [] => InSpan.zero
  | d :: ds => InSpan.cons false d ds (zeroVec n) (inSpan_zero ds)

theorem f_xor_of_inSpan_kernel {n : Nat} {f : Vec n → Bool} {ds : List (Vec n)} {h : Vec n}
    (hKer : ∀ d ∈ ds, ∀ x, deriv f d x = false)
    (hh : InSpan ds h) :
    ∀ x, f (xorVec x h) = f x := by
  induction hh with
  | zero => intro x; rw [xorVec_zero_right]
  | cons b d ds v hv ih =>
    intro x
    have hKerRest : ∀ d' ∈ ds, ∀ y, deriv f d' y = false :=
      fun d' hd' => hKer d' (List.mem_cons_of_mem d hd')
    cases b with
    | false => exact ih hKerRest x
    | true =>
      change f (xorVec x (xorVec d v)) = f x
      rw [← xorVec_assoc, ih hKerRest (xorVec x d)]
      exact f_xor_of_deriv_false (hKer d (List.mem_cons_self) x)

structure DriftStep (n : Nat) where
  constr : Vec n → Bool
  shift  : Vec n
end Drift
