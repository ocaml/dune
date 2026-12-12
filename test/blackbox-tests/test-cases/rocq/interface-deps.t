A module that imports another Rocq module is recompiled when the imported
.vo changes. A change to a proof alone changes only the opaque segment of the
.vo, which an importer does not read unless it asks for proof bodies.

  $ make_rocq_project 3.26 0.14

  $ cat > dune <<EOF
  > (rocq.theory
  >  (name t))
  > EOF

  $ cat > a.v <<EOF
  > Axiom ax : True.
  > Lemma l : True.
  > Proof. exact I. Qed.
  > EOF

  $ cat > b.v <<EOF
  > From t Require Import a.
  > Definition b := l.
  > EOF

c reads the proof of l:

  $ cat > c.v <<EOF
  > From t Require Import a.
  > Print Assumptions l.
  > EOF

  $ dune build 2>&1
  Closed under the global context

Change only the proof of l:

  $ cat > a.v <<EOF
  > Axiom ax : True.
  > Lemma l : True.
  > Proof. exact ax. Qed.
  > EOF

b is recompiled although nothing it reads has changed:

  $ dune build ./b.vo --display short 2>&1
          rocq .t.theory.d
          rocq a.{glob,vo}
          rocq b.{glob,vo}

c is recompiled and sees the new proof:

  $ dune build ./c.vo --display short 2>&1
          rocq c.{glob,vo}
  Axioms:
  ax : True
