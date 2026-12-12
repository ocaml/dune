A module that imports another Rocq module is recompiled when the imported
.vo changes. A change to a proof alone changes only the opaque segment of the
.vo, which an importer does not read unless it asks for proof bodies. The
modules listed in (interface_deps ...) are recompiled only when the rest of
an imported .vo changes.

  $ make_rocq_project 3.26 0.14

  $ mkdir t u
  $ cat > t/dune <<EOF
  > (rocq.theory
  >  (name t))
  > EOF

  $ cat > t/a.v <<EOF
  > Axiom ax : True.
  > Lemma l : True.
  > Proof. exact I. Qed.
  > EOF

  $ cat > t/b.v <<EOF
  > From t Require Import a.
  > Definition b := l.
  > EOF

c reads the proof of l:

  $ cat > t/c.v <<EOF
  > From t Require Import a.
  > Print Assumptions l.
  > EOF

  $ dune build 2>&1
  Closed under the global context

Change only the proof of l:

  $ cat > t/a.v <<EOF
  > Axiom ax : True.
  > Lemma l : True.
  > Proof. exact ax. Qed.
  > EOF

Without (interface_deps ...), b is recompiled although nothing it reads has
changed:

  $ dune build ./t/b.vo --display short 2>&1
          rocq t/.t.theory.d
          rocq t/a.{glob,vo}
          rocq t/b.{glob,vo}

  $ dune build 2>&1
  Axioms:
  ax : True

Now let every module except c depend on the interfaces of the modules it
imports:

  $ cat > t/dune <<EOF
  > (rocq.theory
  >  (name t)
  >  (interface_deps :standard \ c))
  > EOF

  $ dune build 2>&1

The interface of a.vo lists its segments other than the opaque one:

  $ cut -d ' ' -f 1 _build/default/t/a.vo.iface
  version
  library
  summary
  vmlibrary

A change to the proof of l alone does not recompile b:

  $ cat > t/a.v <<EOF
  > Axiom ax : True.
  > Lemma l : True.
  > Proof. exact I. Qed.
  > EOF

  $ dune build ./t/b.vo --display short 2>&1
          rocq t/.t.theory.d
          rocq t/a.{glob,vo}

c is recompiled and sees the new proof:

  $ dune build ./t/c.vo --display short 2>&1
          rocq t/c.{glob,vo}
  Closed under the global context

A change to the statement of l recompiles b:

  $ cat > t/a.v <<EOF
  > Axiom ax : True.
  > Lemma l : True /\ True.
  > Proof. split; exact I. Qed.
  > EOF

  $ dune build ./t/b.vo --display short 2>&1
          rocq t/.t.theory.d
          rocq t/a.{glob,vo}
          rocq t/b.{glob,vo}

A theory that imports t, with (interface_deps ...), depends on the interfaces
of t's modules:

  $ cat > u/dune <<EOF
  > (rocq.theory
  >  (name u)
  >  (theories t)
  >  (interface_deps :standard))
  > EOF
  $ cat > u/d.v <<EOF
  > From t Require Import a.
  > Definition d := l.
  > EOF
  $ dune build 2>&1
  Closed under the global context

  $ cat > t/a.v <<EOF
  > Axiom ax : True.
  > Lemma l : True /\ True.
  > Proof. split; exact ax. Qed.
  > EOF

  $ dune build ./u/d.vo --display short 2>&1
          rocq t/.t.theory.d
          rocq t/a.{glob,vo}

A module whose output is checked against an expected file depends on the
full .vo files it imports, since its output may print proof bodies:

  $ cat > u/e.v <<EOF
  > From t Require Import a.
  > Print Assumptions l.
  > EOF
  $ cat > u/e.expected <<EOF
  > Axioms:
  > ax : True
  > EOF
  $ dune build @u/runtest 2>&1

  $ cat > t/a.v <<EOF
  > Axiom ax : True.
  > Lemma l : True /\ True.
  > Proof. split; exact I. Qed.
  > EOF

  $ dune build @u/runtest 2>&1
  File "u/e.expected", line 1, characters 0-0:
  --- u/e.expected
  +++ u/e.output
  @@ -1,2 +1 @@
  -Axioms:
  -ax : True
  +Closed under the global context
  [1]
