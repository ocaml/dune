Test `(substitute ...)` and `(when ...)` referencing workspace package
variables (`lib`, `share`, `version`, `dev`, `installed`, `enable`), as well
as variables for an absent package.

  $ make_dune_project 3.26
  $ cat >> dune-project <<EOF
  > (version 1.2.3)
  > (package (name myws))
  > EOF

  $ mkdir ws
  $ cat > ws/dune <<EOF
  > (install (section share) (package myws) (files data.txt))
  > EOF
  $ echo "ws-data" > ws/data.txt

  $ sources="$TMPDIR/ws_subst_sources"
  $ mkdir -p "$sources/mylock"
  $ cat > "$sources/mylock/info.txt.in" <<'EOF'
  > version=%{myws:version}%
  > dev=%{myws:dev}%
  > installed=%{myws:installed}%
  > enable=%{myws:enable}%
  > share=%{myws:share}%
  > absent_installed=%{absent:installed}%
  > absent_enable=%{absent:enable}%
  > EOF

  $ make_lockdir
  $ make_lockpkg mylock <<EOF
  > (version 0.0.1)
  > (depends myws)
  > (source (copy "$sources/mylock"))
  > (build
  >  (progn
  >   (substitute info.txt.in info.txt)
  >   (when %{pkg:myws:installed}
  >    (system "echo when_ws=ran >> info.txt"))
  >   (when %{pkg:absent:installed}
  >    (system "echo when_absent=ran >> info.txt"))))
  > (install
  >  (system "mkdir -p %{share}/mylock && cp info.txt %{share}/mylock/"))
  > EOF

  $ dune build _build/_private/default/.pkg/mylock/target
  $ cat _build/_private/default/.pkg/mylock/target/share/mylock/info.txt | censor
  version=1.2.3
  dev=true
  installed=true
  enable=enable
  share=$PWD/_build/_private/default/.packages/$DIGEST/share/myws
  absent_installed=false
  absent_enable=disable
  when_ws=ran
