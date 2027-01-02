Utf8 characters are handled for now, this is also related to the issue #9728

  $ dune format-dune-file <<EOF
  > ("Éﬀ ĎúÑȨ")
  > EOF
  ("Éﬀ ĎúÑȨ")

  $ dune format-dune-file <<EOF
  > (run foo %{bin:é})
  > EOF
  File "", line 1, characters 15-16:
  Error: The character '\195' is not allowed inside %{...} forms
  [1]

  $ dune format-dune-file <<EOF
  > (echo "hÉllo")
  > EOF
  (echo "hÉllo")

  $ dune format-dune-file <<EOF
  > (echo "É")
  > EOF
  (echo "É")

  $ dune format-dune-file <<EOF
  > (Écho "hello")
  > EOF
  File "", line 1, characters 1-2:
  Error: Invalid atom: contains non-ASCII character(s). Atoms must only contain
  ASCII characters.
  [1]

  $ bash -c "printf '(echo \"%b\")' '\xc0'"| dune format-dune-file
  (echo "\192")
  $ bash -c "printf '(echo \"%b\")' '\xf0'"| dune format-dune-file
  (echo "\240")

ASCII control characters must remain decimal-escaped rather than being emitted
as raw bytes (which also triggered an out-of-bounds read/write in
Escape.escape_to for 1-byte valid UTF-8 control characters):

  $ dune format-dune-file <<'EOF' | LC_ALL=C tr '\000\001\177' 'XYZ'
  > (echo "\000\001\127" "\"\000%{x}")
  > EOF
  (echo "\000\001\127" "\"\000%{x}")
