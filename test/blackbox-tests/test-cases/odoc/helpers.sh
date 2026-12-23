odoc_detect_syntax() {
  if grep -q '>sig<' "$1"
  then
    echo it is ocaml
  elif grep -q '{ ... }' "$1"
  then
    echo it is reason
  else
    echo it is unknown
  fi
}
