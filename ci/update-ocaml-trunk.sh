#!/usr/bin/env bash
set -euo pipefail

nix flake update ocaml-trunk >&2
jq -er '.nodes."ocaml-trunk".locked.rev[:12]' flake.lock
