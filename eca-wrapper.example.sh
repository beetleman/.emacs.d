#!/usr/bin/env bash
#
# eca-wrapper.example.sh — pass-through wrapper for the eca server.
#
# Contract, relied on by `eca-process-wrapper-function' in init.el:
#
#     wrapper [--roots DIR ...] -- COMMAND [ARG ...]
#
#   --roots  workspace roots reported by the client, one absolute directory per
#            value, possibly repeated, possibly absent.
#   --       everything after it is the command, verbatim; exec it with no
#            shell in between.
#

set -euo pipefail

die() {
  printf 'eca-wrapper: %s\n' "$*" >&2
  exit 127
}

roots=()
while (($#)); do
  case $1 in
    --roots)
      shift
      while (($#)) && [[ $1 != --* ]]; do
        roots+=("$1")
        shift
      done ;;
    --)
      shift
      break ;;
    *)
      die "unexpected argument: $1" ;;
  esac
done
cmd=("$@")
((${#cmd[@]})) || die 'no command given'

if [[ -n ${ECA_WRAPPER_DRY_RUN:-} ]]; then
  printf '%q ' "${cmd[@]}"
  printf '\n'
  exit 0
fi


exec "${cmd[@]}"
