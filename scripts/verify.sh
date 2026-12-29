#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

QUICK=0
FMT_CHANGED=0
FMT_FILES=()
PKGS=()
DUNE_RETRY_SLEEP="${VERIFY_DUNE_RETRY_SLEEP:-2}"

validate_pkg() {
  case "$1" in
    core|goldfish|pod|refine|rules|table|table_server)
      return 0
      ;;
    *)
      echo "Invalid --pkg value: '$1' (expected one of: core, goldfish, pod, refine, rules, table, table_server)" >&2
      exit 2
      ;;
  esac
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --quick)
      QUICK=1
      ;;
    --fmt-changed)
      FMT_CHANGED=1
      ;;
    --fmt-file)
      if [[ $# -lt 2 || -z "$2" ]]; then
        echo "Option --fmt-file requires a file path argument" >&2
        exit 2
      fi
      FMT_FILES+=("$2")
      shift
      ;;
    --pkg)
      if [[ $# -lt 2 || -z "$2" ]]; then
        echo "Option --pkg requires a package name argument (e.g. rules, pod, table)" >&2
        exit 2
      fi
      validate_pkg "$2"
      PKGS+=("$2")
      shift
      ;;
    -h|--help)
      cat <<'EOF'
Usage: scripts/verify.sh [--quick] [--fmt-changed] [--fmt-file <path>]... [--pkg <pkg>]...

Local-only verification runner for Quadrille.
  --quick            Skip full `dune runtest` and web production bundle (keep invariant
                     check, `dune build @check`, `test/rules/boundaries`, wire
                     fixture drift check, TS typecheck, and Node protocol
                     contract tests).
  --fmt-changed      Check ocamlformat on newly added .ml/.mli files (relative to
                     HEAD plus untracked files). Modified legacy files are skipped
                     while `(formatting disabled)` is active in dune-project.
  --fmt-file <path>  Check ocamlformat on a specific .ml/.mli file (repeatable).
  --pkg <pkg>        Scope `dune runtest` to `test/<pkg>` (repeatable; allowed:
                     core, goldfish, pod, refine, rules, table, table_server) and
                     skip web production bundle. When combined with `--quick`,
                     `test/rules/boundaries` is also retained.
EOF
      exit 0
      ;;
    *)
      echo "Unknown option: $1" >&2
      exit 2
      ;;
  esac
  shift
done

VERIFY_TMPDIR="$(mktemp -d)"
MY_PGID="$(python3 -c 'import os, sys; print(os.getpgid(int(sys.argv[1])))' "$$")"
OCAML_PID=""
WEB_PID=""

PGRP_LAUNCHER='import os, sys; os.setpgrp(); os.execvp(sys.argv[1], sys.argv[1:])'

stop_workers() {
  local raw_pids=()
  local pid
  [[ -n "$OCAML_PID" ]] && raw_pids+=("$OCAML_PID")
  [[ -n "$WEB_PID" ]] && raw_pids+=("$WEB_PID")
  for pid in $(jobs -p 2>/dev/null || true); do
    [[ -n "$pid" ]] && raw_pids+=("$pid")
  done

  if [[ "${#raw_pids[@]}" -eq 0 ]]; then
    return 0
  fi

  local pids=()
  while IFS= read -r pid; do
    [[ -n "$pid" ]] && pids+=("$pid")
  done < <(printf '%s\n' "${raw_pids[@]}" | sort -u)

  if [[ "${#pids[@]}" -eq 0 ]]; then
    return 0
  fi

  for pid in "${pids[@]}"; do
    if [[ -n "$MY_PGID" && "$pid" != "$MY_PGID" ]]; then
      kill -TERM -"$pid" 2>/dev/null || true
    fi
    kill -TERM "$pid" 2>/dev/null || true
  done

  # Poll briefly so any worker mid-setpgrp() or catching SIGTERM gets terminated,
  # then escalate to SIGKILL on any surviving isolated process group.
  local attempt=0
  while [[ "$attempt" -lt 10 ]]; do
    local any_alive=0
    for pid in "${pids[@]}"; do
      if [[ -n "$MY_PGID" && "$pid" != "$MY_PGID" ]] && kill -0 -"$pid" 2>/dev/null; then
        any_alive=1
        kill -TERM -"$pid" 2>/dev/null || true
      elif kill -0 "$pid" 2>/dev/null; then
        any_alive=1
      fi
    done
    [[ "$any_alive" -eq 0 ]] && break
    sleep 0.05
    attempt=$((attempt + 1))
  done

  for pid in "${pids[@]}"; do
    if [[ -n "$MY_PGID" && "$pid" != "$MY_PGID" ]]; then
      kill -KILL -"$pid" 2>/dev/null || true
    fi
    kill -KILL "$pid" 2>/dev/null || true
  done
  for pid in "${pids[@]}"; do
    wait "$pid" 2>/dev/null || true
  done
}

cleanup() {
  rm -rf "$VERIFY_TMPDIR"
}

on_signal() {
  local sig="$1"
  trap - EXIT
  trap '' INT TERM
  stop_workers
  cleanup
  if [[ "$sig" == "INT" ]]; then
    exit 130
  fi
  exit 143
}

trap cleanup EXIT
trap 'on_signal INT' INT
trap 'on_signal TERM' TERM

step() {
  printf '\n==> %s\n' "$1"
}

DUNE_LOCK_PATTERN='^(Error: )?(A running dune \(pid: [0-9]+\) instance has locked the build directory|Server returned error: Build requests require a watch-mode server|Another instance of dune is already running)'

run_dune() {
  local attempt=1
  local max_attempts=5
  local dune_log
  dune_log="$(mktemp "$VERIFY_TMPDIR/dune.XXXXXX")"
  while true; do
    local rc=0
    opam exec --switch=oxcaml -- dune "$@" >"$dune_log" 2>&1 || rc=$?
    if [[ "$rc" -eq 0 ]]; then
      cat "$dune_log"
      rm -f "$dune_log"
      return 0
    fi
    if [[ "$attempt" -lt "$max_attempts" ]] && grep -Eq "$DUNE_LOCK_PATTERN" "$dune_log"; then
      echo "Dune build lock contention (attempt ${attempt}/${max_attempts}); retrying in ${DUNE_RETRY_SLEEP}s..." >&2
      sleep "$DUNE_RETRY_SLEEP"
      attempt=$((attempt + 1))
    else
      cat "$dune_log" >&2
      rm -f "$dune_log"
      return "$rc"
    fi
  done
}

step "1. Repository invariants"
python3 tools/check_repo_invariants.py

step "2. OCaml typecheck & wire fixture generator build"
run_dune build @check test/table_server/gen_wire_fixtures.exe

step "3. Wire fixture drift check"
_build/default/test/table_server/gen_wire_fixtures.exe \
  --check web/src/__tests__/ocaml_wire_fixtures.generated.ts

if [[ "$FMT_CHANGED" -eq 1 || "${#FMT_FILES[@]}" -gt 0 ]]; then
  step "4. OCamlformat check on new/specified .ml/.mli files"
  raw_fmt_targets=()
  if [[ "$FMT_CHANGED" -eq 1 ]]; then
    while IFS= read -r file; do
      [[ -n "$file" && -f "$file" ]] && raw_fmt_targets+=("$file")
    done < <(
      {
        git diff --name-only --diff-filter=A HEAD -- '*.ml' '*.mli'
        git ls-files --others --exclude-standard -- '*.ml' '*.mli'
      } | sort -u
    )
  fi
  if [[ "${#FMT_FILES[@]}" -gt 0 ]]; then
    for file in "${FMT_FILES[@]}"; do
      if [[ ! -f "$file" ]]; then
        echo "FAIL: --fmt-file target does not exist: $file" >&2
        exit 1
      fi
      raw_fmt_targets+=("$file")
    done
  fi

  fmt_targets=()
  if [[ "${#raw_fmt_targets[@]}" -gt 0 ]]; then
    while IFS= read -r file; do
      [[ -n "$file" ]] && fmt_targets+=("$file")
    done < <(printf '%s\n' "${raw_fmt_targets[@]}" | sort -u)
  fi

  if [[ "${#fmt_targets[@]}" -gt 0 ]]; then
    fmt_failed=0
    for file in "${fmt_targets[@]}"; do
      if ! opam exec --switch=oxcaml -- ocamlformat --check "$file"; then
        echo "FAIL: ocamlformat check failed on $file (run: opam exec --switch=oxcaml -- ocamlformat --inplace $file)" >&2
        fmt_failed=1
      fi
    done
    if [[ "$fmt_failed" -ne 0 ]]; then
      exit 1
    fi
    echo "OCamlformat passed on ${#fmt_targets[@]} file(s):"
    for file in "${fmt_targets[@]}"; do
      echo "  - $file"
    done
  else
    echo "No newly added .ml/.mli files to check (modified legacy files are skipped; use --fmt-file <path> to check a specific file)."
  fi
fi

# Step 2 already built gen_wire_fixtures.exe, so web checks and OCaml tests are
# independent and can overlap cleanly to reduce wall-clock verification time.
OCAML_LOG="$VERIFY_TMPDIR/ocaml.log"
WEB_LOG="$VERIFY_TMPDIR/web.log"

if [[ "${#PKGS[@]}" -gt 0 && "$QUICK" -eq 1 ]]; then
  OCAML_STEP_LABEL="5. Scoped OCaml tests (${PKGS[*]} + rules/boundaries)"
elif [[ "${#PKGS[@]}" -gt 0 ]]; then
  OCAML_STEP_LABEL="5. Scoped OCaml tests (${PKGS[*]})"
elif [[ "$QUICK" -eq 0 ]]; then
  OCAML_STEP_LABEL="5. OCaml test suite (dune runtest)"
else
  OCAML_STEP_LABEL="5. Rules engine AST & type boundaries (test/rules/boundaries)"
fi

OCAML_TARGETS=()
if [[ "${#PKGS[@]}" -gt 0 ]]; then
  has_rules=0
  for pkg in "${PKGS[@]}"; do
    OCAML_TARGETS+=("test/${pkg}")
    [[ "$pkg" == "rules" ]] && has_rules=1
  done
  if [[ "$QUICK" -eq 1 && "$has_rules" -eq 0 ]]; then
    OCAML_TARGETS+=("test/rules/boundaries")
  fi
elif [[ "$QUICK" -eq 1 ]]; then
  OCAML_TARGETS+=("test/rules/boundaries")
fi

WEB_BUILD_BUNDLE=0
if [[ "$QUICK" -eq 0 && "${#PKGS[@]}" -eq 0 ]]; then
  WEB_BUILD_BUNDLE=1
fi

export VERIFY_TMPDIR DUNE_RETRY_SLEEP DUNE_LOCK_PATTERN
export -f run_dune

step "5 & 6. Running OCaml tests and Web frontend verification in parallel"
if [[ "${#OCAML_TARGETS[@]}" -gt 0 ]]; then
  python3 -c "$PGRP_LAUNCHER" bash -euo pipefail -c 'run_dune runtest "$@"' _ "${OCAML_TARGETS[@]}" >"$OCAML_LOG" 2>&1 &
else
  python3 -c "$PGRP_LAUNCHER" bash -euo pipefail -c 'run_dune runtest' >"$OCAML_LOG" 2>&1 &
fi
OCAML_PID=$!

python3 -c "$PGRP_LAUNCHER" bash -euo pipefail -c '
  cd "$1"
  if [[ ! -d node_modules ]]; then
    npm ci --prefer-offline || npm ci
  fi
  npm run typecheck
  npm test
  if [[ "$2" -eq 1 ]]; then
    # Typecheck already passed above; run Vite bundle directly instead of a second tsc pass.
    npm run build:bundle
  fi
' _ "$ROOT_DIR/web" "$WEB_BUILD_BUNDLE" >"$WEB_LOG" 2>&1 &
WEB_PID=$!

OCAML_RC=0
WEB_RC=0
wait "$OCAML_PID" || OCAML_RC=$?
OCAML_PID=""
wait "$WEB_PID" || WEB_RC=$?
WEB_PID=""

step "$OCAML_STEP_LABEL"
cat "$OCAML_LOG"

step "6. Web frontend verification"
cat "$WEB_LOG"

if [[ "$OCAML_RC" -ne 0 || "$WEB_RC" -ne 0 ]]; then
  exit 1
fi

printf '\nAll verification checks passed.\n'
