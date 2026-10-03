#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
SOURCE_DIR="${ROOT_DIR}/cligen532"
COMPILER="${COMPILER:-/usr/bin/gfortran}"
RELEASE_LABEL="${RELEASE_LABEL:-$(git -C "${ROOT_DIR}" rev-parse --short=12 HEAD)}"
OPT_OUTPUT_DIR="${OPT_OUTPUT_DIR:-${ROOT_DIR}/release/linux/gfortran}"
BACKTRACE_OUTPUT_DIR="${BACKTRACE_OUTPUT_DIR:-${ROOT_DIR}/release/linux/gfortran_debug}"
OPT_FLAGS="${OPT_FLAGS:--c -O3 -march=x86-64 -funroll-loops -fno-math-errno -fno-trapping-math -fno-signaling-nans -ffinite-math-only -fno-protect-parens -fno-stack-protector}"
BACKTRACE_FLAGS="${BACKTRACE_FLAGS:--c -g -O0}"
OPT_LINK_FLAGS="${OPT_LINK_FLAGS:-}"
BACKTRACE_LINK_FLAGS="${BACKTRACE_LINK_FLAGS:--g -fbacktrace}"
SIGNING_KEY="${SIGNING_KEY:-}"
REQUIRE_SIGNATURE="${REQUIRE_SIGNATURE:-0}"
ALLOW_DIRTY_SOURCES="${ALLOW_DIRTY_SOURCES:-0}"
EXPECTED_ELF_INTERPRETER="${EXPECTED_ELF_INTERPRETER:-/lib64/ld-linux-x86-64.so.2}"

if [[ ! -x "${COMPILER}" ]]; then
  echo "error: compiler not executable: ${COMPILER}" >&2
  exit 1
fi

BUILD_DIR="$(mktemp -d /tmp/cligen-release.XXXXXX)"
trap 'find "${BUILD_DIR}" -type f -delete; find "${BUILD_DIR}" -depth -type d -empty -delete' EXIT

mkdir -p "${BUILD_DIR}/cligen532" "${OPT_OUTPUT_DIR}" "${BACKTRACE_OUTPUT_DIR}"
cp "${SOURCE_DIR}"/*.f "${SOURCE_DIR}"/*.inc "${SOURCE_DIR}"/makefile "${BUILD_DIR}/cligen532/"

echo "Building CLIGEN release ${RELEASE_LABEL} with ${COMPILER}"
make -C "${BUILD_DIR}/cligen532" clean
make -C "${BUILD_DIR}/cligen532" all \
  FC="${COMPILER}" LINKER="${COMPILER}" \
  FFLAGS_OPT="${OPT_FLAGS}" FFLAGS_BACKTRACE="${BACKTRACE_FLAGS}" \
  LDFLAGS_OPT="${OPT_LINK_FLAGS}" LDFLAGS_BACKTRACE="${BACKTRACE_LINK_FLAGS}"

OPT_BINARY="${OPT_OUTPUT_DIR}/cligen532"
BACKTRACE_BINARY="${BACKTRACE_OUTPUT_DIR}/cligen532_backtrace"
install -m 0755 "${BUILD_DIR}/cligen532/cligen532" "${OPT_BINARY}"
install -m 0755 "${BUILD_DIR}/cligen532/cligen532_backtrace" "${BACKTRACE_BINARY}"

COMMON_ARGS=(
  --release-label "${RELEASE_LABEL}"
  --source-root "${ROOT_DIR}"
  --compiler "${COMPILER}"
  --built-utc "$(date -u +%Y-%m-%dT%H:%M:%SZ)"
  --build-command "tools/build_cligen_release.sh"
)

add_flags() {
  local kind="$1"
  local value="$2"
  local -n destination="$3"
  read -r -a split_flags <<<"${value}"
  for flag in "${split_flags[@]}"; do
    destination+=("--${kind}-flag=${flag}")
  done
}

OPT_ARGS=("${COMMON_ARGS[@]}")
add_flags compile "${OPT_FLAGS}" OPT_ARGS
add_flags link "${OPT_LINK_FLAGS}" OPT_ARGS
BACKTRACE_ARGS=("${COMMON_ARGS[@]}")
add_flags compile "${BACKTRACE_FLAGS}" BACKTRACE_ARGS
add_flags link "${BACKTRACE_LINK_FLAGS}" BACKTRACE_ARGS

VALIDATE_SOURCE_ARGS=(--require-clean-source)
if [[ "${ALLOW_DIRTY_SOURCES}" == "1" ]]; then
  OPT_ARGS+=(--allow-dirty-sources)
  BACKTRACE_ARGS+=(--allow-dirty-sources)
  VALIDATE_SOURCE_ARGS=()
fi

python3 "${ROOT_DIR}/tools/generate_release_sidecar.py" \
  --binary "${OPT_BINARY}" --binary-role optimized "${OPT_ARGS[@]}"
python3 "${ROOT_DIR}/tools/generate_release_sidecar.py" \
  --binary "${BACKTRACE_BINARY}" --binary-role backtrace "${BACKTRACE_ARGS[@]}"

python3 "${ROOT_DIR}/tools/validate_release_sidecar.py" \
  --sidecar "${OPT_BINARY}.json" --binary "${OPT_BINARY}" \
  --source-root "${ROOT_DIR}" --expect-release-label "${RELEASE_LABEL}" \
  --expect-binary-role optimized --compiler "${COMPILER}" \
  --expect-elf-interpreter "${EXPECTED_ELF_INTERPRETER}" \
  "${VALIDATE_SOURCE_ARGS[@]}"
python3 "${ROOT_DIR}/tools/validate_release_sidecar.py" \
  --sidecar "${BACKTRACE_BINARY}.json" --binary "${BACKTRACE_BINARY}" \
  --source-root "${ROOT_DIR}" --expect-release-label "${RELEASE_LABEL}" \
  --expect-binary-role backtrace --compiler "${COMPILER}" \
  --expect-elf-interpreter "${EXPECTED_ELF_INTERPRETER}" \
  "${VALIDATE_SOURCE_ARGS[@]}"

if [[ -n "${SIGNING_KEY}" ]]; then
  command -v gpg >/dev/null || { echo "error: gpg is required for signing" >&2; exit 1; }
  for sidecar in "${OPT_BINARY}.json" "${BACKTRACE_BINARY}.json"; do
    gpg --batch --yes --armor --detach-sign --local-user "${SIGNING_KEY}" \
      --output "${sidecar}.asc" "${sidecar}"
    gpg --verify "${sidecar}.asc" "${sidecar}"
  done
elif [[ "${REQUIRE_SIGNATURE}" == "1" ]]; then
  echo "error: REQUIRE_SIGNATURE=1 but SIGNING_KEY is unset" >&2
  exit 1
fi

sha256sum "${OPT_BINARY}" "${OPT_BINARY}.json" \
  "${BACKTRACE_BINARY}" "${BACKTRACE_BINARY}.json"
