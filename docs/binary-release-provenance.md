# Binary Release Provenance

CLIGEN Linux releases use an adjacent JSON sidecar for each binary:

```text
cligen532
cligen532.json
cligen532_backtrace
cligen532_backtrace.json
```

The design follows the WEPP release-sidecar pattern while binding more of the
build to cryptographic identities. The sidecar schema is
`cligen-binary-provenance-v1`.

## What the sidecar proves

Each sidecar records:

- the binary name, role, byte size, SHA-256 digest, detected format, CLIGEN
  version, and ELF build ID/interpreter when available;
- the source repository URL, Git commit, Git tree, and whether the scoped build
  inputs were dirty;
- a path, size, and SHA-256 digest for `cligen.f`, every included `.inc` file,
  and the build makefile;
- a canonical SHA-256 digest over that complete source-file manifest;
- the compiler path, compiler executable SHA-256, compiler version, exact
  compile/link flags, build command, host platform, and UTC build time.

The binary digest detects any change to the executable. The source manifest
binds the binary claim to the exact source bytes, including an explicitly
allowed dirty tree. The Git commit and tree provide the corresponding codebase
identity when the inputs are committed.

A hash does not identify who published an artifact. Authentic publisher
provenance requires a signature over the sidecar, as described below.

## Automated release build

From the repository root, run:

```bash
RELEASE_LABEL=5.323-k10.1 tools/build_cligen_release.sh
```

The script:

1. copies the source inputs into a disposable directory;
2. builds optimized and backtrace binaries without changing checkout objects;
3. installs them under `release/linux/gfortran/` and
   `release/linux/gfortran_debug/`;
4. generates both sidecars;
5. recomputes and validates all binary and source hashes; and
6. prints SHA-256 digests for the four release artifacts.

The default release label is the 12-character Git commit and the default Linux
release compiler is `/usr/bin/gfortran`. The validator requires the standard
`/lib64/ld-linux-x86-64.so.2` interpreter by default, preventing accidental
release of a host-specific Homebrew-linked executable. Override the compiler,
interpreter policy, and flags with `COMPILER`, `EXPECTED_ELF_INTERPRETER`,
`OPT_FLAGS`, `BACKTRACE_FLAGS`,
`OPT_LINK_FLAGS`, and `BACKTRACE_LINK_FLAGS`. Override output locations with
`OPT_OUTPUT_DIR` and `BACKTRACE_OUTPUT_DIR` for CI or a dry run.

The release build rejects modified source inputs by default. For development
testing only, `ALLOW_DIRTY_SOURCES=1` permits the build and records the dirty
entries and exact source hashes in the sidecar. Public releases should always
use committed inputs.

## Validation

Validate a downloaded binary against its sidecar alone:

```bash
python3 tools/validate_release_sidecar.py \
  --sidecar cligen532.json \
  --binary cligen532
```

When the source checkout is also available, verify every source input and
require a clean-source claim:

```bash
python3 tools/validate_release_sidecar.py \
  --sidecar release/linux/gfortran/cligen532.json \
  --binary release/linux/gfortran/cligen532 \
  --source-root . \
  --compiler /usr/bin/gfortran \
  --expect-elf-interpreter /lib64/ld-linux-x86-64.so.2 \
  --require-clean-source
```

The validator fails if the binary, sidecar manifest, or any source input does
not match its recorded size and SHA-256 digest.

## Optional authenticated signatures

Set a GPG signing key when building:

```bash
RELEASE_LABEL=5.323-k10.1 \
SIGNING_KEY=release@example.org \
REQUIRE_SIGNATURE=1 \
tools/build_cligen_release.sh
```

This creates armored detached signatures named `cligen532.json.asc` and
`cligen532_backtrace.json.asc` and immediately verifies them. Consumers verify
both layers:

```bash
gpg --verify cligen532.json.asc cligen532.json
python3 tools/validate_release_sidecar.py \
  --sidecar cligen532.json \
  --binary cligen532
```

The GPG signature authenticates the sidecar publisher. The validated sidecar
then cryptographically binds the publisher's statement to the binary and exact
source inputs. Release signing keys and trust policy must be managed outside
this repository.

## CI automation

The Linux GitLab build calls the same release script with the pipeline commit
as `RELEASE_LABEL` and publishes both binaries and sidecars as job artifacts.
Tagged pipelines can use the Git tag as the label. CI intentionally does not
sign artifacts unless protected signing credentials and an explicit signing
policy are configured.

Contract coverage is in `test/test_release_sidecar.py` and verifies successful
generation plus rejection of binary tampering, source tampering, and dirty
release inputs.
