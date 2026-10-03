.PHONY: release-linux test-release-sidecars

release-linux:
	tools/build_cligen_release.sh

test-release-sidecars:
	pytest -q test/test_release_sidecar.py
