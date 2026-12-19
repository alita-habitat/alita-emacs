.PHONY: check install-hooks
check:
	@set -eu; results=$$(mktemp /tmp/alita-results.XXXXXXXX); \
	trap 'rm -f "$$results"' EXIT; \
	ALITA_REPORT="$$results" sh test/install-regression.sh; \
	printf '%s\n' local-cache install-herdr missing-tree install-tree standalone \
	    first-start md-visit reuse rebuild reuse | diff -u - "$$results" || \
	    { echo 'FAIL missing or unexpected check phases' >&2; exit 1; }; \
	echo 'PASS all required phases'

install-hooks:
	@sh tools/install-hooks
