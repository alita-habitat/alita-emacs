#!/bin/sh
# Re-enter with only the tool locations, even for standalone invocations.
set -eu
if [ "${1-}" != --clean ]; then
    exec env -i ALITA_REPORT="${ALITA_REPORT-}" PATH="$PATH" EMACS="${EMACS:-emacs}" HERDR_HC="${HERDR_HC:-hc}" sh "$0" --clean "$@"
fi
shift
case $# in
    0|2) ;;
    *) echo "Usage: $0 [HERDR_REPO FILE_TREE_REPO]" >&2; exit 2 ;;
esac
phase=dependencies
root=$(mktemp -d /tmp/alita-install.XXXXXXXX)
cleanup() {
    if [ "$?" != 0 ]; then echo "FAIL $phase" >&2; fi
    if [ -n "${configured-}" ]; then
        run "$configured" cleanup "$hc" server stop --json >/dev/null 2>&1 || :
    fi
    rm -rf "$root"
}
trap cleanup EXIT
trap 'exit 1' INT TERM HUP
export HOME="$root" TMPDIR="$root" GIT_CONFIG_NOSYSTEM=1 GIT_TERMINAL_PROMPT=0
config=$(cd "$(dirname "$0")/.." && pwd -P)
for tool in "$EMACS" "$HERDR_HC" git python3; do
    command -v "$tool" >/dev/null || { echo "Missing $tool" >&2; exit 1; }
done
emacs=$(command -v "$EMACS")
hc=$(command -v "$HERDR_HC")
test "$("$hc" --version)" = "hc 0.1.23" || { echo "Need hc 0.1.23" >&2; exit 1; }
test "$("$emacs" -Q --batch --eval '(when (native-comp-available-p) (princ emacs-version))')" = 31.1 ||
    { echo "Need Emacs 31.1 with native compilation" >&2; exit 1; }
echo "PASS dependencies"
phase=snapshot
python3 - "$config" "$root/config" <<'PYTHON'
from pathlib import Path
import shutil, sys
shutil.copytree(sys.argv[1], sys.argv[2], symlinks=True,
                ignore=shutil.ignore_patterns(".git", "user-lisp", "package-sources.el",
                                              "eln-cache", "*.elc", "*.eln", "*~"))
# Match the staged exporter: only regular files and directories.
for path in Path(sys.argv[2]).rglob("*"):
    if path.is_symlink():
        sys.exit(f"Unsupported snapshot symlink: {path}")
PYTHON
probe="$root/config/test/install-regression.el"

run() {
    test_home=$1
    action=$2
    shift 2
    mkdir -p "$test_home" "$test_home/runtime"
    chmod 700 "$test_home/runtime"
    (cd "$test_home" && env -i PATH="$PATH" HOME="$test_home" TMPDIR="$root" \
        XDG_RUNTIME_DIR="$test_home/runtime" HC_SOCKET="$test_home/hc.sock" \
        HC_SESSION=install-regression HC_LAUNCHD_DIRECT=1 SHELL=/bin/sh \
        GIT_CONFIG_NOSYSTEM=1 GIT_TERMINAL_PROMPT=0 ALITA_RESULTS="$root/results" \
        HERDR_HC="$hc" ALITA_INSTALL_ACTION="$action" \
        ALITA_HERDR_URL="file://$root/herdr" ALITA_TREE_URL="file://$root/tree" \
        ALITA_HERDR_REV="$herdr_rev" ALITA_TREE_REV="$tree_rev" "$@")
}

herdr_rev=8de3c2882405745ec1caf84283a5e692c0f3a75e
tree_rev=84e2ef3e7ee1819d7d0c301fbe8efbcfe3ebb063
phase=local-cache
run "$root/cache" local-cache "$emacs" -Q --batch -L "$root/config/core" \
    -l "$root/config/test/strict-ert.el" -l "$root/config/test/local-cache-tests.el" \
    -L "$root/config/test" -l md-layout-tests \
    --eval '(let ((default-directory
                   (expand-file-name "../" (file-name-directory (locate-library "md-layout-tests")))))
              (alita-check-run
               (quote (alita-local-cache-publishes-complete-plugin-versions
                       alita-local-cache-loads-native-code-built-before-byte-code
                       md-layout-tree md-layout-controls md-layout-cold-open
                       obs-review-process-boundary))))'
test "$(cat "$root/results")" = local-cache
echo "PASS $phase"

phase=plugins
git clone -q --no-local -- "${1:-https://github.com/alita-habitat/alita-herdr.git}" "$root/herdr"
git clone -q --no-local -- "${2:-https://github.com/alita-habitat/alita-file-tree.git}" "$root/tree"
if [ $# = 2 ]; then
    herdr_rev=$(git -C "$root/herdr" rev-parse HEAD)
    tree_rev=$(git -C "$root/tree" rev-parse HEAD)
fi
git -C "$root/herdr" checkout -q --detach "$herdr_rev"
git -C "$root/tree" checkout -q --detach "$tree_rev"
echo "PASS plugins $herdr_rev $tree_rev"

check_action() {
    phase=$2
    run "$1" "$phase" "$emacs" -Q --batch -l "$probe"
    echo "$phase" >> "$root/expected"
    diff -u "$root/expected" "$root/results"
    echo "PASS $phase"
}
echo local-cache > "$root/expected"
standalone="$root/standalone"
check_action "$standalone" install-herdr
check_action "$standalone" missing-tree
check_action "$standalone" install-tree
check_action "$standalone" standalone

configured="$root/configured"
mkdir "$configured"
mv "$root/config" "$configured/.emacs.d"
probe="$configured/.emacs.d/test/install-regression.el"
cat > "$configured/.emacs.d/package-sources.el" <<EOF
;;; package-sources.el -*- lexical-binding: t; -*-
(setq alita-startup-plugin-sources
      '((alita-file-tree :url "file://$root/tree" :lisp-dir "src" :rev "$tree_rev")
        (herdr-emacs :url "file://$root/herdr" :lisp-dir "src" :rev "$herdr_rev")))
EOF
check_action "$configured" first-start

# Cold UI visits need installed Markdown and both plugins, but no user parser.
phase=md-visit
mkdir -p "$root/visit/.local/bin"
parser="$root/visit/.local/bin/obsidian-parser"
cat > "$parser" <<'PARSER'
#!/bin/sh
while read -r request; do
    id=$(printf %s "$request" | /usr/bin/sed 's/.*"id": *\([0-9]*\).*/\1/')
    printf '{"id":%s,"nodes":[{"type":"paragraph","value":"Native visit","position":{"start":{"line":1,"offset":0}}}],"done":true}\n' "$id"
done
PARSER
chmod 700 "$parser"
config="$configured/.emacs.d"
elpa="$configured/.emacs.cache/elpa"
run "$root/visit" "$phase" "$emacs" -Q --batch \
    -L "$elpa/herdr-emacs/src" -L "$elpa/alita-file-tree/src" -L "$elpa"/markdown-mode-* \
    -L "$config/lang/md" -L "$config/ui/icons" -L "$config/ui/dashboard" \
    -L "$config/integrations/herdr" -l "$config/test/strict-ert.el" \
    -l "$config/test/md-visit-tests.el" \
    --eval "(alita-check-run '(md-visit-native md-visit-parser-discovery md-visit-cli))"
echo "$phase" >> "$root/expected"
diff -u "$root/expected" "$root/results"
echo "PASS $phase"

check_action "$configured" reuse
check_action "$configured" rebuild
check_action "$configured" reuse
phase=completion
if [ -n "$ALITA_REPORT" ]; then
    cat "$root/results" > "$ALITA_REPORT"
fi
