#!/bin/sh
# Fast negative controls. No downloads or changes to the invoking repository.
set -eu
# Do not inherit a parent worktree or alternate index in the fixture.
for name in $(git rev-parse --local-env-vars); do unset "$name"; done
src=$(pwd -P)
tmp=$(mktemp -d /tmp/alita-gates.XXXXXXXX)
trap 'rm -rf "$tmp"' EXIT
export HOME="$tmp" GIT_CONFIG_NOSYSTEM=1 LC_ALL=C
reject() {
    if "$@" >"$tmp/log" 2>&1; then
        echo "FAIL unexpectedly accepted $*" >&2
        exit 1
    fi
    echo "PASS rejected $*"
}
probe() {
    emacs -Q --batch -l "$src/test/strict-ert.el" --eval "$1" \
        --eval "(alita-check-run '(required))"
}
reject probe '(ignore)'
reject probe '(ert-deftest required () (ert-skip "intentional"))'
reject probe '(ert-deftest required () (should nil))'
reject probe '(ert-deftest required () (use-package simple :demand t :config (error "intentional regression")) (should (featurep (quote simple))))'
grep -q 'intentional regression' "$tmp/log"
reject probe '(ert-deftest required () (with-demoted-errors "Error in package--load-files-for-activation: %s" (error "activation regression")))'
grep -q 'activation regression' "$tmp/log"
reject probe '(ert-deftest required () (with-demoted-errors "Error loading autoloads: %s" (error "autoload regression")))'
grep -q 'autoload regression' "$tmp/log"
reject probe '(ert-deftest required ()
  (load-file "core/alita-core-ghostel.el")
  (provide (quote ghostel))
  (cl-letf (((symbol-function (quote ghostel-ensure-module))
             (lambda () (error "intentional provisioning failure"))))
    (alita-ghostel-ensure)))'
grep -q 'Startup errors:.*intentional provisioning failure' "$tmp/log"
probe '(ert-deftest required () (should t))'
# A minimal config must fail inside the callback, before package assertions.
mkdir -p "$tmp/.emacs.d"
touch "$tmp/.emacs.d/early-init.el"
for hook in after-init-hook emacs-startup-hook; do
    echo "(add-hook '$hook (lambda () (error \"intentional $hook failure\")))" > "$tmp/.emacs.d/init.el"
    reject env ALITA_INSTALL_ACTION=first-start emacs -Q --batch -l test/install-regression.el
    grep -q "intentional $hook failure" "$tmp/log"
done
reject make check EMACS=true
grep -q 'Need Emacs 31.1' "$tmp/log"
reject make check HERDR_HC=false
grep -q 'Need hc 0.1.23' "$tmp/log"

mkdir -p "$tmp/empty/test"
cp Makefile "$tmp/empty/"
echo 'exit 0' > "$tmp/empty/test/install-regression.sh"
reject make -C "$tmp/empty" check

grep -q 'FAIL missing' "$tmp/log"

# Exercise the actual cache entry point with a deliberately broken assertion.
mkdir "$tmp/broken"
cp -R Makefile core test "$tmp/broken/"
echo '(ert-deftest intentional-regression () (should nil))' >> "$tmp/broken/test/local-cache-tests.el"
echo '(error "outside snapshot")' > "$tmp/external.el"
ln -s "$tmp/external.el" "$tmp/broken/init.el"
reject make -C "$tmp/broken" check
grep -q 'FAIL snapshot' "$tmp/log"
rm "$tmp/broken/init.el"
reject make -C "$tmp/broken" check
grep -q 'FAILED.*intentional-regression' "$tmp/log"
grep -q 'FAIL local-cache' "$tmp/log"

mkdir "$tmp/repo"
cd "$tmp/repo"
git init -q --template=
git config user.name Fixture
git config user.email test@example.invalid
cp -R "$src/tools" .
printf 'check:\n\tgrep -qx good sample\n' > Makefile
echo good > sample
git add .
git init -q --template= "$tmp/other"
mkdir "$tmp/shared"
ln -s "$tmp/shared" "$tmp/other/.git/hooks"
ln -s "$tmp/shared" .git/hooks
reject sh tools/install-hooks
grep -q "Refusing symlinked hooks directory" "$tmp/log"
test ! -e "$tmp/other/.git/hooks/pre-commit"
rm .git/hooks
sh tools/install-hooks
sh tools/install-hooks
echo bad > sample
echo '$(error unstaged Makefile)' > Makefile
git commit -qm good
test "$(cat sample)" = bad
git show :Makefile > Makefile
git add sample
echo good > sample
before=$(git hash-object .git/index)
reject .git/hooks/pre-commit
test "$before" = "$(git hash-object .git/index)"
tree=$(git write-tree)
reject git commit -qm bad
test "$tree" = "$(git write-tree)"
test "$(cat sample)" = good
test "$(git show :sample)" = bad
git add sample
printf 'bad  \n' > spaces
git add spaces
reject git commit -qm whitespace
grep -q 'trailing whitespace' "$tmp/log"
echo custom > .git/hooks/pre-commit
reject sh tools/install-hooks
test "$(cat .git/hooks/pre-commit)" = custom
git config core.hooksPath custom
reject sh tools/install-hooks
test "$(git config core.hooksPath)" = custom
