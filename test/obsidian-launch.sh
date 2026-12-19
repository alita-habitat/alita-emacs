#!/bin/sh
# Run with ALITA_OBSIDIAN_PARSER pointing at a real local parser.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
parser=${ALITA_OBSIDIAN_PARSER:-"$root/../bin/obsidian-parser"}
test -x "$parser"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/emacs/tools" "$tmp/bin" "$tmp/vault/Gemini/Habitat/Emacs" "$tmp/vault/.obsidian"
ln -s "$root/lang" "$tmp/emacs/lang"
ln -s "$parser" "$tmp/bin/obsidian-parser"
cp "$root/tools/obsidian.el" "$tmp/emacs/tools/"
cd "$tmp"
printf '# Hello **world**\n' > 'other note.md'
cp 'other note.md' vault/Gemini/Habitat/Emacs/Emacs.md
cat > check.el <<'EOF'
;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(with-current-buffer (window-buffer)
  (cl-assert (derived-mode-p 'alita-obsidian-mode))
  (cl-assert (equal alita-obsidian-file (getenv "EXPECTED")))
  (cl-assert (not (find-buffer-visiting alita-obsidian-file)))
  (let ((limit (+ (float-time) 10)))
    (while (and (zerop (buffer-size)) (< (float-time) limit))
      (accept-process-output nil 0.02)))
  (cl-assert (and buffer-read-only (string-match-p "Hello world" (buffer-string))))
  (cl-assert (not (seq-some #'featurep '(markdown-mode eglot flymake alita-lang-md-edit)))))
EOF

# The launcher consumes all trailing arguments as note names.
check='(progn (load-file "emacs/tools/obsidian.el") (load-file "check.el"))'
unset ALITA_OBSIDIAN_PARSER
EXPECTED="$PWD/vault/Gemini/Habitat/Emacs/Emacs.md" emacs -Q --batch --eval "$check"
mv bin/obsidian-parser bin/custom-parser
ALITA_OBSIDIAN_PARSER="$PWD/bin/custom-parser" EXPECTED="$PWD/other note.md" \
  emacs -Q --batch --eval "$check" vault/Gemini/Habitat/Emacs/Emacs.md 'other note.md'
