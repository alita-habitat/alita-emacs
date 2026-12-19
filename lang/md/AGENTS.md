# Markdown module conventions

Name files and matching features after the directory path, starting with
`alita-lang-md-`. Register subdirectories in `alita-lang-md.el`. Prefix reader
functions with `alita-obsidian-`. Use public interfaces across modules.
Never access another module's private `--` symbols or create cycles.

- Route before creating a source buffer. Autoload `alita-obsidian-start` and
  `alita-obsidian-open`. The latter returns the reader buffer. Use the entry
  point's `alita-md-edit` to return to source. Never load edit from the reader.
- Edit and obsidian may use shared's `alita-md-vault-root` but cannot depend
  on each other. Shared handles paths, links and positions without depending
  on modes, rendering, processes or LSP.
- The obsidian entry depends only on mode. Mode can use navigation, render,
  document and service. Navigation can use document and service. Render can
  use only document. Service can use document and process. Document and
  process have no peer dependencies.

Run `make check` to verify static dependencies, cold startup and editing.
Cover new dynamic calls with runtime tests.
