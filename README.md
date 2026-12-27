# spec-backend-quint

[Quint](https://quint.sh) backend for [`spec-protocol`](https://github.com/egao1980/spec-protocol): emits `.qnt` from a `defspec` and drives `quint typecheck / run / test / verify / compile` via `process-protocol`.

```lisp
(asdf:load-system "spec-backend-quint")            ; sets spec-protocol:*spec-backend*
(asdf:load-system "process-backend-uiop") (asdf:load-system "json-backend-jzon")
(spec-protocol:simulate 'bank :invariants '(no-negatives) :seed 1 :n-traces 2)
```

| Env | Purpose |
|-----|---------|
| `QUINT_BIN` | quint executable (default `quint` on PATH, `quint.cmd` too on Windows, where npm installs that); `npm install --prefix /tmp/quint-tool @informalsystems/quint` |
| `JAVA_HOME` | JDK ≥ 17 for `verify` (Apalache, `:checker :apalache`) and `compile :tlaplus`; `--backend tlc` uses Apalache's bundled TLC |

Tested with quint **0.32.0**, Apalache **0.56.1**, OpenJDK 27. Tests skip when quint / Java are absent.

On Windows `verify` (both checkers) and `compile :tlaplus` need an Apalache server already listening on port 8822: quint 0.32.0 itself fails to start `apalache-mc.bat` (`spawn EINVAL`). The other commands work with an npm-installed quint. `(verify-available-p)` says whether `verify` and `compile :tlaplus` can run here: quint and Java are there, and this is not Windows. Use it to skip a test; it does not look for a server.

Safety: every name written into the module (module, decls, fields, labels, `:as` strings) must be a Quint identifier (`[a-zA-Z_][a-zA-Z0-9_]*`), else `spec-emit-error`; docstrings become one `///` line each; the `.qnt` file is `<work dir>/<module>.qnt`. quint runs from an argument list (never a shell line), in its own process group, bounded by `:timeout` (`make-quint-backend`, default `*quint-timeout*` = 1800 s, NIL = none); past it the tree is killed and `spec-tool-error` is signalled. `(:raw …)` stays verbatim Quint by design.

Emitter notes: actions state only what changes, the frame condition `v' = v` is added per branch, in an order the emitter defines itself (the same text on every Lisp implementation, so a golden `.qnt` frozen on one matches on the others); annotated parameters get a return type (`(:returns T)` or `bool` for actions); runs live in the `:instance` module, which is the `--main`.

## License

MIT
