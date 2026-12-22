# css-backend-lass

[css-protocol](https://github.com/egao1980/css-protocol) backend for [LASS](https://codeberg.org/shinmera/LASS) (Shinmera, zlib; imported unmodified through cl-stack-systems). It compiles LASS S-expressions into the css-protocol model and adds the extensions of [classie](https://github.com/egao1980/classie), which it supersedes: CSS unit arithmetic, colour functions, `:let*`, `:include`, `ceil`, and an ASDF component that builds a `.css` at system load.

**Status:** 0.1.1 (slice H4h-0b-1): implemented; the Rove suite passes. Brief: [cl-stack/docs/capabilities/css.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/css.md).

## ASDF component

`:lass-stylesheet` compiles a `.lass` source to CSS when the system loads. It records every file read through `:include` in a `NAME.lass-includes` sidecar next to the output and reports those files to ASDF as additional inputs, so editing an included file rebuilds the CSS without `:static-file` workarounds. The sidecar is generated metadata, overwritten on every compile (ignore it in version control); an output without it is stale and compiled again.

## License

MIT, see [LICENSE](LICENSE). LASS is zlib.
