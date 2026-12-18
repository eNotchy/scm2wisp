# scm2wisp: Converting Guile Scheme to Wisp

A converter from Guile Scheme to [Wisp](https://doc.guix.gnu.org/guile/latest/en/html_node/SRFI_002d119.html) (SRFI-119), written in Guile itself. The script is `scm2wisp.scm`.

The converter checks its own output. It reads your Scheme with Guile’s reader and the generated Wisp with Guile’s own Wisp reader, then compares the two. If they aren’t identical, it exits with an error.

## Usage

```
guile scm2wisp.scm input.scm [output.w]
```

The self-check needs Guile 3.0.10 or later, which ships the Wisp reader. On older versions the tool prints a note and skips the check.

Exit status: 0 on success, 1 if the round-trip check fails, 2 on a usage error.

## AI disclosure
The entire program was written by a clanker.
I did not provide any direction beyond suggesting it look at Guile's own reader and Treesitter as potential starting points.

Below is what the clanker had to say about the program and its creation process.

## How it works

I didn’t use Guile’s tokenizer or a tree-sitter grammar, because both drop comments and the original layout. The converter has its own small scanner that keeps comments, blank lines and the exact source text of each atom and string. A layout pass then turns each list into Wisp lines:

- **Calls:** a list that fits in 80 columns becomes one line, with `:` for a final sub-call, so `(define (f x) ...)` becomes `define : f x`.
- **Long forms:** the header stays on one line and the arguments move to indented lines. Atoms get a ` .  ` prefix.
- **Block forms:** `cond`, `case`, `let` bindings and multi-expression bodies are stacked, using a lone `:` where a double paren is needed.
- **Long quoted lists:** they use the `'` or `` ` `` line prefix.
- **Escapes:** a literal `:` becomes `\:`.
- **Other source:** dotted pairs, vectors and curly-infix stay as the original text.
- **Comments:** `;` comments are kept. `#| |#` and `#;` become `;;` lines, because they would confuse Wisp’s line reader.

Here is part of the output on Guile’s `srfi-1.scm`:

```
define (lset-xor = . rest)
  check-arg procedure? = lset-xor
  fold
    lambda : lst res
      let lp
        :
          l lst
          acc '()
        if : null? l
          ...
    . '()
    . rest
```

## Test results

I ran it on all 327 `.scm` files in Guile 3.0’s installed library. 321 convert and read back identical. The other 6 hit a bug in Guile’s Wisp reader: it misreads any list whose first element is the character `#\#`, for example a `case` clause `((#\#) ...)`, as an array literal. That happens even in hand-written Wisp. The tool reports it with a hint, and you’d rewrite those few lines in the Scheme source first.

I also normalize Guile’s special `#nil` value when comparing, because the Wisp reader turns it into `()`.

## Limitations

- Wisp output depends on layout choices, so it won’t match what a person would write. I chose idiomatic defaults.
- Scheme code written for a different reader, such as without curly-infix, isn’t handled specially.
- A script with a `#!` line needs `--language=wisp` to run as Wisp. I keep the shebang block unchanged, so you may need to edit it.
