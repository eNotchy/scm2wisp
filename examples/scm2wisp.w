;;; Conversion of scm2wisp.scm

use-modules
  ice-9 textual-ports
  ice-9 match
  srfi srfi-1
  srfi srfi-9
  srfi srfi-11

define width 80

;; kind: atom list prefix comment shebang
;; text: atom/comment source, list opener, or prefix characters
define-record-type <node>
  node kind text items start end blanks trailing?
  . node?
  kind kind
  text text
  items items
  start start
  end end
  blanks blanks
  trailing? trailing?

;;; ---- Scanner: like `read', but keeps comments and blank lines ----

define : parse src
  define len : string-length src
  define pos 0
  define : peek* k
    and (< (+ pos k) len) : string-ref src : + pos k
  define : next!
    set! pos : + pos 1
  define : delimiter? c
    or (not c) (char-whitespace? c) : memv c '(#\( #\) #\[ #\] #\} #\" #\;)
  define : skip-token!
    unless : delimiter? : peek* 0
      next!
      skip-token!
  define : skip-past! str
    let : (i (string-contains src str pos))
      set! pos : if i (+ i (string-length str)) len
  define : skip-quoted! close
    let loop ()
      let : (c (peek* 0))
        cond
          :
            not c
            error "unterminated string or symbol"
          :
            char=? c #\\
            set! pos : + pos 2
            loop
          :
            char=? c close
            next!
          else (next!) : loop
  define : skip-block-comment!
    let loop : (depth 1)
      cond
        (= depth 0) #t
        :
          >= pos len
          error "unterminated block comment"
        :
          and (eqv? (peek* 0) #\|) : eqv? (peek* 1) #\#
          set! pos : + pos 2
          loop : - depth 1
        :
          and (eqv? (peek* 0) #\#) : eqv? (peek* 1) #\|
          set! pos : + pos 2
          loop : + depth 1
        else (next!) : loop depth
  ;; skip whitespace; return number of newlines seen
  define : skip-space!
    let loop : (n 0)
      let : (c (peek* 0))
        cond
          :
            and c : char-whitespace? c
            next!
            loop
              if : char=? c #\newline
                + n 1
                . n
          else n

  ;; Read one item, or return #f at end of input or at a closer.
  define : item first?
    let*
      :
        newlines : skip-space!
        start pos
        blanks : max 0 : - newlines 1
        trailing? : and (= newlines 0) : not first?
        c : peek* 0
      define : make kind text items
        node kind text items start pos blanks trailing?
      define : slice
        substring src start pos
      define : leaf kind
        node kind (slice) '() start pos blanks trailing?
      define : compound opener
        let : (items (sequence))
          unless : memv (peek* 0) '(#\) #\])
            error "unbalanced parentheses"
          next!
          make 'list opener items
      define : prefixed n
        set! pos : + pos n
        let*
          :
            p : slice
            inner : item #t
          unless inner : error "prefix without datum" p
          make 'prefix p : list inner
      cond
        (or (not c) (memv c '(#\) #\] #\}))) #f
        :
          char=? c #\;
          let : (i (string-index src #\newline pos))
            set! pos : or i len
            leaf 'comment
        :
          char=? c #\(
          next!
          compound "("
        :
          char=? c #\[
          next!
          compound "("
        :
          char=? c #\{ ; curly infix: keep verbatim
          next!
          sequence-until-brace!
          leaf 'atom
        :
          char=? c #\"
          next!
          skip-quoted! #\"
          leaf 'atom
        :
          memv c '(#\' #\`)
          prefixed 1
        :
          char=? c #\,
          prefixed : if (eqv? (peek* 1) #\@) 2 1
        :
          char=? c #\#
          case : peek* 1
            :
              #\|
              set! pos : + pos 2
              skip-block-comment!
              leaf 'comment
            :
              #\;
              set! pos : + pos 2
              item #t
              leaf 'comment
            :
              #\' #\`
              prefixed 2
            :
              #\,
              prefixed : if (eqv? (peek* 2) #\@) 3 2
            :
              #\\
              set! pos : + pos 3
              skip-token!
              leaf 'atom
            :
              #\{
              set! pos : + pos 2
              skip-past! "}#"
              leaf 'atom
            :
              #\!
              set! pos : + pos 2
              skip-token!
              if
                member
                  slice
                  ' "#!optional" "#!rest" "#!key" "#!eof" "#!fold-case"
                      . "#!no-fold-case"
                      . "#!r6rs"
                      . "#!curly-infix"
                      . "#!curly-infix-and-bracket-lists"
                leaf 'atom
                begin
                  skip-past! "!#"
                  leaf 'shebang
            else
              next!
              skip-token!
              if : eqv? (peek* 0) #\(
                ; #( #u8( #2( ...
                begin
                  next!
                  compound : slice
                leaf 'atom
        else (skip-token!) : leaf 'atom

  define : sequence-until-brace!
    sequence
    skip-space!
    unless : eqv? (peek* 0) #\}
      error "unbalanced braces"
    next!

  define : sequence
    let loop : (acc '())
      let : (n (item (null? acc)))
        if n
          loop : cons n acc
          begin
            skip-space!
            reverse! acc

  define top : sequence
  unless : = pos len
    error "unexpected closing bracket at offset" pos
  . top

;;; ---- Layout ----

define : code? n
  not : memq (kind n) '(comment shebang)
define : atom=? n s
  and (eq? (kind n) 'atom) : string=? (text n) s

;; A list whose elements may be spread over Wisp lines.
define : splittable? n
  and
    eq? (kind n) 'list
    string=? (text n) "("
    any code? : items n
    not : any (lambda (i) (atom=? i ".")) : items n

;; One-line parenthesized rendering, or #f if it cannot be one line.
define : flat n
  case : kind n
    :
      atom
      and (not (string-index (text n) #\newline)) : text n
    :
      prefix
      let : (s (flat (car (items n))))
        and
          . s
          string-append
            text n
            ;; keep ", @x" distinct from ",@x"
            if (and (string=? (text n) ",") (string-prefix? "@" s)) " " ""
            . s
    :
      list
      let : (parts (map flat (items n)))
        and
          every string? parts
          string-append (text n) (string-join parts " ") ")"
    else #f

;; A token standing directly on a Wisp line.
define : token n
  if : atom=? n ":"
    . "\\:"
    flat n

;; The elements of a list as a Wisp line, using " : " for a final sublist.
define : line-of elems
  and
    every code? elems
    let loop
      :
        es elems
        acc '()
      match es
        :
          last
          let
            :
              s
                if : and (pair? acc) : splittable? last
                  let : (inner (line-of (items last)))
                    and inner : string-append ": " inner
                  token last
            and s : string-join (reverse (cons s acc)) " "
        :
          . (e . rest)
          let : (s (token e))
            and s : loop rest : cons s acc

;; Lists of lists (let bindings, export lists of pairs) read better as blocks.
define : table? n
  and
    splittable? n
    let : (c (filter code? (items n)))
      and (pair? (cdr c)) : every splittable? c

define : distinguished head elems
  cond
    :
      member head
        ' "define" "define*" "define-public" "define*-public" "define-inlinable"
            . "define-syntax"
            . "define-syntax-rule"
            . "define-method"
            . "define-module"
            . "lambda"
            . "lambda*"
            . "if"
            . "when"
            . "unless"
            . "case"
            . "let*"
            . "letrec"
            . "letrec*"
            . "syntax-rules"
            . "syntax-case"
            . "parameterize"
            . "with-fluids"
      . 1
    :
      string=? head "let" ; named let has two
      if (and (pair? (cdr elems)) (eq? (kind (cadr elems)) 'atom)) 2 1
    (member head '("cond" "and" "or" "begin" "else")) 0
    else #f

define : pad ind s
  string-append (make-string ind #\space) s
define : fits? ind s
  and s : <= (+ ind (string-length s)) width

define : comment-lines n ind
  let : (t (text n))
    if : string-prefix? ";" t
      list : pad ind t
      ;; #| |# and #; would confuse the line reader: make them ; comments
      map
        lambda (l) : pad ind : string-append ";; " l
        string-split t #\newline

define : verbatim src n
  substring src (start n) : end n

;; Should this list be broken up even if it would fit on one line?
define : stacked? n
  and
    splittable? n
    let*
      :
        c : filter code? : items n
        head : text : car c
        sublists : count splittable? : cdr c
      or
        table? n
        and (member head '("cond" "case")) (pair? (cdr c)) : pair? : cddr c
        and (string=? head "if") : >= sublists 2
        and (string=? head "lambda") : >= sublists 3
        and
          >= sublists 2
          or
            string-prefix? "define" head
            member head
              ' "let" "let*" "letrec" "letrec*" "when" "unless" "begin" "do"
                  . "parameterize"
                  . "with-fluids"
                  . "lambda*"
                  . "case-lambda"
        any stacked? c

;; Lines (in order) for list N used as a Wisp line at column IND.
define : block src n ind
  let*
    :
      elems : items n
      head : car elems
      one : line-of elems
    cond
      :
        and (fits? ind one) : not : stacked? n
        list : pad ind one
      else
        let-values
          :
            :
              header rest
              split-header elems ind
          append (list (pad ind header)) : children src rest : + ind 2

;; Choose what stays on the first line; return it and the remaining items.
define : split-header elems ind
  let : (head (car elems))
    if : not : and (memq (kind head) '(atom prefix)) : fits? ind : token head
      ;; head is a list or comment
      if
        and
          splittable? head
          not : every splittable? : filter code? elems
          fits? ind : flat head
        values (flat head) : cdr elems
        values ":" elems
      let*
        :
          name : token head
          n : distinguished name elems
        let loop
          :
            taken : list head
            rest : cdr elems
            count 0
          let*
            :
              x : and (pair? rest) : car rest
              wanted?
                and
                  . x
                  code? x
                  not : stacked? x
                  if n
                    < count n
                    and
                      memq (kind x) '(atom prefix)
                      not : string-prefix? "#:" : text x
                      flat x
              try : and wanted? : line-of : append taken : list x
            if : fits? ind try
              loop (append taken (list x)) (cdr rest) : + count 1
              values (line-of taken) rest

define : children src elems ind
  let loop
    :
      es elems
      out '() ; out is reversed
    define : emit lines rest blank?
      loop rest
        append-reverse lines
          if : and blank? : pair? out
            cons "" out
            . out
    match es
      () : reverse out
      :
        . (e . rest)
        let : (blank? (> (blanks e) 0))
          cond
            :
              eq? (kind e) 'comment
              if : and (trailing? e) (pair? out) : string-prefix? ";" : text e
                loop rest
                  cons (string-append (car out) " " (text e)) : cdr out
                emit (comment-lines e ind) rest blank?
            ;; keep "#:key value" together
            :
              and
                eq? (kind e) 'atom
                string-prefix? "#:" : text e
                pair? rest
                code? : car rest
                fits? (+ ind 2) : line-of : list e : car rest
              emit
                list
                  pad ind : string-append ". " (token e) " " : flat : car rest
                cdr rest
                . blank?
            else : emit (child src e ind) rest blank?

;; Lines for one element of an enclosing list.
define : child src e ind
  define : continuation
    let : (s (token e))
      list
        pad ind
          string-append ". "
            if : fits? (+ ind 2) s
              . s
              verbatim src e
  cond
    :
      splittable? e
      block src e ind
    ;; a long quoted list: prefix the line with ' ` , etc.
    :
      and
        eq? (kind e) 'prefix
        splittable? : car : items e
        not : fits? (+ ind 2) : flat e
      let*
        :
          lines : block src (car (items e)) : + ind 2
          first : string-trim : car lines
        if : or (string-prefix? ":" first) : string-prefix? ";" first
          continuation
          cons
            pad ind : string-append (text e) " " first
            ;; children were laid out 2 deeper than needed, which is valid
            cdr lines
    else : continuation

define : top-form src n
  case : kind n
    :
      comment
      comment-lines n 0
    :
      shebang
      list : text n
    else
      if
        and
          splittable? n
          ;; a leading _ at column 0 would be read as indentation
          not : string-prefix? "_" : or (flat (car (filter code? (items n)))) ""
        block src n 0
        list : string-append ". " : verbatim src n

define : scheme->wisp src
  let loop
    :
      ns : parse src
      out '()
    match ns
      () : string-append (string-join (reverse out) "\n") "\n"
      :
        . (n . rest)
        cond
          :
            and
              eq? (kind n) 'comment
              trailing? n
              pair? out
              string-prefix? ";" : text n
            loop rest : cons (string-append (car out) " " (text n)) : cdr out
          else
            loop rest
              append-reverse
                top-form src n
                if : and (> (blanks n) 0) : pair? out
                  cons "" out
                  . out

;;; ---- Round-trip check against Guile's own readers ----

define : read-all str
  read-enable 'curly-infix
  call-with-input-string str
    lambda : port
      let loop : (acc '())
        let : (x (read port))
          if : eof-object? x
            reverse acc
            loop : cons x acc

;; Wisp's reader turns Guile's #nil into (); don't count that as a difference.
define : norm x
  cond
    :
      pair? x
      cons (norm (car x)) : norm : cdr x
    :
      vector? x
      list->vector : map norm : vector->list x
    (and (null? x) (not (eq? x '()))) '()
    else x

;; #t, #f, or 'unavailable (Guile older than 3.0.10)
define : check scheme wisp
  let : (mod (false-if-exception (resolve-interface '(language wisp))))
    if : not mod
      . 'unavailable
      false-if-exception
        equal?
          norm : read-all scheme
          norm : (module-ref mod 'wisp-scheme-read-string) wisp

define : read-file name
  call-with-input-file name get-string-all #:encoding "UTF-8"

define : main args
  match args
    :
      . (_ input . output)
      let*
        :
          src : read-file input
          wisp : scheme->wisp src
          result : check src wisp
        match output
          () (set-port-encoding! (current-output-port) "UTF-8") : display wisp
          :
            name
            call-with-output-file name
              lambda (p) : display wisp p
              . #:encoding "UTF-8"
        case result
          :
            #t
            exit 0
          :
            unavailable
            display "note: (language wisp) not found, output not verified\n"
              current-error-port
          else
            display "ERROR: output does not read back as the same code\n"
              current-error-port
            when : string-contains src "(#\\#"
              display
                string-append
                  . "hint: Guile's Wisp reader misreads any list whose first element\n"
                  . "      is the character #\\# as an array literal (e.g. a case clause\n"
                  . "      ((#\\#) ...)). Rewrite that spot in the Scheme source.\n"
                current-error-port
            exit 1
    _
      display "usage: scm2wisp.scm INPUT.scm [OUTPUT.w]\n" : current-error-port
      exit 2

main : command-line
