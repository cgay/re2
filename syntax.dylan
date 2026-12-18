Module: re2-impl
Synopsis: Regular expression syntax tree and parser (RE2 syntax).
Copyright: See LICENSE file in this distribution.

//// Errors

// Signaled when a pattern can't be parsed or compiled. `position` is the
// index into the pattern near which the problem was detected, or #f.
define class <regex-error> (<simple-error>)
  constant slot regex-error-pattern :: <string>,
    required-init-keyword: pattern:;
  constant slot regex-error-position :: false-or(<integer>) = #f,
    init-keyword: position:;
end class;

define function regex-error
    (pattern :: <string>, position :: false-or(<integer>),
     format-string :: <string>, #rest args)
  error(make(<regex-error>,
             pattern: pattern,
             position: position,
             format-string: format-string,
             format-arguments: args))
end function;


//// Syntax tree

define abstract class <node> (<object>) end;

// A single code point.
define sealed class <literal-node> (<node>)
  constant slot literal-code :: <integer>, required-init-keyword: code:;
end class;

// Any code point in a character class. Also used for '.'.
define sealed class <class-node> (<node>)
  constant slot node-class :: <char-class>, required-init-keyword: class:;
end class;

// Assertion kinds. These are bit flags so that a set of assertions known to
// hold at a position can be represented as an integer.
define constant $assert-begin-line        = 1;
define constant $assert-end-line          = 2;
define constant $assert-begin-text        = 4;
define constant $assert-end-text          = 8;
define constant $assert-word-boundary     = 16;
define constant $assert-not-word-boundary = 32;

// A zero-width assertion: ^ $ \A \z \b \B.
define sealed class <assert-node> (<node>)
  constant slot assert-kind :: <integer>, required-init-keyword: kind:;
end class;

// Matches the empty string.
define sealed class <empty-node> (<node>) end;

// A capturing group, numbered from 1.
define sealed class <capture-node> (<node>)
  constant slot capture-index :: <integer>, required-init-keyword: index:;
  constant slot capture-name :: false-or(<string>), required-init-keyword: name:;
  constant slot capture-sub :: <node>, required-init-keyword: sub:;
end class;

define sealed class <concat-node> (<node>)
  constant slot node-subs :: <simple-object-vector>, required-init-keyword: subs:;
end class;

// Alternation; earlier alternatives have priority (leftmost-first).
define sealed class <alternate-node> (<node>)
  constant slot node-subs :: <simple-object-vector>, required-init-keyword: subs:;
end class;

// sub{min,max}. max = #f means unbounded.
define sealed class <repeat-node> (<node>)
  constant slot repeat-sub :: <node>, required-init-keyword: sub:;
  constant slot repeat-min :: <integer>, required-init-keyword: min:;
  constant slot repeat-max :: false-or(<integer>), required-init-keyword: max:;
  constant slot repeat-greedy? :: <boolean>, required-init-keyword: greedy?:;
end class;


//// Debug printing of syntax trees, used by the tests.

define generic node-to-string (node :: <node>) => (s :: <string>);

define method node-to-string (node :: <literal-node>) => (s :: <string>)
  code-to-string(node.literal-code)
end method;

define method node-to-string (node :: <class-node>) => (s :: <string>)
  let cc = node.node-class;
  let r = cc.class-ranges;
  let parts = make(<stretchy-vector>);
  add!(parts, "[");
  for (i from 0 below r.size by 2)
    add!(parts, code-to-string(r[i]));
    if (r[i + 1] ~= r[i])
      add!(parts, "-");
      add!(parts, code-to-string(r[i + 1]));
    end;
  end;
  add!(parts, "]");
  join-strings(parts)
end method;

define method node-to-string (node :: <assert-node>) => (s :: <string>)
  select (node.assert-kind)
    $assert-begin-line => "(?m:^)";
    $assert-end-line => "(?m:$)";
    $assert-begin-text => "\\A";
    $assert-end-text => "\\z";
    $assert-word-boundary => "\\b";
    $assert-not-word-boundary => "\\B";
  end
end method;

define method node-to-string (node :: <empty-node>) => (s :: <string>)
  "(?:)"
end method;

define method node-to-string (node :: <capture-node>) => (s :: <string>)
  let name = node.capture-name;
  join-strings(vector(if (name) concatenate("(?P<", name, ">") else "(" end,
                      node-to-string(node.capture-sub),
                      ")"))
end method;

define method node-to-string (node :: <concat-node>) => (s :: <string>)
  join-strings(map(method (sub)
                     if (instance?(sub, <alternate-node>))
                       concatenate("(?:", node-to-string(sub), ")")
                     else
                       node-to-string(sub)
                     end
                   end,
                   node.node-subs))
end method;

define method node-to-string (node :: <alternate-node>) => (s :: <string>)
  let parts = make(<stretchy-vector>);
  for (sub in node.node-subs, i from 0)
    if (i > 0) add!(parts, "|") end;
    add!(parts, node-to-string(sub));
  end;
  join-strings(parts)
end method;

define method node-to-string (node :: <repeat-node>) => (s :: <string>)
  let sub = node.repeat-sub;
  let sub-string = node-to-string(sub);
  if (instance?(sub, <concat-node>) | instance?(sub, <alternate-node>)
        | instance?(sub, <repeat-node>) | instance?(sub, <empty-node>))
    sub-string := concatenate("(?:", sub-string, ")");
  end;
  let lo = node.repeat-min;
  let hi = node.repeat-max;
  let op = case
             lo = 0 & ~hi => "*";
             lo = 1 & ~hi => "+";
             lo = 0 & hi = 1 => "?";
             ~hi => format-to-string("{%d,}", lo);
             lo = hi => format-to-string("{%d}", lo);
             otherwise => format-to-string("{%d,%d}", lo, hi);
           end;
  concatenate(sub-string, op, if (node.repeat-greedy?) "" else "?" end)
end method;

define function code-to-string (code :: <integer>) => (s :: <string>)
  if (code >= 33 & code <= 126)
    let s = make(<byte-string>, size: 1, fill: as(<character>, code));
    if (member?(s[0], "\\.+*?()|[]{}^$-"))
      concatenate("\\", s)
    else
      s
    end
  else
    concatenate("\\x{", lowercase-hex(code), "}")
  end
end function;

define function lowercase-hex (n :: <integer>) => (s :: <string>)
  let digits = "0123456789abcdef";
  let chars = #();
  until (n < 16)
    chars := pair(digits[logand(n, 15)], chars);
    n := ash(n, -4);
  end;
  as(<byte-string>, pair(digits[n], chars))
end function;

// Concatenate a sequence of strings efficiently.
define function join-strings (parts :: <sequence>) => (s :: <string>)
  let total = 0;
  let wide? = #f;
  for (part :: <string> in parts)
    total := total + part.size;
    if (~instance?(part, <byte-string>)) wide? := #t end;
  end;
  let result = make(if (wide?) <unicode-string> else <byte-string> end,
                    size: total);
  let i = 0;
  for (part :: <string> in parts)
    for (c in part)
      result[i] := c;
      i := i + 1;
    end;
  end;
  result
end function;


//// Parser

// Parse flags. The public API maps keyword options onto these.
define constant $flag-case-insensitive = 1;  // (?i)
define constant $flag-multiline        = 2;  // (?m) ^ and $ match at line breaks
define constant $flag-dot-all          = 4;  // (?s) . matches \n
define constant $flag-ungreedy         = 8;  // (?U) swap meaning of x* and x*?
define constant $flag-literal          = 16; // pattern is a literal string

// Same limit as RE2: larger repetition counts are an error.
define constant $max-repeat = 1000;

define sealed class <parser> (<object>)
  constant slot parser-pattern :: <string>, required-init-keyword: pattern:;
  slot parser-position :: <integer> = 0;
  slot parser-flags :: <integer>, required-init-keyword: flags:;
  slot parser-capture-count :: <integer> = 0;
  // Element i holds the name of group i + 1, or #f.
  constant slot parser-capture-names :: <stretchy-vector> = make(<stretchy-vector>);
end class;

define function parse-error (p :: <parser>, format-string :: <string>, #rest args)
  apply(regex-error, p.parser-pattern, p.parser-position,
        concatenate("invalid regular expression: ", format-string),
        args)
end function;

define inline function at-end? (p :: <parser>) => (end? :: <boolean>)
  p.parser-position >= p.parser-pattern.size
end function;

// The elements of a <unicode-string> are <unicode-character>s, which are
// never == to character literals such as '[', which are <byte-character>s.
// The parser compares characters with ==, so it reads the pattern through
// this function, which returns ASCII characters as literal-compatible ones.
define inline function pattern-char-at
    (pattern :: <string>, i :: <integer>) => (c :: <character>)
  let c = pattern[i];
  let code = as(<integer>, c);
  if (code < 128) as(<character>, code) else c end
end function;

// The character `offset` characters past the current position, or #f.
define inline function parser-peek
    (p :: <parser>, #key offset :: <integer> = 0) => (c :: false-or(<character>))
  let i = p.parser-position + offset;
  i < p.parser-pattern.size & pattern-char-at(p.parser-pattern, i)
end function;

define inline function advance! (p :: <parser>) => (c :: <character>)
  let i = p.parser-position;
  if (i >= p.parser-pattern.size)
    parse-error(p, "unexpected end of pattern");
  end;
  p.parser-position := i + 1;
  pattern-char-at(p.parser-pattern, i)
end function;

define inline function flag? (p :: <parser>, flag :: <integer>) => (set? :: <boolean>)
  logand(p.parser-flags, flag) ~= 0
end function;

// Parse `pattern` and return its syntax tree, the number of capturing groups
// (not counting the implicit group 0 for the whole match) and a vector of
// group names indexed by group number (element 0 is always #f).
define function parse-regex
    (pattern :: <string>, #key flags :: <integer> = 0)
 => (node :: <node>, capture-count :: <integer>, capture-names :: <simple-object-vector>)
  let p = make(<parser>, pattern: pattern, flags: flags);
  let node
    = if (logand(flags, $flag-literal) ~= 0)
        parse-literal-string(p)
      else
        let node = parse-alternation(p);
        if (~at-end?(p))
          // parse-alternation only stops early at an unmatched ')'.
          parse-error(p, "unexpected )");
        end;
        node
      end;
  let names = make(<simple-object-vector>, size: p.parser-capture-count + 1, fill: #f);
  for (name in p.parser-capture-names, i from 1)
    names[i] := name;
  end;
  values(node, p.parser-capture-count, names)
end function;

define function parse-literal-string (p :: <parser>) => (node :: <node>)
  let items = make(<stretchy-vector>);
  while (~at-end?(p))
    add!(items, literal-node(p, as(<integer>, advance!(p))));
  end;
  make-concat(items)
end function;

define function make-concat (items :: <sequence>) => (node :: <node>)
  select (items.size)
    0 => make(<empty-node>);
    1 => items[0];
    otherwise => make(<concat-node>, subs: as(<simple-object-vector>, items));
  end
end function;

// alternation := concat ('|' concat)*
define function parse-alternation (p :: <parser>) => (node :: <node>)
  let branches = make(<stretchy-vector>);
  add!(branches, parse-concat(p));
  while (parser-peek(p) == '|')
    advance!(p);
    add!(branches, parse-concat(p));
  end;
  if (branches.size = 1)
    branches[0]
  else
    make(<alternate-node>, subs: as(<simple-object-vector>, branches))
  end
end function;

// concat := (atom quantifier*)*
define function parse-concat (p :: <parser>) => (node :: <node>)
  let items = make(<stretchy-vector>);
  block (done)
    while (#t)
      let c = parser-peek(p);
      if (~c | c == '|' | c == ')')
        done();
      end;
      if (c == '\\' & parser-peek(p, offset: 1) == 'Q')
        // \Q...\E: literal text. A quantifier applies to the last character.
        p.parser-position := p.parser-position + 2;
        let literals = make(<stretchy-vector>);
        until (at-end?(p) | (parser-peek(p) == '\\' & parser-peek(p, offset: 1) == 'E'))
          if (parser-peek(p) == '\\' & parser-peek(p, offset: 1) == '\\')
            advance!(p);
          end;
          add!(literals, literal-node(p, as(<integer>, advance!(p))));
        end;
        if (~at-end?(p))
          p.parser-position := p.parser-position + 2;  // \E
        end;
        if (~empty?(literals))
          for (i from 0 below literals.size - 1)
            add!(items, literals[i]);
          end;
          add!(items, parse-quantifiers(p, literals[literals.size - 1]));
        end;
      else
        let atom = parse-atom(p);
        // atom is #f for a flags-only group such as (?i).
        if (atom)
          add!(items, parse-quantifiers(p, atom));
        end;
      end;
    end while;
  end block;
  make-concat(items)
end function;

define function parse-quantifiers (p :: <parser>, atom :: <node>) => (node :: <node>)
  let node = atom;
  let quantified? = #f;
  block (done)
    while (#t)
      let qpos = p.parser-position;
      let c = parser-peek(p);
      let (lo, hi)
        = select (c)
            '*' => advance!(p); values(0, #f);
            '+' => advance!(p); values(1, #f);
            '?' => advance!(p); values(0, 1);
            '{' => parse-repeat-bounds(p);
            otherwise => values(#f, #f);
          end;
      if (~lo)
        done();
      end;
      if (quantified?)
        // RE2 rejects double quantifiers such as a** or a+{2}.
        p.parser-position := qpos;
        parse-error(p, "bad repetition operator: %s",
                    copy-sequence(p.parser-pattern, start: qpos,
                                  end: min(qpos + 2, p.parser-pattern.size)));
      end;
      if (lo > $max-repeat | (hi & (hi > $max-repeat | hi < lo)))
        p.parser-position := qpos;
        parse-error(p, "bad repetition operator");
      end;
      let greedy? = #t;
      if (parser-peek(p) == '?')
        advance!(p);
        greedy? := #f;
      end;
      if (flag?(p, $flag-ungreedy))
        greedy? := ~greedy?;
      end;
      node := make(<repeat-node>, sub: node, min: lo, max: hi, greedy?: greedy?);
      quantified? := #t;
    end while;
  end block;
  node
end function;

// At '{'. If what follows is a valid {n}, {n,} or {n,m} consume it and return
// the bounds (hi = #f means unbounded). Otherwise consume nothing and return
// #f, #f; the '{' is then a literal.
define function parse-repeat-bounds
    (p :: <parser>) => (lo :: false-or(<integer>), hi :: false-or(<integer>))
  let start = p.parser-position;
  block (return)
    local method fail ()
            p.parser-position := start;
            return(#f, #f);
          end;
    advance!(p);                // '{'
    let lo = parse-decimal(p) | fail();
    let hi = lo;
    if (parser-peek(p) == ',')
      advance!(p);
      hi := if (parser-peek(p) == '}')
              #f
            else
              parse-decimal(p) | fail()
            end;
    end;
    if (parser-peek(p) ~== '}')
      fail();
    end;
    advance!(p);                // '}'
    values(lo, hi)
  end block
end function;

define function parse-decimal (p :: <parser>) => (n :: false-or(<integer>))
  let n = #f;
  while (parser-peek(p) & digit-char?(parser-peek(p)))
    let d = as(<integer>, advance!(p)) - as(<integer>, '0');
    // Clamp to avoid overflow; anything this large is an error anyway.
    n := min((n | 0) * 10 + d, 100000000);
  end;
  n
end function;

define function digit-char? (c :: <character>) => (digit? :: <boolean>)
  c >= '0' & c <= '9'
end function;

define function parse-atom (p :: <parser>) => (node :: false-or(<node>))
  let c = advance!(p);
  select (c)
    '(' => parse-group(p);
    '[' => parse-class(p);
    '.' =>
      make(<class-node>,
           class: if (flag?(p, $flag-dot-all)) $any-class else $any-not-newline-class end);
    '^' =>
      make(<assert-node>,
           kind: if (flag?(p, $flag-multiline)) $assert-begin-line else $assert-begin-text end);
    '$' =>
      make(<assert-node>,
           kind: if (flag?(p, $flag-multiline)) $assert-end-line else $assert-end-text end);
    '\\' => parse-escape(p);
    '*', '+', '?' =>
      p.parser-position := p.parser-position - 1;
      parse-error(p, "missing argument to repetition operator: %c", c);
    '{' =>
      let brace = p.parser-position - 1;
      p.parser-position := brace;
      let (lo, hi) = parse-repeat-bounds(p);
      if (lo)
        p.parser-position := brace;
        parse-error(p, "missing argument to repetition operator");
      end;
      advance!(p);
      literal-node(p, as(<integer>, '{'));
    otherwise =>
      literal-node(p, as(<integer>, c));
  end select
end function;

// Make a node matching the single code point `code`, taking case folding into
// account.
define function literal-node (p :: <parser>, code :: <integer>) => (node :: <node>)
  if (flag?(p, $flag-case-insensitive) & code-has-fold?(code))
    make(<class-node>, class: fold-char-class(char-class-from-bounds(code, code)))
  else
    make(<literal-node>, code: code)
  end
end function;

define function class-node (p :: <parser>, cc :: <char-class>) => (node :: <node>)
  make(<class-node>,
       class: if (flag?(p, $flag-case-insensitive)) fold-char-class(cc) else cc end)
end function;

// After '('.
define function parse-group (p :: <parser>) => (node :: false-or(<node>))
  if (parser-peek(p) == '?')
    advance!(p);
    let c = parser-peek(p);
    if (c == 'P' & parser-peek(p, offset: 1) == '=')
      parse-error(p, "backreferences are not supported");
    elseif (c == 'P' & parser-peek(p, offset: 1) == '<')
      p.parser-position := p.parser-position + 2;
      parse-capture(p, parse-group-name(p))
    elseif (c == '<' & (parser-peek(p, offset: 1) == '=' | parser-peek(p, offset: 1) == '!'))
      parse-error(p, "lookbehind assertions are not supported");
    elseif (c == '<')
      advance!(p);
      parse-capture(p, parse-group-name(p))
    else
      parse-flags-group(p)
    end
  else
    parse-capture(p, #f)
  end
end function;

// After '<' in a named group. Consumes the name and the closing '>'.
define function parse-group-name (p :: <parser>) => (name :: <string>)
  let start = p.parser-position;
  while (parser-peek(p) & parser-peek(p) ~== '>')
    let c = advance!(p);
    if (~word-code?(as(<integer>, c)))
      p.parser-position := start;
      parse-error(p, "invalid named capture group");
    end;
  end;
  if (~parser-peek(p) | p.parser-position = start)
    p.parser-position := start;
    parse-error(p, "invalid named capture group");
  end;
  let name = copy-sequence(p.parser-pattern, start: start, end: p.parser-position);
  advance!(p);                  // '>'
  if (member?(name, p.parser-capture-names, test: \=))
    p.parser-position := start;
    parse-error(p, "duplicate capture group name: %s", name);
  end;
  name
end function;

define function parse-capture (p :: <parser>, name :: false-or(<string>)) => (node :: <node>)
  let index = p.parser-capture-count + 1;
  p.parser-capture-count := index;
  add!(p.parser-capture-names, name);
  make(<capture-node>, index: index, name: name, sub: parse-group-body(p))
end function;

// Parse up to and including the closing ')'. Flags set inside the group by
// (?flags) don't leak out of it.
define function parse-group-body (p :: <parser>) => (node :: <node>)
  let saved-flags = p.parser-flags;
  let node = parse-alternation(p);
  if (parser-peek(p) ~== ')')
    parse-error(p, "missing closing )");
  end;
  advance!(p);
  p.parser-flags := saved-flags;
  node
end function;

// After "(?". Handles (?flags), (?flags:re) and (?:re). Returns #f for
// (?flags), which changes the flags for the rest of the enclosing group.
define function parse-flags-group (p :: <parser>) => (node :: false-or(<node>))
  let start = p.parser-position - 2;
  let flags = p.parser-flags;
  let negated? = #f;
  let any-flag? = #f;           // any flag letter since the start or the '-'
  local method set-flag (flag :: <integer>)
          flags := if (negated?) logand(flags, lognot(flag)) else logior(flags, flag) end;
          any-flag? := #t;
        end method,
        method bad-syntax ()
          p.parser-position := start;
          parse-error(p, "invalid or unsupported Perl syntax");
        end method;
  block (return)
    while (#t)
      if (at-end?(p))
        p.parser-position := start;
        parse-error(p, "missing closing )");
      end;
      let c = advance!(p);
      select (c)
        'i' => set-flag($flag-case-insensitive);
        'm' => set-flag($flag-multiline);
        's' => set-flag($flag-dot-all);
        'U' => set-flag($flag-ungreedy);
        '-' =>
          if (negated?) bad-syntax() end;
          negated? := #t;
          any-flag? := #f;
        ':' =>
          if (negated? & ~any-flag?) bad-syntax() end;
          let saved = p.parser-flags;
          p.parser-flags := flags;
          let node = parse-group-body(p);
          p.parser-flags := saved;
          return(node);
        ')' =>
          if (negated? & ~any-flag?) bad-syntax() end;
          p.parser-flags := flags;
          return(#f);
        '=', '!' =>
          p.parser-position := start;
          parse-error(p, "lookahead assertions are not supported");
        otherwise =>
          bad-syntax();
      end select;
    end while;
  end block
end function;

// After '\' outside a character class.
define function parse-escape (p :: <parser>) => (node :: <node>)
  if (at-end?(p))
    parse-error(p, "trailing \\");
  end;
  let c = advance!(p);
  select (c)
    'A' => make(<assert-node>, kind: $assert-begin-text);
    'z' => make(<assert-node>, kind: $assert-end-text);
    'b' => make(<assert-node>, kind: $assert-word-boundary);
    'B' => make(<assert-node>, kind: $assert-not-word-boundary);
    'C' => make(<class-node>, class: $any-class);
    otherwise =>
      let cc = parse-perl-class-escape(p, c);
      if (cc)
        class-node(p, cc)
      else
        literal-node(p, parse-char-escape(p, c))
      end;
  end select
end function;

// \d \D \s \S \w \W and \p{...}. `c` is the character after the backslash,
// already consumed. Returns #f if `c` doesn't start a class escape.
define function parse-perl-class-escape
    (p :: <parser>, c :: <character>) => (cc :: false-or(<char-class>))
  select (c)
    'd' => $digit-class;
    'D' => negate-char-class($digit-class);
    's' => $space-class;
    'S' => negate-char-class($space-class);
    'w' => $word-class;
    'W' => negate-char-class($word-class);
    'p', 'P' =>
      let start = p.parser-position - 2;
      let name
        = if (parser-peek(p) == '{')
            advance!(p);
            let name-start = p.parser-position;
            while (parser-peek(p) & parser-peek(p) ~== '}') advance!(p) end;
            if (at-end?(p))
              p.parser-position := start;
              parse-error(p, "invalid character class range");
            end;
            let name = copy-sequence(p.parser-pattern, start: name-start,
                                     end: p.parser-position);
            advance!(p);
            name
          else
            make(<byte-string>, size: 1, fill: advance!(p))
          end;
      let negate? = (c == 'P');
      if (~empty?(name) & name[0] = '^')
        negate? := ~negate?;
        name := copy-sequence(name, start: 1);
      end;
      let cc = if (name = "Any")
                 $any-class
               else
                 p.parser-position := start;
                 parse-error(p, "Unicode character class \\p{%s} is not yet supported",
                             name)
               end;
      if (negate?) negate-char-class(cc) else cc end;
    otherwise =>
      #f;
  end select
end function;

// Escapes that denote a single character. `c` is the character after the
// backslash, already consumed.
define function parse-char-escape (p :: <parser>, c :: <character>) => (code :: <integer>)
  let start = p.parser-position - 2;
  local method octal-digit? (ch) => (b :: <boolean>)
          ch & ch >= '0' & ch <= '7'
        end,
        method hex-value (ch) => (v :: false-or(<integer>))
          case
            ~ch => #f;
            ch >= '0' & ch <= '9' => as(<integer>, ch) - as(<integer>, '0');
            ch >= 'a' & ch <= 'f' => as(<integer>, ch) - as(<integer>, 'a') + 10;
            ch >= 'A' & ch <= 'F' => as(<integer>, ch) - as(<integer>, 'A') + 10;
            otherwise => #f;
          end
        end,
        method bad-escape ()
          p.parser-position := start;
          parse-error(p, "invalid escape sequence: %s",
                      copy-sequence(p.parser-pattern, start: start,
                                    end: min(start + 2, p.parser-pattern.size)));
        end;
  select (c)
    '1', '2', '3', '4', '5', '6', '7' =>
      // RE2 accepts \1 through \7 only as the start of an octal escape;
      // otherwise they would be backreferences, which aren't supported.
      if (~octal-digit?(parser-peek(p)))
        p.parser-position := start;
        parse-error(p, "backreferences are not supported");
      end;
      let code = as(<integer>, c) - as(<integer>, '0');
      for (i from 0 below 2, while: octal-digit?(parser-peek(p)))
        code := code * 8 + as(<integer>, advance!(p)) - as(<integer>, '0');
      end;
      code;
    '0' =>
      let code = 0;
      for (i from 0 below 2, while: octal-digit?(parser-peek(p)))
        code := code * 8 + as(<integer>, advance!(p)) - as(<integer>, '0');
      end;
      code;
    '8', '9' =>
      p.parser-position := start;
      parse-error(p, "backreferences are not supported");
    'x' =>
      if (parser-peek(p) == '{')
        advance!(p);
        let code = 0;
        let ndigits = 0;
        while (hex-value(parser-peek(p)))
          code := code * 16 + hex-value(advance!(p));
          ndigits := ndigits + 1;
          if (code > $max-code-point) bad-escape() end;
        end;
        if (ndigits = 0 | parser-peek(p) ~== '}') bad-escape() end;
        advance!(p);
        code
      else
        let hi = hex-value(parser-peek(p));
        let lo = hex-value(parser-peek(p, offset: 1));
        if (~hi | ~lo) bad-escape() end;
        p.parser-position := p.parser-position + 2;
        hi * 16 + lo
      end;
    'a' => 7;
    'f' => 12;
    't' => 9;
    'n' => 10;
    'r' => 13;
    'v' => 11;
    otherwise =>
      // Any ASCII punctuation may be escaped to make it literal.
      let code = as(<integer>, c);
      if (code < 128 & ~word-code?(code))
        code
      else
        bad-escape()
      end;
  end select
end function;

// After '['.
define function parse-class (p :: <parser>) => (node :: <node>)
  let start = p.parser-position - 1;
  let negated? = #f;
  if (parser-peek(p) == '^')
    advance!(p);
    negated? := #t;
  end;
  let pairs = make(<stretchy-vector>);
  local method add-class (cc :: <char-class>)
          for (r in class-pairs(cc)) add!(pairs, r) end;
        end;
  let first? = #t;
  block (done)
    while (#t)
      if (at-end?(p))
        p.parser-position := start;
        parse-error(p, "missing closing ]");
      end;
      let c = parser-peek(p);
      if (c == ']' & ~first?)
        advance!(p);
        done();
      end;
      first? := #f;
      let posix = (c == '[' & parser-peek(p, offset: 1) == ':') & parse-posix-class(p);
      if (posix)
        add-class(posix);
      elseif (c == '\\' & member?(parser-peek(p, offset: 1) | ' ', "dDsSwWpP"))
        advance!(p);
        add-class(parse-perl-class-escape(p, advance!(p)));
      else
        let range-start = p.parser-position;
        let lo = parse-class-char(p);
        if (parser-peek(p) == '-'
              & parser-peek(p, offset: 1)
              & parser-peek(p, offset: 1) ~== ']')
          advance!(p);          // '-'
          let hi = parse-class-char(p);
          if (hi < lo)
            p.parser-position := range-start;
            parse-error(p, "bad character class range: %s",
                        copy-sequence(p.parser-pattern, start: range-start,
                                      end: p.parser-position));
          end;
          add!(pairs, pair(lo, hi));
        else
          add!(pairs, pair(lo, lo));
        end;
      end;
    end while;
  end block;
  let cc = make-char-class(pairs);
  if (flag?(p, $flag-case-insensitive))
    cc := fold-char-class(cc);
  end;
  if (negated?)
    cc := negate-char-class(cc);
  end;
  make(<class-node>, class: cc)
end function;

define function parse-class-char (p :: <parser>) => (code :: <integer>)
  let c = advance!(p);
  if (c == '\\')
    if (at-end?(p))
      parse-error(p, "trailing \\");
    end;
    parse-char-escape(p, advance!(p))
  else
    as(<integer>, c)
  end
end function;

// At "[:" inside a class. Parses [:name:] or [:^name:]. Returns #f, consuming
// nothing, if there's no closing ":]".
define function parse-posix-class (p :: <parser>) => (cc :: false-or(<char-class>))
  let pattern = p.parser-pattern;
  let start = p.parser-position;
  let close = block (return)
                for (i from start + 2 below pattern.size - 1)
                  if (pattern[i] = ':' & pattern[i + 1] = ']')
                    return(i);
                  end;
                end;
                #f
              end;
  if (close)
    let negated? = (pattern[start + 2] = '^');
    let name = copy-sequence(pattern, start: start + if (negated?) 3 else 2 end, end: close);
    let cc = find-posix-class(name);
    if (~cc)
      parse-error(p, "invalid character class range: %s",
                  copy-sequence(pattern, start: start, end: close + 2));
    end;
    p.parser-position := close + 2;
    if (negated?) negate-char-class(cc) else cc end
  end
end function;
