# re2

Regular expressions for Dylan with [RE2](https://github.com/google/re2)
semantics.

Matching is done by simulating the regular expression's NFA (a "Pike VM"), so
the time to match is linear in the size of the input, whatever the pattern.
There is no backtracking, so patterns such as `(a+)+b` can't blow up. The price
is that features that need backtracking, namely backreferences and
lookaround assertions, aren't supported, exactly as in RE2.

Like RE2 (and Perl, Python, etc.) the matcher is *leftmost-first*: of the
matches that start earliest in the text, the one the pattern prefers wins, so
`a|ab` matches `a` in `"ab"`, and `a*?` prefers fewer repetitions.

## Example

```dylan
let regex = compile-regex("(?P<year>\\d{4})-(\\d{2})-(\\d{2})");
let m = regex-search(regex, "Released on 2026-12-18.");
match-group(m, 0)         // => "2026-12-18"
match-group(m, "year")    // => "2026"
match-group(m, 2)         // => "12"
match-group-start(m, 0)   // => 12

regex-replace("(\\w+)@(\\w+)", "joe@example", "\\2 at \\1")  // => "example at joe"
regex-split("\\s*,\\s*", "a , b,c")                        // => #["a", "b", "c"]
map(rcurry(match-group, 0), regex-find-all("\\d+", "1 22 333"))  // => #["1", "22", "333"]
regex-matches?("^\\d+$", "12345")                          // => #t
```

All functions that take a `pattern` accept either a compiled `<regex>` or a
pattern string. Compile the pattern once with `compile-regex` if it will be
used more than once.

## Building and testing

With [deft](https://opendylan.org/package/deft/):

```
deft update
deft build re2-test-suite
_build/bin/re2-test-suite
```

## API

All public names are exported from the `re2` module of the `re2` library.

### Compiling

`compile-regex (pattern, #key case-insensitive?, multiline?, dot-all?, ungreedy?, literal?) => (regex)`

Compiles `pattern`, signaling `<regex-error>` if it is invalid. The keyword
options set the initial flags (equivalent to starting the pattern with
`(?i)`, `(?m)`, `(?s)` or `(?U)`). `literal?: #t` treats the whole pattern as
literal text.

`<regex>` accessors: `regex-pattern`, `regex-group-count` (not counting
group 0), `regex-group-names` (a vector indexed by group number, `#f` for
unnamed groups), `regex-group-index(regex, name)`.

`regex-quote (text) => (pattern)` escapes all metacharacters in `text`.

`<regex-error>` is a subclass of `<simple-error>` with accessors
`regex-error-pattern` and `regex-error-position`.

### Matching

* `regex-search (pattern, text, #key start, end) => (match-or-#f)`: the
  leftmost-first match anywhere in `text` (RE2's `PartialMatch`).
* `regex-full-match (pattern, text, #key start, end) => (match-or-#f)`: matches
  only if the pattern matches all of the text (RE2's `FullMatch`).
* `regex-matches? (pattern, text, #key start, end, full?) => (boolean)`: like
  the above but faster, because submatch positions aren't tracked.
* `regex-find-all (pattern, text, #key start, end, count) => (matches)` and
  `do-regex-matches (function, pattern, text, #key start, end, count)`: all
  successive non-overlapping matches. As in RE2 and Go, an empty match
  immediately after a previous match is skipped.

When `start` or `end` are given the text is treated as if it ended at `end`
(so `$` and `\z` match there), but `^` and `\A` still only match at index 0.

`<regex-match>` accessors take a group number (0 is the whole match) or a
group name: `match-group(match, group)` returns the matched text or `#f` if
the group didn't participate; `match-group-start` and `match-group-end`
return its indexes; `match-groups(match)` returns all groups as a vector;
`match-group-count(match)`.

### Replacing and splitting

* `regex-replace (pattern, text, replacement, #key count) => (new-text)`:
  replaces each match (or the first `count`). `replacement` is either a string,
  in which `\0` through `\9` stand for groups and `\\` for a backslash (RE2
  rewrite syntax), or a function that takes a `<regex-match>` and returns a
  string.
* `regex-split (pattern, text, #key count) => (parts)`: splits `text` around
  matches, with the same semantics as Go's `regexp.Split`.

## Syntax

The supported syntax is RE2's:

| Syntax | Meaning |
|---|---|
| `x*` `x+` `x?` `x{n}` `x{n,}` `x{n,m}` | repetition (greedy); add `?` for non-greedy. Counts may not exceed 1000. |
| `x\|y`, `(re)`, `(?P<name>re)`, `(?<name>re)`, `(?:re)` | alternation and groups |
| `(?flags)`, `(?flags:re)` | set flags `i` (case-insensitive), `m` (multi-line), `s` (`.` matches `\n`), `U` (ungreedy); `-` clears them |
| `.` `[abc]` `[^a-z]` `[[:alpha:]]` `\d \D \s \S \w \W` | character classes (ASCII, as in RE2) |
| `^` `$` `\A` `\z` `\b` `\B` | assertions. Without `(?m)`, `$` matches only at the very end of the text (unlike Perl it does not match before a final newline). |
| `\n \t \r \f \v \a`, `\x7F`, `\x{10FFFF}`, `\123`, `\Q...\E` | escapes |

Errors (as in RE2): backreferences (`\1`), lookahead and lookbehind,
possessive and double quantifiers (`a**`, `a*+`), and unknown escapes.

## Status and limitations

This is an initial implementation. Known differences from RE2:

* Strings are matched character by character. For a `<byte-string>` each byte
  is one character, so UTF-8 encoded text is matched byte-wise (like RE2's
  Latin-1 mode) rather than by code point.
* Unicode character classes (`\pL`, `\p{Greek}`, etc.) aren't supported yet;
  only `\p{Any}` is. Case-insensitive matching folds ASCII letters (plus the
  long s and the Kelvin sign) rather than doing full Unicode case folding.
* RE2's `longest_match` (POSIX leftmost-longest) mode isn't implemented.
* RE2 picks among several engines (DFA, one-pass, bit-state backtracker) for
  speed. Only the Pike VM is implemented so far, with two optimizations:
  patterns anchored with `^` are only tried at the start, and positions that
  can't start a match are skipped using the set of possible first characters.
  A lazy DFA for the common no-captures case is the obvious next step.

The table-driven tests in `tests/cases.dylan` were generated by running each
case through the RE2 C++ library (see `tests/generate-cases.py`).
