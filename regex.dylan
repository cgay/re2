Module: re2-impl
Synopsis: The public API: compiling regexes, searching, replacing and splitting.
Copyright: See LICENSE file in this distribution.

//// Regexes

define sealed class <regex> (<object>)
  constant slot regex-pattern :: <string>, required-init-keyword: pattern:;
  constant slot regex-program :: <program>, required-init-keyword: program:;
  // Number of capturing groups, not counting group 0 (the whole match).
  constant slot regex-group-count :: <integer>, required-init-keyword: group-count:;
  // Element i is the name of group i, or #f. Element 0 is always #f.
  constant slot regex-group-names :: <simple-object-vector>,
    required-init-keyword: group-names:;
end class;

// Compile `pattern` into a <regex>. Signals <regex-error> if the pattern is
// invalid. The keyword arguments set the initial flags, which (except for
// literal?) may also be changed within the pattern with (?flags).
define function compile-regex
    (pattern :: <string>,
     #key case-insensitive? :: <boolean>,
          multiline? :: <boolean>,
          dot-all? :: <boolean>,
          ungreedy? :: <boolean>,
          literal? :: <boolean>)
 => (regex :: <regex>)
  let flags = logior(if (case-insensitive?) $flag-case-insensitive else 0 end,
                     if (multiline?) $flag-multiline else 0 end,
                     if (dot-all?) $flag-dot-all else 0 end,
                     if (ungreedy?) $flag-ungreedy else 0 end,
                     if (literal?) $flag-literal else 0 end);
  let (node, group-count, group-names) = parse-regex(pattern, flags: flags);
  make(<regex>,
       pattern: pattern,
       program: compile-program(pattern, node, group-count),
       group-count: group-count,
       group-names: group-names)
end function;

// Return the number of the group named `name`, or #f.
define function regex-group-index
    (regex :: <regex>, name :: <string>) => (index :: false-or(<integer>))
  let names = regex.regex-group-names;
  block (return)
    for (i from 1 below names.size)
      if (names[i] = name)
        return(i);
      end;
    end;
    #f
  end
end function;

// Most functions accept either a <regex> or a pattern string.
define constant <pattern> = type-union(<regex>, <string>);

define generic as-regex (pattern :: <pattern>) => (regex :: <regex>);

define method as-regex (regex :: <regex>) => (regex :: <regex>)
  regex
end method;

define method as-regex (pattern :: <string>) => (regex :: <regex>)
  compile-regex(pattern)
end method;

// Return `text` with all regex metacharacters escaped, so that the result,
// used as a pattern, matches `text` literally.
define function regex-quote (text :: <string>) => (pattern :: <string>)
  let parts = make(<stretchy-vector>);
  for (c in text)
    let code = as(<integer>, c);
    if (code = 0)
      add!(parts, "\\x00");
    elseif (code >= 128 | word-code?(code))
      add!(parts, make(type-for-copy(text), size: 1, fill: c));
    else
      add!(parts, "\\");
      add!(parts, make(type-for-copy(text), size: 1, fill: c));
    end;
  end;
  join-strings(parts)
end function;


//// Matches

define sealed class <regex-match> (<object>)
  constant slot match-regex :: <regex>, required-init-keyword: regex:;
  constant slot match-text :: <string>, required-init-keyword: text:;
  // Start and end positions of each group, #f if the group didn't
  // participate in the match.
  constant slot match-slots :: <simple-object-vector>, required-init-keyword: slots:;
end class;

define function group-number
    (m :: <regex-match>, group :: type-union(<integer>, <string>)) => (n :: <integer>)
  let n = if (instance?(group, <string>))
            regex-group-index(m.match-regex, group)
              | error("no group named %= in regex %=", group, m.match-regex.regex-pattern)
          else
            group
          end;
  if (n < 0 | n > m.match-regex.regex-group-count)
    error("invalid group number %d for regex %=", n, m.match-regex.regex-pattern);
  end;
  n
end function;

// The number of groups in the match's regex, not counting group 0.
define function match-group-count (m :: <regex-match>) => (count :: <integer>)
  m.match-regex.regex-group-count
end function;

// The start index of the group in the text, or #f if it didn't participate.
// `group` may be a group number (0 for the whole match) or a group name.
define function match-group-start
    (m :: <regex-match>, group :: type-union(<integer>, <string>))
 => (start :: false-or(<integer>))
  m.match-slots[2 * group-number(m, group)]
end function;

// The end index of the group in the text, or #f if it didn't participate.
define function match-group-end
    (m :: <regex-match>, group :: type-union(<integer>, <string>))
 => (_end :: false-or(<integer>))
  m.match-slots[2 * group-number(m, group) + 1]
end function;

// The text matched by `group`, or #f if the group didn't participate.
define function match-group
    (m :: <regex-match>, group :: type-union(<integer>, <string>))
 => (text :: false-or(<string>))
  let n = group-number(m, group);
  let start = m.match-slots[2 * n];
  let _end = m.match-slots[2 * n + 1];
  start & _end & copy-sequence(m.match-text, start: start, end: _end)
end function;

// A vector of the text matched by each group, starting with group 0.
define function match-groups (m :: <regex-match>) => (groups :: <simple-object-vector>)
  let groups = make(<simple-object-vector>, size: match-group-count(m) + 1);
  for (i from 0 to match-group-count(m))
    groups[i] := match-group(m, i);
  end;
  groups
end function;


//// Searching

define function check-bounds
    (text :: <string>, start :: <integer>, _end :: false-or(<integer>))
 => (start :: <integer>, _end :: <integer>)
  let _end = _end | text.size;
  if (start < 0 | _end > text.size | start > _end)
    error("invalid bounds start: %d, end: %d for string of size %d",
          start, _end, text.size);
  end;
  values(start, _end)
end function;

define function search-internal
    (regex :: <regex>, text :: <string>, start :: <integer>, _end :: <integer>,
     anchor-start? :: <boolean>, anchor-end? :: <boolean>)
 => (match :: false-or(<regex-match>))
  let slots = pike-vm-search(regex.regex-program, text, start, _end,
                             anchor-start?: anchor-start?,
                             anchor-end?: anchor-end?);
  slots & make(<regex-match>, regex: regex, text: text, slots: slots)
end function;

// Search `text` for the leftmost-first match of `pattern`, considering only
// the characters between `start` and `end`. Return a <regex-match> or #f.
// As in Python, the text is treated as though it ended at `end`, but ^ and \A
// still only match at index 0.
define function regex-search
    (pattern :: <pattern>, text :: <string>,
     #key start :: <integer> = 0, end: _end :: false-or(<integer>))
 => (match :: false-or(<regex-match>))
  let (start, _end) = check-bounds(text, start, _end);
  search-internal(as-regex(pattern), text, start, _end, #f, #f)
end function;

// Return a <regex-match> if `pattern` matches all of `text` between `start`
// and `end`, otherwise #f. (RE2's FullMatch.)
define function regex-full-match
    (pattern :: <pattern>, text :: <string>,
     #key start :: <integer> = 0, end: _end :: false-or(<integer>))
 => (match :: false-or(<regex-match>))
  let (start, _end) = check-bounds(text, start, _end);
  search-internal(as-regex(pattern), text, start, _end, #t, #t)
end function;

// Return #t if `pattern` matches somewhere in `text` (or, if full? is true,
// matches all of it). This is faster than regex-search because capture
// positions aren't tracked.
define function regex-matches?
    (pattern :: <pattern>, text :: <string>,
     #key start :: <integer> = 0, end: _end :: false-or(<integer>),
          full? :: <boolean>)
 => (matches? :: <boolean>)
  let (start, _end) = check-bounds(text, start, _end);
  pike-vm-search(as-regex(pattern).regex-program, text, start, _end,
                 anchor-start?: full?, anchor-end?: full?, slot-count: 0)
    & #t
end function;

// Call `function` on each successive non-overlapping match of `pattern` in
// `text`, stopping after `count` matches if `count` is given. As in RE2 and
// Go, an empty match immediately after a previous match is ignored.
define function do-regex-matches
    (function :: <function>, pattern :: <pattern>, text :: <string>,
     #key start :: <integer> = 0, end: _end :: false-or(<integer>),
          count :: false-or(<integer>))
 => ()
  let regex = as-regex(pattern);
  let (start, _end) = check-bounds(text, start, _end);
  let pos = start;
  let prev-end = -1;
  let n = 0;
  block (done)
    while (pos <= _end & (~count | n < count))
      let m = search-internal(regex, text, pos, _end, #f, #f);
      if (~m)
        done();
      end;
      let mstart :: <integer> = m.match-slots[0];
      let mend :: <integer> = m.match-slots[1];
      let accept? = #t;
      if (mend = mstart)
        // Empty match. Don't allow one right after the previous match.
        if (mstart = prev-end)
          accept? := #f;
        end;
        pos := mend + 1;
      else
        pos := mend;
      end;
      prev-end := mend;
      if (accept?)
        function(m);
        n := n + 1;
      end;
    end while;
  end block;
end function;

// Return a vector of all successive non-overlapping matches of `pattern` in
// `text`. See do-regex-matches.
define function regex-find-all
    (pattern :: <pattern>, text :: <string>,
     #key start :: <integer> = 0, end: _end :: false-or(<integer>),
          count :: false-or(<integer>))
 => (matches :: <simple-object-vector>)
  let matches = make(<stretchy-vector>);
  do-regex-matches(method (m) add!(matches, m) end,
                   pattern, text, start: start, end: _end, count: count);
  as(<simple-object-vector>, matches)
end function;


//// Replacing

// Return a copy of `text` with matches of `pattern` replaced. If
// `replacement` is a string, \0 through \9 in it are replaced by the text of
// the corresponding group (empty if the group didn't participate) and \\ by a
// backslash, as in RE2's rewrite strings. If `replacement` is a function, it
// is called with each <regex-match> and must return the replacement string.
// At most `count` matches are replaced if `count` is given; otherwise all are.
define function regex-replace
    (pattern :: <pattern>, text :: <string>, replacement :: type-union(<string>, <function>),
     #key count :: false-or(<integer>))
 => (new-text :: <string>)
  let regex = as-regex(pattern);
  let rewrite
    = if (instance?(replacement, <string>))
        parse-rewrite(regex, replacement)
      end;
  let parts = make(<stretchy-vector>);
  let last-end = 0;
  do-regex-matches(method (m :: <regex-match>)
                     add!(parts, copy-sequence(text, start: last-end, end: m.match-slots[0]));
                     if (rewrite)
                       for (piece in rewrite)
                         add!(parts, if (instance?(piece, <integer>))
                                       match-group(m, piece) | ""
                                     else
                                       piece
                                     end);
                       end;
                     else
                       add!(parts, replacement(m));
                     end;
                     last-end := m.match-slots[1];
                   end,
                   regex, text, count: count);
  add!(parts, copy-sequence(text, start: last-end));
  join-strings(parts)
end function;

// Parse a rewrite string into a vector of literal strings and group numbers.
define function parse-rewrite
    (regex :: <regex>, rewrite :: <string>) => (pieces :: <simple-object-vector>)
  let pieces = make(<stretchy-vector>);
  let literal-start = 0;
  let i = 0;
  while (i < rewrite.size)
    if (rewrite[i] = '\\')
      if (i > literal-start)
        add!(pieces, copy-sequence(rewrite, start: literal-start, end: i));
      end;
      let c = (i + 1 < rewrite.size) & rewrite[i + 1];
      if (c = '\\')
        add!(pieces, "\\");
      elseif (c & c >= '0' & c <= '9')
        let n = as(<integer>, c) - as(<integer>, '0');
        if (n > regex.regex-group-count)
          regex-error(rewrite, i,
                      "invalid rewrite string: \\%d but regex %= has only %d groups",
                      n, regex.regex-pattern, regex.regex-group-count);
        end;
        add!(pieces, n);
      else
        regex-error(rewrite, i,
                    "invalid rewrite string: \\ must be followed by a digit or \\");
      end;
      i := i + 2;
      literal-start := i;
    else
      i := i + 1;
    end;
  end;
  if (literal-start < rewrite.size)
    add!(pieces, copy-sequence(rewrite, start: literal-start));
  end;
  as(<simple-object-vector>, pieces)
end function;


//// Splitting

// Split `text` around matches of `pattern`, returning a vector of the
// substrings between matches. If `count` is given, at most `count` substrings
// are returned, the last one being the unsplit remainder. Follows the
// semantics of Go's regexp.Split.
define function regex-split
    (pattern :: <pattern>, text :: <string>, #key count :: false-or(<integer>))
 => (parts :: <simple-object-vector>)
  let regex = as-regex(pattern);
  if (count = 0)
    #[]
  elseif (text.size = 0)
    vector("")
  else
    let parts = make(<stretchy-vector>);
    let beg = 0;
    let _end = 0;
    block (done)
      do-regex-matches(method (m :: <regex-match>)
                         if (count & parts.size = count - 1)
                           done();
                         end;
                         _end := m.match-slots[0];
                         if (m.match-slots[1] ~= 0)
                           add!(parts, copy-sequence(text, start: beg, end: _end));
                         end;
                         beg := m.match-slots[1];
                       end,
                       regex, text);
    end block;
    if (_end ~= text.size)
      add!(parts, copy-sequence(text, start: beg));
    end;
    as(<simple-object-vector>, parts)
  end
end function;
