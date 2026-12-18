Module: re2-impl
Synopsis: Character classes: immutable sets of code points.
Copyright: See LICENSE file in this distribution.

// The largest code point a character class can contain.
define constant $max-code-point :: <integer> = #x10FFFF;

// A <char-class> is an immutable, normalized set of code points. It is
// stored as a flat vector of sorted, non-overlapping, non-adjacent inclusive
// ranges: lo0, hi0, lo1, hi1, ... For speed, membership of code points below
// 256 is precomputed into a table.
define sealed class <char-class> (<object>)
  constant slot class-ranges :: <simple-object-vector>,
    required-init-keyword: ranges:;
  constant slot class-table :: <simple-object-vector>,
    required-init-keyword: table:;
end class;

// Make a normalized <char-class> from a sequence of pairs, head(p) being the
// low end of the range and tail(p) the high end, both inclusive. The pairs may
// be unsorted and may overlap. Pairs with low > high are ignored.
define function make-char-class
    (pairs :: <sequence>) => (cc :: <char-class>)
  let sorted = sort(as(<simple-object-vector>, pairs),
                    test: method (a :: <pair>, b :: <pair>) => (less? :: <boolean>)
                            head(a) < head(b)
                          end);
  let out = make(<stretchy-vector>);
  for (r :: <pair> in sorted)
    let lo :: <integer> = max(0, head(r));
    let hi :: <integer> = min($max-code-point, tail(r));
    if (lo <= hi)
      let n = out.size;
      if (n > 0 & lo <= out[n - 1] + 1)
        out[n - 1] := max(out[n - 1], hi);
      else
        add!(out, lo);
        add!(out, hi);
      end;
    end;
  end;
  let ranges = as(<simple-object-vector>, out);
  let table = make(<simple-object-vector>, size: 256, fill: #f);
  for (i from 0 below ranges.size by 2)
    for (code from ranges[i] to min(ranges[i + 1], 255))
      table[code] := #t;
    end;
  end;
  make(<char-class>, ranges: ranges, table: table)
end function;

// Convenience: make a class from a flat list of inclusive bounds, e.g.
// char-class-from-bounds(48, 57) for [0-9].
define function char-class-from-bounds
    (#rest bounds) => (cc :: <char-class>)
  let pairs = make(<stretchy-vector>);
  for (i from 0 below bounds.size by 2)
    add!(pairs, pair(bounds[i], bounds[i + 1]));
  end;
  make-char-class(pairs)
end function;

define inline function class-contains?
    (cc :: <char-class>, code :: <integer>) => (member? :: <boolean>)
  if (code < 256)
    cc.class-table[code]
  else
    let ranges :: <simple-object-vector> = cc.class-ranges;
    let lo :: <integer> = 0;
    let hi :: <integer> = ash(ranges.size, -1) - 1;
    block (return)
      while (lo <= hi)
        let mid :: <integer> = ash(lo + hi, -1);
        let k :: <integer> = mid * 2;
        if (code < ranges[k])
          hi := mid - 1;
        elseif (code > ranges[k + 1])
          lo := mid + 1;
        else
          return(#t);
        end;
      end;
      #f
    end
  end
end function;

// Return the ranges of `cc` as a list of pairs, the input format of
// make-char-class.
define function class-pairs (cc :: <char-class>) => (pairs :: <list>)
  let ranges = cc.class-ranges;
  let pairs = #();
  for (i from ranges.size - 2 to 0 by -2)
    pairs := pair(pair(ranges[i], ranges[i + 1]), pairs);
  end;
  pairs
end function;

define function class-empty? (cc :: <char-class>) => (empty? :: <boolean>)
  cc.class-ranges.size = 0
end function;

define function class-full? (cc :: <char-class>) => (full? :: <boolean>)
  let r = cc.class-ranges;
  r.size = 2 & r[0] = 0 & r[1] = $max-code-point
end function;

// If the class contains exactly one code point return it, else #f.
define function class-singleton (cc :: <char-class>) => (code :: false-or(<integer>))
  let r = cc.class-ranges;
  r.size = 2 & r[0] = r[1] & r[0]
end function;

define function negate-char-class (cc :: <char-class>) => (cc :: <char-class>)
  let r = cc.class-ranges;
  let out = make(<stretchy-vector>);
  let next :: <integer> = 0;
  for (i from 0 below r.size by 2)
    if (r[i] > next)
      add!(out, pair(next, r[i] - 1));
    end;
    next := r[i + 1] + 1;
  end;
  if (next <= $max-code-point)
    add!(out, pair(next, $max-code-point));
  end;
  make-char-class(out)
end function;

define function union-char-classes (#rest classes) => (cc :: <char-class>)
  let pairs = make(<stretchy-vector>);
  for (cc in classes)
    for (p in class-pairs(cc))
      add!(pairs, p);
    end;
  end;
  make-char-class(pairs)
end function;

// Simple case folding. Folds ASCII letters plus the two non-ASCII code points
// that RE2 folds onto ASCII letters: U+017F (long s) and U+212A (Kelvin sign).
// Full Unicode case folding is not yet implemented.
define function fold-char-class (cc :: <char-class>) => (cc :: <char-class>)
  let pairs = as(<stretchy-vector>, class-pairs(cc));
  local method add-shifted (lo :: <integer>, hi :: <integer>, delta :: <integer>)
          for (p in class-pairs(cc))
            let a = max(head(p), lo);
            let b = min(tail(p), hi);
            if (a <= b)
              add!(pairs, pair(a + delta, b + delta));
            end;
          end;
        end method,
        method add-if-any (codes :: <sequence>)
          if (any?(curry(class-contains?, cc), codes))
            for (code in codes)
              add!(pairs, pair(code, code));
            end;
          end;
        end method;
  add-shifted(97, 122, -32);              // a-z => A-Z
  add-shifted(65, 90, 32);                // A-Z => a-z
  add-if-any(#[107, 75, #x212A]);         // k K KELVIN SIGN
  add-if-any(#[115, 83, #x17F]);          // s S LATIN SMALL LETTER LONG S
  make-char-class(pairs)
end function;

// True if `code` has another case under fold-char-class.
define function code-has-fold? (code :: <integer>) => (folds? :: <boolean>)
  (code >= 65 & code <= 90)
    | (code >= 97 & code <= 122)
    | code = #x17F
    | code = #x212A
end function;

define inline function word-code? (code :: <integer>) => (word? :: <boolean>)
  (code >= 97 & code <= 122)    // a-z
    | (code >= 65 & code <= 90) // A-Z
    | (code >= 48 & code <= 57) // 0-9
    | code = 95                 // _
end function;


//// Predefined classes

define constant $any-class :: <char-class>
  = char-class-from-bounds(0, $max-code-point);
define constant $any-not-newline-class :: <char-class>
  = char-class-from-bounds(0, 9, 11, $max-code-point);

// Perl classes, as defined by RE2 (ASCII only).
define constant $digit-class :: <char-class> = char-class-from-bounds(48, 57);
define constant $space-class :: <char-class>
  = char-class-from-bounds(9, 10, 12, 13, 32, 32);  // [\t\n\f\r ]
define constant $word-class :: <char-class>
  = char-class-from-bounds(48, 57, 65, 90, 95, 95, 97, 122);

// POSIX classes, as defined by RE2.
define constant $posix-classes :: <simple-object-vector>
  = vector(pair("alnum", char-class-from-bounds(48, 57, 65, 90, 97, 122)),
           pair("alpha", char-class-from-bounds(65, 90, 97, 122)),
           pair("ascii", char-class-from-bounds(0, 127)),
           pair("blank", char-class-from-bounds(9, 9, 32, 32)),
           pair("cntrl", char-class-from-bounds(0, 31, 127, 127)),
           pair("digit", char-class-from-bounds(48, 57)),
           pair("graph", char-class-from-bounds(33, 126)),
           pair("lower", char-class-from-bounds(97, 122)),
           pair("print", char-class-from-bounds(32, 126)),
           pair("punct", char-class-from-bounds(33, 47, 58, 64, 91, 96, 123, 126)),
           pair("space", char-class-from-bounds(9, 13, 32, 32)),
           pair("upper", char-class-from-bounds(65, 90)),
           pair("word", char-class-from-bounds(48, 57, 65, 90, 95, 95, 97, 122)),
           pair("xdigit", char-class-from-bounds(48, 57, 65, 70, 97, 102)));

define function find-posix-class (name :: <string>) => (cc :: false-or(<char-class>))
  block (return)
    for (entry :: <pair> in $posix-classes)
      if (head(entry) = name)
        return(tail(entry));
      end;
    end;
    #f
  end
end function;
