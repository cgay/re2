Module: re2-test-suite
Synopsis: Test helpers.

// Make a string from code points. Used for test data that can't be written
// as a byte-string literal.
define function ustr (#rest codes) => (s :: <string>)
  let wide? = any?(method (code) code > 255 end, codes);
  let s = make(if (wide?) <unicode-string> else <byte-string> end,
               size: codes.size);
  for (code in codes, i from 0)
    s[i] := as(<character>, code);
  end;
  s
end function;

// Return a <byte-string> version of `s` in which characters above 255 are
// written as \x{...}. Formatting a <unicode-string> with format-to-string
// crashes, so use this before formatting strings that may be wide.
define function printable (s :: <string>) => (s :: <byte-string>)
  let parts = make(<stretchy-vector>);
  for (c in s)
    let code = as(<integer>, c);
    if (code > 255)
      for (b in format-to-string("\\x{%x}", code)) add!(parts, b) end;
    else
      add!(parts, c);
    end;
  end;
  as(<byte-string>, parts)
end function;

// Describe a pattern and input for assertion messages.
define function describe (pattern :: <string>, input :: <string>) => (s :: <string>)
  format-to-string("pattern %= on input %=", printable(pattern), printable(input))
end function;

// Check the result of a match against the expected groups, a vector of
// strings (or #f for groups that didn't participate), or #f if no match was
// expected.
define function check-match-result
    (description :: <string>, match :: false-or(<regex-match>),
     expected :: false-or(<sequence>))
  if (expected)
    if (match)
      assert-equal(as(<simple-object-vector>, expected), match-groups(match),
                   description);
    else
      assert-true(#f, concatenate(description, ": expected a match"));
    end;
  else
    assert-false(match, concatenate(description, ": expected no match"));
  end;
end function;
