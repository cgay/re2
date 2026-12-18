Module: re2-test-suite
Synopsis: Tests for the parser.

define function parse-to-string (pattern :: <string>, #key flags = 0) => (s :: <string>)
  node-to-string(parse-regex(pattern, flags: flags))
end function;

define test test-parse-basics ()
  assert-equal("abc", parse-to-string("abc"));
  assert-equal("a|b|c", parse-to-string("a|b|c"));
  assert-equal("a*b+c?", parse-to-string("a*b+c?"));
  assert-equal("a*?b+?c??", parse-to-string("a*?b+?c??"));
  assert-equal("a{2}a{2,}a{2,5}", parse-to-string("a{2}a{2,}a{2,5}"));
  assert-equal("(?:ab)*", parse-to-string("(?:ab)*"));
  assert-equal("(a)(?P<x>b)", parse-to-string("(a)(?P<x>b)"));
  assert-equal("(?:)", parse-to-string(""));
  assert-equal("a(?:b|c)", parse-to-string("a(?:b|c)"));
end test;

define test test-parse-classes ()
  assert-equal("[a-c]", parse-to-string("[abc]"));
  assert-equal("[0-9]", parse-to-string("\\d"));
  assert-equal("[\\x{9}-\\x{a}\\x{c}-\\x{d}\\x{20}]", parse-to-string("\\s"));
  assert-equal("[\\x{0}-\\x{9}\\x{b}-\\x{10ffff}]", parse-to-string("."));
  assert-equal("[\\x{0}-\\x{10ffff}]", parse-to-string("(?s)."));
  assert-equal("[A-Ca-c]", parse-to-string("(?i)[a-c]"));
  assert-equal("[\\]a]", parse-to-string("[]a]"));
  assert-equal("[\\-a]", parse-to-string("[a-]"));
end test;

define test test-parse-flags ()
  assert-equal("[Aa]b", parse-to-string("(?i:a)b"));
  assert-equal("[Aa][Bb]", parse-to-string("(?i)ab"));
  assert-equal("[Aa]b", parse-to-string("(?i)a(?-i)b"));
  assert-equal("a*?", parse-to-string("(?U)a*"));
  assert-equal("[Aa]", parse-to-string("a", flags: $flag-case-insensitive));
  assert-equal("a\\.b", parse-to-string("a.b", flags: $flag-literal));
  assert-equal("\\A", parse-to-string("^"));
  assert-equal("(?m:^)", parse-to-string("(?m)^"));
end test;

define test test-parse-group-count ()
  let (node, count, names) = parse-regex("(a)(?:b)(?P<c>c)((d))");
  assert-equal(4, count);
  assert-equal(vector(#f, #f, "c", #f, #f), names);
end test;

define test test-parse-errors ()
  for (pattern in $error-cases)
    assert-signals(<regex-error>, compile-regex(pattern),
                   format-to-string("%= is an error", pattern));
  end;
  assert-signals(<regex-error>, compile-regex("(?P<n>a)(?P<n>b)"));
  assert-signals(<regex-error>, compile-regex("\\pL"));
end test;

define test test-regex-error-details ()
  let err = block ()
              compile-regex("ab(cd");
              #f
            exception (e :: <regex-error>)
              e
            end;
  assert-true(err);
  assert-equal("ab(cd", regex-error-pattern(err));
  assert-true(regex-error-position(err));
end test;
