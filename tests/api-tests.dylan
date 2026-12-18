Module: re2-test-suite
Synopsis: Tests for the public API.

define test test-compile-regex-options ()
  assert-true(regex-search(compile-regex("abc", case-insensitive?: #t), "xABC"));
  assert-true(regex-search(compile-regex("^b", multiline?: #t), "a\nb"));
  assert-true(regex-search(compile-regex("a.b", dot-all?: #t), "a\nb"));
  assert-equal("a", match-group(regex-search(compile-regex("a+", ungreedy?: #t), "aaa"), 0));
  assert-true(regex-search(compile-regex("a.b*", literal?: #t), "xa.b*"));
  assert-false(regex-search(compile-regex("a.b*", literal?: #t), "axb"));
end test;

define test test-regex-accessors ()
  let regex = compile-regex("(?P<year>\\d+)-(\\d+)-(?P<day>\\d+)");
  assert-equal("(?P<year>\\d+)-(\\d+)-(?P<day>\\d+)", regex-pattern(regex));
  assert-equal(3, regex-group-count(regex));
  assert-equal(vector(#f, "year", #f, "day"), regex-group-names(regex));
  assert-equal(1, regex-group-index(regex, "year"));
  assert-equal(3, regex-group-index(regex, "day"));
  assert-false(regex-group-index(regex, "month"));
end test;

define test test-match-accessors ()
  let m = regex-search("(?P<year>\\d+)-(\\d+)-(?P<day>\\d+)(x)?", "on 2026-12-18.");
  assert-true(m);
  assert-equal(4, match-group-count(m));
  assert-equal("2026-12-18", match-group(m, 0));
  assert-equal("2026", match-group(m, "year"));
  assert-equal("12", match-group(m, 2));
  assert-equal("18", match-group(m, "day"));
  assert-false(match-group(m, 4));
  assert-equal(3, match-group-start(m, 0));
  assert-equal(13, match-group-end(m, 0));
  assert-equal(8, match-group-start(m, 2));
  assert-equal(10, match-group-end(m, 2));
  assert-false(match-group-start(m, 4));
  assert-signals(<error>, match-group(m, 5));
  assert-signals(<error>, match-group(m, "nope"));
end test;

define test test-search-bounds ()
  assert-equal(3, match-group-start(regex-search("a", "abcabc", start: 1), 0));
  assert-false(regex-search("a", "abcabc", start: 1, end: 3));
  // The text is treated as ending at end:, so $ matches there...
  assert-true(regex-search("b$", "abc", end: 2));
  // ...but ^ only matches at index 0.
  assert-false(regex-search("^b", "abc", start: 1));
  assert-true(regex-search("(?m)^b", "a\nb", start: 2));
  assert-true(regex-full-match("bc", "abcd", start: 1, end: 3));
  assert-signals(<error>, regex-search("a", "abc", start: 4));
  assert-signals(<error>, regex-search("a", "abc", end: 4));
end test;

define test test-regex-find-all ()
  local method find-all (pattern, text, #rest args)
          map(rcurry(match-group, 0), apply(regex-find-all, pattern, text, args))
        end;
  assert-equal(#["a", "a", "a"], find-all("a", "banana"));
  assert-equal(#["an", "an"], find-all("an", "banana"));
  assert-equal(#["", "", "", ""], find-all("x*", "abc"));
  // An empty match right after a non-empty match is ignored (as in RE2 and Go).
  assert-equal(#["", "b", "", ""], find-all("b*", "abcd"));
  assert-equal(#["aa", "aa"], find-all("a*", "aabaa") );
  assert-equal(#["a"], find-all("a", "banana", count: 1));
  assert-equal(#[], find-all("z", "banana"));
end test;

define test test-do-regex-matches ()
  let starts = make(<stretchy-vector>);
  do-regex-matches(method (m) add!(starts, match-group-start(m, 0)) end,
                   "o", "foo boo");
  assert-equal(#[1, 2, 5, 6], as(<simple-object-vector>, starts));
end test;

define test test-regex-replace ()
  assert-equal("b-n-n-", regex-replace("a", "banana", "-"));
  assert-equal("b-nana", regex-replace("a", "banana", "-", count: 1));
  assert-equal("2026/12/18", regex-replace("(\\d+)-(\\d+)-(\\d+)", "2026-12-18", "\\1/\\2/\\3"));
  assert-equal("[banana]", regex-replace(".+", "banana", "[\\0]"));
  assert-equal("a\\b", regex-replace("x", "axb", "\\\\"));
  assert-equal("-a-b-c-", regex-replace("", "abc", "-"));
  assert-equal("-a-c-", regex-replace("b*", "abc", "-"));
  assert-equal("bANANA", regex-replace("a|n", "banana", compose(as-uppercase, rcurry(match-group, 0))));
  assert-equal("x()y", regex-replace("(a)|b", "xby", "(\\1)"));
  assert-signals(<regex-error>, regex-replace("(a)", "a", "\\2"));
  assert-signals(<regex-error>, regex-replace("a", "a", "\\x"));
end test;

define test test-regex-split ()
  assert-equal(#["a", "b", "c"], regex-split(",", "a,b,c"));
  assert-equal(#["a", "b", "c"], regex-split("\\s*,\\s*", "a , b,c"));
  assert-equal(#["a", "b,c"], regex-split(",", "a,b,c", count: 2));
  assert-equal(#["", "a", ""], regex-split(",", ",a,"));
  assert-equal(#["a", "b", "c"], regex-split("", "abc"));
  assert-equal(#[""], regex-split(",", ""));
  assert-equal(#[], regex-split(",", "a,b", count: 0));
  assert-equal(#["abc"], regex-split("x", "abc"));
end test;

define test test-regex-quote ()
  assert-equal("abc_123", regex-quote("abc_123"));
  assert-equal("a\\.b\\*c\\(\\)\\[\\]\\\\", regex-quote("a.b*c()[]\\"));
  assert-equal("\\x00", regex-quote(ustr(0)));
  let special = "1.5-2.0?[x](y){z}^$|+*\\";
  assert-true(regex-full-match(regex-quote(special), special));
end test;

define test test-unicode-strings ()
  let text = ustr(#x3b1, #x3b2, 32, #x3b3);
  let m = regex-search("\\S+$", text);
  assert-true(m);
  assert-equal(ustr(#x3b3), match-group(m, 0));
  assert-equal(3, match-group-start(m, 0));
end test;

// Elements of a <unicode-string> are <unicode-character>s, which aren't ==
// to character literals, so make sure metacharacters still work in wide
// patterns, texts and rewrite strings. (Only integers and booleans are
// compared, because formatting a <unicode-string> in a failure message
// crashes.)
define test test-wide-strings ()
  let text = ustr(97, 10, 256, 98, 10);
  assert-true(regex-matches?(ustr(91, 256, 45, 512, 93, 43), ustr(97, 336, 98)));
  assert-equal(2, regex-find-all(compile-regex("^.", multiline?: #t), text).size);
  assert-equal(2, regex-find-all(compile-regex(".$", multiline?: #t), text).size);
  assert-true(regex-matches?(ustr(91, 91, 58, 97, 108, 112, 104, 97, 58, 93, 93, 256), ustr(120, 256)));
  let replaced = regex-replace("(b)", text, ustr(91, 92, 49, 256, 93));
  assert-equal(8, replaced.size);
  assert-equal(as(<integer>, 'b'), as(<integer>, replaced[4]));
end test;
