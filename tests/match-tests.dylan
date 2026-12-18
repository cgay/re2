Module: re2-test-suite
Synopsis: Table-driven matching tests. Expected results come from RE2 itself.

define test test-search-cases ()
  for (test-case in $search-cases)
    let (pattern, input, expected) = apply(values, test-case);
    check-match-result(describe(pattern, input), regex-search(pattern, input), expected);
    // regex-matches? must agree with regex-search.
    assert-equal(expected & #t, regex-matches?(pattern, input),
                 concatenate("regex-matches? ", describe(pattern, input)));
  end;
end test;

define test test-full-match-cases ()
  for (test-case in $full-match-cases)
    let (pattern, input, expected) = apply(values, test-case);
    check-match-result(describe(pattern, input), regex-full-match(pattern, input), expected);
    assert-equal(expected & #t, regex-matches?(pattern, input, full?: #t),
                 concatenate("regex-matches? full ", describe(pattern, input)));
  end;
end test;

// Patterns that take exponential time in backtracking matchers must run in
// linear time here.
define test test-no-catastrophic-backtracking ()
  let n = 30;
  let pattern = concatenate(join-repeated("a?", n), join-repeated("a", n));
  let input = join-repeated("a", n);
  assert-true(regex-full-match(pattern, input));
  let long-a = join-repeated("a", 5000);
  assert-false(regex-search("(a+)+b", long-a));
  assert-false(regex-search("(a|aa)*c", long-a));
  assert-true(regex-search("(x+x+)+y", concatenate(join-repeated("x", 2000), "y")));
end test;

define function join-repeated (s :: <string>, n :: <integer>) => (result :: <string>)
  let result = make(<stretchy-vector>);
  for (i from 0 below n)
    for (c in s) add!(result, c) end;
  end;
  as(<byte-string>, result)
end function;
