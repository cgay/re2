Module: re2-test-suite
Synopsis: Tests for character classes.

define function ranges-of (cc :: <char-class>) => (ranges :: <list>)
  map-as(<list>, method (p) list(head(p), tail(p)) end, class-pairs(cc))
end function;

define test test-make-char-class-normalizes ()
  let cc = make-char-class(list(pair(10, 20), pair(5, 7), pair(8, 9), pair(15, 30), pair(40, 39)));
  assert-equal(list(list(5, 30)), ranges-of(cc));
  assert-true(class-contains?(cc, 5));
  assert-true(class-contains?(cc, 30));
  assert-false(class-contains?(cc, 31));
  assert-false(class-contains?(cc, 4));
end test;

define test test-class-contains-large-code-points ()
  let cc = char-class-from-bounds(65, 90, 300, 400, 1000, 1000, #x10000, #x10FFFF);
  assert-true(class-contains?(cc, 300));
  assert-true(class-contains?(cc, 350));
  assert-true(class-contains?(cc, 400));
  assert-false(class-contains?(cc, 401));
  assert-true(class-contains?(cc, 1000));
  assert-false(class-contains?(cc, 999));
  assert-false(class-contains?(cc, 1001));
  assert-true(class-contains?(cc, #x10FFFF));
end test;

define test test-negate-char-class ()
  let cc = negate-char-class(char-class-from-bounds(0, 9, 11, 20));
  assert-equal(list(list(10, 10), list(21, $max-code-point)), ranges-of(cc));
  assert-equal(list(list(0, $max-code-point)),
               ranges-of(negate-char-class(make-char-class(#()))));
end test;

define test test-union-char-classes ()
  let cc = union-char-classes(char-class-from-bounds(1, 5), char-class-from-bounds(6, 9, 20, 30));
  assert-equal(list(list(1, 9), list(20, 30)), ranges-of(cc));
end test;

define test test-fold-char-class ()
  assert-equal(list(list(65, 67), list(97, 99)),
               ranges-of(fold-char-class(char-class-from-bounds(97, 99))));
  // k folds to K and to the Kelvin sign.
  assert-equal(list(list(75, 75), list(107, 107), list(#x212A, #x212A)),
               ranges-of(fold-char-class(char-class-from-bounds(107, 107))));
  // Digits don't fold.
  assert-equal(list(list(48, 57)),
               ranges-of(fold-char-class(char-class-from-bounds(48, 57))));
end test;
