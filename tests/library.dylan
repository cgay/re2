Module: dylan-user
Synopsis: Tests for the re2 library.
Copyright: See LICENSE file in this distribution.

define library re2-test-suite
  use common-dylan;
  use re2;
  use testworks;
end library;

define module re2-test-suite
  use common-dylan;
  use re2;
  use re2-impl;
  use simple-format;
  use testworks;
end module;
