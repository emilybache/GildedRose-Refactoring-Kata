:- use_module(gildedrose).

:- begin_tests(update_quality).

test(foo_1) :- update_quality([("foo", 0, 0)], [("fixme", _, _)]).

:- end_tests(update_quality).
