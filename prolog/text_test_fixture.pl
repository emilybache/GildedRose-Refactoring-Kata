:- initialization(main, main).
:- use_module(gildedrose).

loop(Days, Days, _).
loop(I, Days, Items) :-
    write("-------- day "), write(I), write(" --------"), nl,
    write("name, sellIn, quality"), nl,
    write_items(Items),
    nl,

    update_quality(Items, NextItems),
    NextI is I + 1,
    loop(NextI, Days, NextItems).

main :-
    write("OMGHAI!"), nl,
    Items = [
        ("+5 Dexterity Vest", 10, 20),
        ("Aged Brie", 2, 0),
        ("Elixir of the Mongoose", 5, 7),
        ("Sulfuras, Hand of Ragnaros", 0, 80),
        ("Sulfuras, Hand of Ragnaros", -1, 80),
        ("Backstage passes to a TAFKAL80ETC concert", 15, 20),
        ("Backstage passes to a TAFKAL80ETC concert", 10, 49),
        ("Backstage passes to a TAFKAL80ETC concert", 5, 49),
        % this conjured item does not work properly yet
        ("Conjured Mana Cake", 3, 6)
    ],

    current_prolog_flag(argv, Argv),
    (Argv = [Arg|_] ->
        atom_chars(Arg, ArgChars), number_chars(ArgNumber, ArgChars),
        Days is ArgNumber + 1
    ; Days = 2),

    loop(0, Days, Items).
