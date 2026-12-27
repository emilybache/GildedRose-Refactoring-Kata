:- module(gildedrose, [item_to_string/2, write_items/1, update_quality/2]).

item_to_string(Item, ResultString) :-
    Item = (Name, SellIn, Quality),
    atom_concat(Name, ", ", R1),
    atom_concat(SellIn, ", ", R2),
    atom_concat(R1, R2, R3),
    atom_concat(R3, Quality, ResultString).

update_quality([], []).
update_quality([Item|RemainingItems], [Result|MoreResults]) :-
    % Update a single item.
    Item = (Name, SellIn, Quality),

    (Name \== "Aged Brie", Name \== "Backstage passes to a TAFKAL80ETC concert" ->
        (Quality > 0 ->
            (Name \== "Sulfuras, Hand of Ragnaros" -> Q4 is Quality - 1 ; Q4 is Quality)
        ; Q4 is Quality)
    ;   (Quality < 50 ->
            Q2 is Quality + 1,

            (Name == "Backstage passes to a TAFKAL80ETC concert" ->
                (SellIn < 11 ->
                    (Q2 < 50 -> Q3 is Q2 + 1 ; Q3 is Q2)
                ; Q3 is Q2),

                (SellIn < 6 ->
                    (Q3 < 50 -> Q4 is Q3 + 1 ; Q4 is Q3)
                ; Q4 is Q3)
            ; Q4 is Q2)
        ; Q4 is Quality)),

    (Name \== "Sulfuras, Hand of Ragnaros" -> NewSellIn is SellIn - 1 ; NewSellIn is SellIn),

    (NewSellIn < 0 ->
        (Name \== "Aged Brie" ->
            (Name \== "Backstage passes to a TAFKAL80ETC concert" ->
                (Q4 > 0 ->
                    (Name \== "Sulfuras, Hand of Ragnaros" -> Q5 is Q4 - 1 ; Q5 is Q4)
                ; Q5 is Q4)
            ; Q5 is Q4 - Q4)
        ; (Q4 < 50 -> Q5 is Q4 + 1 ; Q5 is Q4))
    ; Q5 is Q4),

    Result = (Name, NewSellIn, Q5),

    update_quality(RemainingItems, MoreResults).

write_items([]).
write_items([Item|Remaining]) :-
    item_to_string(Item, ItemString),
    write(ItemString), nl,
    write_items(Remaining).
