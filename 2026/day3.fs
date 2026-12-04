1024 constant max-line
create line-buffer max-line 2 + allot
0 value fd-in

0 value part-1-count
0 value part-2-count

\ there are 1632 trees in our data, so this should be enough space
create coord-list 4000 cells allot
0 value coord-list-count
32767 value min-x
32767 value min-y
0 value max-x
0 value max-y
0 value current-row
0 value ncols

create tree-flags 20000 allot

: sneak ( x y i -- i x y)
    rot rot
;

: reset-puzzle
    0 to part-1-count
    0 to part-2-count
    0 to coord-list-count
    32767 to min-x
    32767 to min-y
    0 to max-x
    0 to max-y
    0 to current-row
    0 to ncols
    tree-flags 20000 erase
;

: put-coord ( x y -- )
    2dup min-y min to min-y
    min-x min to min-x
    2dup max-y max to max-y
    max-x max to max-x
    swap coord-list-count 2 * cells coord-list + tuck ! cell+ !
    coord-list-count 1+ to coord-list-count
;

: get-coord ( n -- x y )
    2 * cells coord-list + dup @ swap cell+ @
;

: is-in-bounds? ( x y -- x y f )
    dup min-y < over max-y > or if false exit then
    over dup min-x < over max-x > or if drop false exit then
    drop
    true
;

: has-tree? ( x y -- f )
    false { tree-found }
    is-in-bounds? if
        ncols * + tree-flags + c@ if true to tree-found then
    else
        2drop
    then
    tree-found ;

: process-line ( c-addr u -- )
    dup to ncols
    0 do
        dup i + c@ '#' = if
            i current-row put-coord
            1 current-row ncols * i + tree-flags + c!
        then
    loop
    current-row 1+ to current-row
    \ get rid of the line
    drop
;

: part-1 ( -- )
    coord-list-count 1- 0 do
        i get-coord
        coord-list-count i 1+ do
            i get-coord dup 3 pick
            = if
                over 4 pick -
                dup { dx } +
                2dup has-tree? 
                sneak swap dx - swap has-tree?
                and if
                    part-1-count 1+ to part-1-count
                then
            else
                2drop
            then
        loop
        2drop \ lose the previous coordinates
    loop
    part-1-count ." Part 1: " . cr
;

: part-2 ( -- )
    coord-list-count 1- 0 do
        i get-coord
        coord-list-count i 1+ do
            i get-coord over 4 pick
            > if
                over 4 pick - { dx }
                dup 3 pick - { dy }
                over dy - over dx +
                has-tree? if
                    3 pick dy - 3 pick dx +
                    has-tree? if
                        part-2-count 1+ to part-2-count
                    then
                then
            then
            2drop
        loop
        2drop \ lose the previous coordinates
    loop
    part-2-count ." Part 2: " . cr
;


: read-ascii-file ( c-addr u -- )
reset-puzzle
r/o open-file throw to fd-in
begin
    line-buffer max-line fd-in read-line throw
while ( u2 )
    \ Stack has u2 (length of the line read)
    line-buffer swap process-line
repeat
drop \ Drop the final 0 length returned at EOF
fd-in close-file throw 
cr part-1 part-2 ;
