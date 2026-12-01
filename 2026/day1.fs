1024 constant max-line
create line-buffer max-line 2 + allot

0 value fd-in

1000 constant sparse-array-size
create sparse-array sparse-array-size 2 * cells allot

: init-sparse-array ( -- )
sparse-array
sparse-array-size 0 do
    dup i swap ! cell +
    dup 0 swap ! cell +
loop
drop ;

\ shell sort I stole from elsewhere. I'm not proud.

: pair-addr ( base-addr idx -- addr )
2 CELLS * + ;

: count@ ( pair-addr -- count )
CELL+ @ ;

: swap-pairs ( addr1 addr2 -- )
{ addr1 addr2 }
addr1 2@
addr2 2@
addr1 2!
addr2 2! ;

: shell-sort-pairs-desc ( addr n -- )
{ pairs n }
n 2/ 0 0 0 { gap pos left-pair right-pair }

begin gap 0> while
    n gap ?do
    i to pos
    begin
        pos gap >= if
        pairs pos gap - pair-addr to left-pair
        pairs pos pair-addr to right-pair
        left-pair count@ right-pair count@ <
        else
        false
        then
    while
        left-pair right-pair swap-pairs
        pos gap - to pos
    repeat
    loop
    gap 2/ to gap
repeat ;

: part-1 ( -- )
sparse-array sparse-array-size shell-sort-pairs-desc
sparse-array dup @ swap 2 cells + dup @ swap 2 cells + @ * *
." Part 1: " . cr ;

: part-2 ( -- )
sparse-array sparse-array-size 2 * 1- cells +
\ hunt backward for the first non-zero element
begin
dup @ 0= while
    2 cells -
repeat
cell -
dup @ swap 2 cells - dup @ swap 2 cells - @ * *
." Part 2: " . cr ;

: process-line ( c-addr u -- )
s>number? if
    d>s
    \ increment the value at the corresponding index in the sparse array
    \ n on stack
    2 * cells cell +
    \ n addr on stack
    sparse-array + 1 swap +!
then
;

: read-ascii-file ( c-addr u -- )
init-sparse-array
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
