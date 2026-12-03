1024 constant max-line
create line-buffer max-line 2 + allot
0 value fd-in

: color-to-val ( u -- u)
    case
        'r' of 0 endof
        'o' of 1 endof
        'y' of 2 endof
        'g' of 3 endof
        'b' of 4 endof
        'v' of 5 endof
    endcase
;

0 value part-1-distance
0 value part-2-distance

: process-line ( c-addr u -- u )
    dup 6 * 5 - to part-2-distance
    dup 0 do
        part-1-distance
        \ magic happens
        2 pick i + c@ color-to-val over - 1- 6 mod 1+ +
        \ update the global total distance
        to part-1-distance 
    loop
    \ get rid of the line and length
    2drop
;

: part-1 ( -- )
    part-1-distance ." Part 1: " . cr
;

: part-2 ( -- )
    part-2-distance ." Part 2: " . cr
;

: read-ascii-file ( c-addr u -- )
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