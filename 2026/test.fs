\ 1. Define a buffer for the line (+2 bytes required by ANS Forth for CR/LF)
1024 constant max-line
create line-buffer max-line 2 + allot

0 value fd-in

Variable xx
Variable yy
Variable direction ( 0 is north, 1 is east, 2 is south, 3 is west )
Variable visited-count

create visited-coord 10240 2 * CELLS allot ( will store coordinates that have been visited )

: parse-token ( -- )
  \ print the tokens in the string, ignoring terminal commas
  begin
    parse-name
    dup while
        over c@ [char] L = if
          -1
        else
          1
        then
        direction @ + 4 mod direction !
        1 /string
        over over + 1 - c@
        [char] , = if
          1 -
        then
        s>number? if
          d>s
          begin
          dup 0> while
          direction @ case
            0 of -1 yy +! endof
            1 of 1 xx +! endof
            2 of 1 yy +! endof
            3 of -1 xx +! endof
          endcase
          visited-coord visited-count @ 2 CELL * * + dup
          xx @ swap ! \ store x coordinate
          yy @ swap CELL+ ! \ store y coordinate
          1 visited-count +! \ increment visited count

          \ cr
          \ yy @ xx @ direction @ ." direction: " . ." stored at " . ." , " .
          1- repeat
          drop \ index which should be zero now
        else
          2drop
        then
  repeat
  2drop ;

\ redefine process-line for the specific puzzle
: process-line ( c-addr u -- )
  \ tokenize line by spaces, removing a potential terminal comma
  ['] parse-token execute-parsing ;

: part-1 ( -- )
  ." Part 1: " xx @ abs yy @ abs + . cr ;

: check-existing ( -- distance )
  \ we have the index to the current target coords on the stack, that loops through until we have visited every cell
  0 begin
  dup visited-count @ < while
    \ second index starts from 1 + current index
    dup 1+ begin
    dup visited-count @ < while
      \ 2dup swap ." Beep " . ." " . ." Boop " cr
      \ check if the current index matches any existing coordinates
      \ stack at this point is targete index and following index
      over visited-coord swap CELL 2 * * + @ ( x coordinate at target index )
      over visited-coord swap CELL 2 * * + @ ( x coordinate at following index )
      \ continue loop if not equal
      \ stack at this time is index-1 index-2 x-1 x-2
      = if
        \ stack here is index-1 index-2
        \ check y coordinates as well
        over visited-coord swap CELL 2 * * + CELL+ @ ( y coordinate at target index )
        over visited-coord swap CELL 2 * * + CELL+ @ ( y coordinate at following index )
        \ continue loop if not equal
        = if
          \ stack here is index-1 index-2 and we have found a match
          \ put the sum of the absolute values of the coordinates on the stack
          drop ( we don't care about following index anymore )
          visited-coord swap CELL 2 * * + dup @ abs
          swap CELL+ @ abs
          +
          \ and return from the word
          exit
        then
      then
      1+ ( increment following index )
    repeat
    drop \ following index
    1+ \ increment target index
  repeat 
  drop \ nothing found, remove target index
  0 ; \ add zero to the stack just for funsies

: part-2 ( -- )
  ." Part 2: " check-existing . cr ;

\ 3. Main file-reading loop
: read-ascii-file ( c-addr u -- )
  0 xx !
  0 yy !
  0 visited-count !
  0 direction !

  r/o open-file throw to fd-in
  begin
    line-buffer max-line fd-in read-line throw
  while ( u2 )
    \ Stack has u2 (length of the line read)
    line-buffer swap process-line
  repeat
  drop \ Drop the final 0 length returned at EOF
  fd-in close-file throw 
  cr
  part-1 
  part-2 ;
