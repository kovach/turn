# tic-tac-toe has two players called 'X' and 'O'
+player 'X, +player 'O.

# 'O' takes the first turn
+turn { you 'O }.

# players alternate turns
+you/them 'X 'O, +you/them 'O 'X.
>turn { you A }, A you/them B, +turn { you B }.

# the board has 3 rows and 3 columns
#   comment: @range a b x is a builtin predicate
#     true if a <= x <= b
@range 1 3 N, +row N, +col N.

# each cell on the board is initially empty
# TODO: mark : *{last} / * / *.
row R, col C, +mark 'empty R C.

# on your turn, choose an empty square and mark it with your symbol
~turn {
  you M,
  ?[M](mark 'empty R C),
  +mark M R C              # TODO: make the mark global
}.

# if three cells in a row are marked the same, that player wins
[
  mark M R 1, mark M R 2, mark M R 3 -- win M.  # rows
  mark M 1 R, mark M 2 R, mark M 3 R -- win M.  # columns
  mark M 1 1, mark M 2 2, mark M 3 3 -- win M.  # diagonal
  mark M 1 3, mark M 2 2, mark M 3 1 -- win M.  # diagonal

  player P, win P -- winner P.                  # emptiness is not a winner
].
---
1. # create players and turn
1.
1.
1.
1.
1.
assert 6.
opt 2 [N: 1] [N: 2] [N: 3]. # create board
2.
2.
2.
2.
2.
2.
assert 12.
2.
  2.
    2. 2. 2.
  2.
    2. 2. 2.
  2.
    2. 2. 2.
go 40. 2. # TODO avoid dependence on timestamp id
  3.
  opt 3 [R: 2 C: 2].
  3.
go 77.
1. 2. 2. 2. 2.
go 82. # ~turn 2
assert 27.
