# cs3110-final-proj-lin-hwang-jun

This is our (Bryant, Elliot, and Jaywu) CS 3110 final project in OCaml.

This project presents a digital rendition of the classic Connect 4
game, featuring both player-versus-player (PvP) and single-player 
modes where the user can challenge an AI opponent.  The game 
incorporates interactive elements such as hints to suggest optimal 
moves and sound effects to enhance the gameplay experience. People 
familiar with Connect 4 will know that it is a solved game, but 
rather than having an enormous precomputed table of perfect moves, 
the AI opponent is designed using the minimax with alpha-beta 
pruning up to a depth of 6 to provide a challenging yet fair gaming
experience.

## Usage

```dune exec bin/main.exe```

Click a column to play a piece in that column. The hint button will
display a message in the top left when clicked, saying which column
is deemed the best.