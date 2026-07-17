# Mancala Game in Haskell

Terminal-based Mancala board game with AI opponent using the Minimax algorithm.

## About the Game

Mancala is a traditional board game where players sow seeds (stones) across pits and collect them in their store. The player with the most stones in their store at the end wins.

This implementation features:
- Human vs AI gameplay
- Visual board display
- AI using Minimax algorithm with configurable search depth
- Rose tree data structure for game state representation

## Game controls

- Player 1: Enter numbers 1-6 to select a pit on your side
- Player 2: AI automatically selects and plays the best move
- Game ends when all pits on one side are empty
- The player with more stones in their store wins

## How to play

1. The board consists of 12 pits (6 per player) and 2 stores
2. Each pit starts with 4 stones
3. On your turn, select a pit with stones
4. Stones are sown counter-clockwise, one per pit
5. If you drop the last stone in your store, you get another turn
6. If you drop the last stone in an empty pit on your side, you capture that stone and the opposite pit's stones
7. The game ends when one player's pits are empty

## AI implementation

The AI uses the MINIMAX agorithm with a game tree generated to a configurable depth (default: 5).
You can modify the AI search depth in the main function:
```haskell
main = do
    let pocetno = Stanje (4,4,4,4,4,4) (4,4,4,4,4,4) 0 0 Player1
    igra 5 pocetno  -- Change 5 to desired depth (3-7 recommended)
```
