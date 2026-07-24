# Lambda Calculus Interpreter

A minimalist REPL and interpreter for the untyped lambda calculus written in Haskell.

## Features
* **Monadic Parsing:** Custom parser combinators built from scratch.
* **Stateful Evaluation:** Uses the `State` monad to handle fresh variable generation during alpha-equivalence transformations.
* **Interactive REPL:** Evaluate lambda expressions directly in the terminal.

## Usage
Run the REPL via Cabal:
`cabal run`

