# Lambda Calculus Interpreter and SKI Compiler

This project is a Lambda Calculus Interpreter implemented in Haskell. It allows you to parse Lambda Calculus expressions from strings, evaluate them, and perform various operations on them. The interpreter supports both standard Lambda Calculus expressions as well as Church numerals and predefined encodings.

## Features

- **Parsing**: Parse Lambda Calculus expressions from strings using a parser implemented with Parsec library.
- **Evaluation**: Evaluate Lambda Calculus expressions using a nameless representation and reduction rules.
- **Church Numerals**: Support for Church numerals, including parsing and evaluation.
- **Predefined Encodings**: Support for predefined encodings such as `succ`, `pred`, `plus`, `sub`, `true`, `false`, `and`, `or`, and `not`.
- **Error Handling**: Handle parsing errors and invalid expressions gracefully.

## Compile a term to SKI

In the interpreter, prefix an expression with `:ski` to print its translation.
Ordinary input still runs the existing evaluator. Both paths use the same
parser, including Church numerals and the predefined encodings.

```text
> :ski LAMBDA x. x
SKI: I
> :ski LAMBDA x. y
SKI: K y
> :ski LAMBDA x. x x
SKI: S I I
> :ski (LAMBDA x. x) a
SKI: I a
```

The compiler eliminates the innermost binder first. For a binder `x`, it
uses `I` for `x` itself and `K t` whenever `t` is independent of `x`.
Otherwise it uses `S` to pass the argument to both halves of an application.
Free variables survive compilation. The printer quotes free names such as
`"I"` to distinguish them from primitives. SKI output groups applications
to the left, so `S I I` means `(S I) I`.

Compilation stops before reduction. In GHCi, use `step` to perform one
leftmost-outermost reduction at a time, even for terms that might diverge.

```haskell
ghci> import SKI
ghci> step (I :@ Free "a")
Just (Free "a")
ghci> step (Free "a")
Nothing
```

Run `stack test` to check the translation, reduction rules and interpreter.

## Getting Started

To get started with the Lambda Calculus Interpreter, follow these steps:

1. **Clone the Repository**: Clone this repository to your local machine using the following command:
   ```bash
   git clone https://github.com/mcordier/lambda-haskell.git
   ```

2. **Navigate to the Project Directory**: Change directory to the project folder:
   ```bash
   cd lambda-haskell
   ```

3. **Build and Run**: Build and run the project using the Haskell compiler (GHC):
   ```bash
   stack run lambda-exe
   ```

4. **Input Lambda Expressions**: Enter Lambda Calculus expressions when prompted and observe the evaluation results.

## Usage

The Lambda Calculus Interpreter provides a simple command-line interface for interacting with Lambda Calculus expressions. Upon running the `Main` executable, you'll be prompted to input Lambda Calculus expressions. You can enter expressions using standard Lambda Calculus syntax or use predefined encodings such as `succ`, `pred`, etc.

Here's an example of how to run the interpreter:

```bash
stack ghci
ghci> repl
> (@true @true) @false
Result: (LAMBDA t. (LAMBDA f. t))
> (@or @false) @true
Result: (LAMBDA t. (LAMBDA f. t))
> quit
Exiting
ghci> 
```

Upon running the interpreter, you'll see a prompt where you can enter Lambda Calculus expressions:

```
Enter a Lambda Calculus expression:
```

Enter your expression at the prompt and press Enter. The interpreter will then parse and evaluate the expression, displaying the result.

Applications associate to the left. Parenthesize abstractions used as arguments.
The REPL uses weak call by value (10,000 steps) and can stop at an open stuck term.
For full beta reduction, run `Evaluator.normalize 500 "@plus 1 1"` in GHCi.
The first argument limits beta steps. Exhausting it does not prove divergence.
