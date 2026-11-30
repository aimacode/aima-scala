# How to contribute to aima-scala

1. Pick an [open issue](https://github.com/aimacode/aima-scala/issues), or a row of the [index of algorithms](README.md#index-of-algorithms) whose Code or Tests cell is missing.
2. The pseudocode of every algorithm of the book is in [aima-pseudocode](https://github.com/aimacode/aima-pseudocode); follow it, and the style of the surrounding code in `core/src/main/scala`.
3. Fork the repository, add the code and a specs2 specification of it under `core/src/test/scala`, run the tests with `sbt test` (after `git submodule update --init` for the datasets of aima-data), and open a pull request (one change per pull request).
