# How to contribute to aima-scala

1. Pick an [open issue](https://github.com/aimacode/aima-scala/issues), or a row of the [index of algorithms](README.md#index-of-algorithms) whose Code or Tests cell is missing.
2. Follow the pseudocode of the book, which is in [aima-pseudocode](https://github.com/aimacode/aima-pseudocode), and the style of the code around it in `core/src/main/scala`.
3. Fork the repository, add the code and a specs2 specification of it under `core/src/test/scala`, run the tests with `sbt test` (after `git submodule update --init` for the datasets of aima-data), format the code with `sbt scalafmt`, and open a pull request (one change per pull request) that links the issue of the figure it implements.
