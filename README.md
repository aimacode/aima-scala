# aima-scala [![tests](https://github.com/aimacode/aima-scala/actions/workflows/tests.yml/badge.svg)](https://github.com/aimacode/aima-scala/actions/workflows/tests.yml) [![license](https://img.shields.io/github/license/aimacode/aima-scala)](LICENSE)

Scala code for the book *[Artificial Intelligence: A Modern Approach](https://aima.cs.berkeley.edu)*. You can use this in conjunction with a course on AI, or for study on your own.

## Installation

The code needs JDK 11 (the version the CI uses) and [sbt](https://www.scala-sbt.org); it is cross-built for the JVM and Scala.js, and sbt downloads Scala 2.13 and the dependencies on the first run.

```bash
git clone https://github.com/aimacode/aima-scala.git
cd aima-scala
sbt test              # compile and run the tests on the JVM and on Scala.js
sbt publishLocal      # install the library as "io.github.aimacode" %% "aima" % "0.1.0-SNAPSHOT"
```

After `publishLocal`, another sbt project can use the library with `libraryDependencies += "io.github.aimacode" %% "aima" % "0.1.0-SNAPSHOT"` (or `%%%` from Scala.js); the packages are `aima.core...`.

## Index of algorithms

The figures are those of the 4th edition; an algorithm that is only in the 3rd edition carries its 3rd-edition figure, and the extras that are not in the book have `—`.
The [issues](https://github.com/aimacode/aima-scala/issues) list the algorithms still to implement, one per figure.

| Figure | Name (in 4th edition) | Code | Tests |
|:---:|:---|:---|:---|
| § 2.2.1 | Performance-Measure, Environment-Simulator | [EnvironmentSimulator](core/src/main/scala/aima/core/agent/EnvironmentSimulator.scala) | [VacuumPerformanceMeasureSpec](core/src/test/scala/aima/core/environment/vacuum/VacuumPerformanceMeasureSpec.scala) |
| § 2.2.1 | Vacuum-Performance-Measure | [VacuumPerformanceMeasure](core/src/main/scala/aima/core/environment/vacuum/VacuumPerformanceMeasure.scala) | [VacuumPerformanceMeasureSpec](core/src/test/scala/aima/core/environment/vacuum/VacuumPerformanceMeasureSpec.scala) |
| 2.3 | Table-Driven-Vacuum-Agent | [TableDrivenVacuumAgentProgram](core/src/main/scala/aima/core/environment/vacuum/TableDrivenVacuumAgentProgram.scala) | [TableDrivenVacuumAgentSpec](core/src/test/scala/aima/core/environment/vacuum/TableDrivenVacuumAgentSpec.scala) |
| §2.4 | Random-Agent | [RandomAgentProgram](core/src/main/scala/aima/core/agent/RandomAgentProgram.scala) | [RandomVacuumAgentSpec](core/src/test/scala/aima/core/environment/vacuum/RandomVacuumAgentSpec.scala) |
| §2.4 | Random-Vacuum-Agent | [RandomVacuumAgentProgram](core/src/main/scala/aima/core/environment/vacuum/RandomVacuumAgentProgram.scala) | [RandomVacuumAgentSpec](core/src/test/scala/aima/core/environment/vacuum/RandomVacuumAgentSpec.scala) |
| 2.7 | Table-Driven-Agent | [TableDrivenAgentProgram](core/src/main/scala/aima/core/agent/TableDrivenAgentProgram.scala) | [TableDrivenVacuumAgentSpec](core/src/test/scala/aima/core/environment/vacuum/TableDrivenVacuumAgentSpec.scala) |
| 2.8 | Reflex-Vacuum-Agent | [SimpleReflexVacuumAgentProgram](core/src/main/scala/aima/core/environment/vacuum/SimpleReflexVacuumAgentProgram.scala) | [SimpleReflexVacuumAgentSpec](core/src/test/scala/aima/core/environment/vacuum/SimpleReflexVacuumAgentSpec.scala) |
| 2.10 | Simple-Reflex-Agent | [SimpleReflexAgentProgram](core/src/main/scala/aima/core/agent/SimpleReflexAgentProgram.scala) | [SimpleReflexVacuumAgentSpec](core/src/test/scala/aima/core/environment/vacuum/SimpleReflexVacuumAgentSpec.scala) |
| 2.12 | Model-Based-Reflex-Agent | [ModelBasedReflexAgentProgram](core/src/main/scala/aima/core/agent/ModelBasedReflexAgentProgram.scala) | [ModelBasedReflexVacuumAgentSpec](core/src/test/scala/aima/core/environment/vacuum/ModelBasedReflexVacuumAgentSpec.scala) |
| 3.1 (3rd ed.) | Simple-Problem-Solving-Agent | [SimpleProblemSolvingAgentProgram](core/src/main/scala/aima/core/agent/SimpleProblemSolvingAgentProgram.scala) | — |
| 3.7 | Tree-Search | [TreeSearch](core/src/main/scala/aima/core/search/uninformed/TreeSearch.scala) | [DepthFirstSearchSpec](core/src/test/scala/aima/core/search/uninformed/DepthFirstSearchSpec.scala) |
| 3.7 | Graph-Search | [GraphSearch](core/src/main/scala/aima/core/search/uninformed/GraphSearch.scala) | [DepthFirstSearchSpec](core/src/test/scala/aima/core/search/uninformed/DepthFirstSearchSpec.scala) |
| 3.9 | Breadth-First-Search | [BreadthFirstSearch](core/src/main/scala/aima/core/search/uninformed/BreadthFirstSearch.scala) | [RomaniaBreadthFirstSearchSpec](core/src/test/scala/aima/core/search/uninformed/RomaniaBreadthFirstSearchSpec.scala) |
| §3.4.3 | Depth-First-Search | [DepthFirstSearch](core/src/main/scala/aima/core/search/uninformed/DepthFirstSearch.scala) | [DepthFirstSearchSpec](core/src/test/scala/aima/core/search/uninformed/DepthFirstSearchSpec.scala) |
| 3.9 | Uniform-Cost-Search | [UniformCostSearch](core/src/main/scala/aima/core/search/uninformed/UniformCostSearch.scala) | [RomaniaUniformCostSearchSpec](core/src/test/scala/aima/core/search/uninformed/RomaniaUniformCostSearchSpec.scala) |
| 3.12 | Depth-Limited-Search | [DepthLimitedTreeSearch](core/src/main/scala/aima/core/search/uninformed/DepthLimitedTreeSearch.scala) | [RomaniaDepthLimitedTreeSearchSpec](core/src/test/scala/aima/core/search/uninformed/RomaniaDepthLimitedTreeSearchSpec.scala) |
| 3.12 | Iterative-Deepening-Search | [IterativeDeepeningSearch](core/src/main/scala/aima/core/search/uninformed/IterativeDeepeningSearch.scala) | [RomaniaIterativeDeepeningSearchSpec](core/src/test/scala/aima/core/search/uninformed/RomaniaIterativeDeepeningSearchSpec.scala) |
| 3.14 | BiBF-Search | [BidirectionalBestFirstSearch](core/src/main/scala/aima/core/search/informed/BidirectionalBestFirstSearch.scala) | [RomaniaBidirectionalBestFirstSearchSpec](core/src/test/scala/aima/core/search/informed/RomaniaBidirectionalBestFirstSearchSpec.scala) |
| 3.7 | Best-First-Search | [BestFirstSearch](core/src/main/scala/aima/core/search/informed/BestFirstSearch.scala) | [BestFirstSearchSpec](core/src/test/scala/aima/core/search/informed/BestFirstSearchSpec.scala) |
| §3.5.1 | Greedy-Best-First-Search | [GreedyBestFirstSearch](core/src/main/scala/aima/core/search/informed/GreedyBestFirstSearch.scala) | [BestFirstSearchSpec](core/src/test/scala/aima/core/search/informed/BestFirstSearchSpec.scala) |
| §3.5.2 | A\*-Search | [AStarSearch](core/src/main/scala/aima/core/search/informed/AStarSearch.scala) | [BestFirstSearchSpec](core/src/test/scala/aima/core/search/informed/BestFirstSearchSpec.scala) |
| §3.5.5 | IDA\* | [IterativeDeepeningAStarSearch](core/src/main/scala/aima/core/search/informed/IterativeDeepeningAStarSearch.scala) | [BestFirstSearchSpec](core/src/test/scala/aima/core/search/informed/BestFirstSearchSpec.scala) |
| 3.22 | Recursive-Best-First-Search | [RecursiveBestFirstSearch](core/src/main/scala/aima/core/search/informed/RecursiveBestFirstSearch.scala) | [RomaniaRecursiveBestFirstSearchSpec](core/src/test/scala/aima/core/search/informed/RomaniaRecursiveBestFirstSearchSpec.scala) |
| §3.5.5 | SMA\* | [SMAStarSearch](core/src/main/scala/aima/core/search/informed/SMAStarSearch.scala) | [RomaniaSMAStarSearchSpec](core/src/test/scala/aima/core/search/informed/RomaniaSMAStarSearchSpec.scala) |
| 4.2 | Hill-Climbing | [HillClimbing](core/src/main/scala/aima/core/search/local/HillClimbing.scala) | [HillClimbingSpec](core/src/test/scala/aima/core/search/local/HillClimbingSpec.scala) |
| 4.4 | Simulated-Annealing | [SimulatedAnnealingSearch](core/src/main/scala/aima/core/search/local/SimulatedAnnealingSearch.scala) | [SimulatedAnnealingSearchSpec](core/src/test/scala/aima/core/search/local/SimulatedAnnealingSearchSpec.scala) |
| §4.1.1 | Stochastic-Hill-Climbing | [StochasticHillClimbing](core/src/main/scala/aima/core/search/local/LocalSearch.scala) | [LocalSearchSpec](core/src/test/scala/aima/core/search/local/LocalSearchSpec.scala) |
| §4.1.1 | First-Choice-Hill-Climbing | [FirstChoiceHillClimbing](core/src/main/scala/aima/core/search/local/LocalSearch.scala) | [LocalSearchSpec](core/src/test/scala/aima/core/search/local/LocalSearchSpec.scala) |
| §4.1.1 | Random-Restart-Hill-Climbing | [RandomRestartHillClimbing](core/src/main/scala/aima/core/search/local/LocalSearch.scala) | [LocalSearchSpec](core/src/test/scala/aima/core/search/local/LocalSearchSpec.scala) |
| §4.1.3 | Local-Beam-Search | [LocalBeamSearch](core/src/main/scala/aima/core/search/local/LocalSearch.scala) | [LocalSearchSpec](core/src/test/scala/aima/core/search/local/LocalSearchSpec.scala) |
| 4.7 | Genetic-Algorithm | [GeneticAlgorithm](core/src/main/scala/aima/core/search/local/GeneticAlgorithm.scala) | [GeneticAlgorithmSpec](core/src/test/scala/aima/core/search/local/GeneticAlgorithmSpec.scala) |
| 4.10 | And-Or-Graph-Search | [AndOrGraphSearch](core/src/main/scala/aima/core/search/contingency/AndOrGraphSearch.scala) | [AndOrGraphSearchSpec](core/src/test/scala/aima/core/search/contingency/AndOrGraphSearchSpec.scala) |
| 4.20 | Online-DFS-Agent | [OnlineDFSAgent](core/src/main/scala/aima/core/agent/basic/OnlineDFSAgent.scala) | [OnlineDFSAgentSpec](core/src/test/scala/aima/core/agent/basic/OnlineDFSAgentSpec.scala) |
| 4.23 | LRTA\*-Agent | [LRTAStarAgent](core/src/main/scala/aima/core/agent/basic/LRTAStarAgent.scala) | [LRTAStarAgentSpec](core/src/test/scala/aima/core/agent/basic/LRTAStarAgentSpec.scala) |
| 5.3 | Minimax-Decision | [MinimaxSearch](core/src/main/scala/aima/core/search/adversarial/MinimaxSearch.scala) | [MinimaxSearchSpec](core/src/test/scala/aima/core/search/adversarial/MinimaxSearchSpec.scala) |
| 5.7 | Alpha-Beta-Search | [AlphaBetaSearch](core/src/main/scala/aima/core/search/adversarial/AlphaBetaSearch.scala) | [AlphaBetaSearchSpec](core/src/test/scala/aima/core/search/adversarial/AlphaBetaSearchSpec.scala) |
| §5.3 | Alpha-Beta-Cutoff-Search | [AlphaBetaCutoffSearch](core/src/main/scala/aima/core/search/adversarial/AlphaBetaCutoffSearch.scala) | [AlphaBetaCutoffSearchSpec](core/src/test/scala/aima/core/search/adversarial/AlphaBetaCutoffSearchSpec.scala) |
| §5.3.2 | Iterative-Deepening-Alpha-Beta | [IterativeDeepeningAlphaBetaSearch](core/src/main/scala/aima/core/search/adversarial/IterativeDeepeningAlphaBetaSearch.scala) | [AlphaBetaCutoffSearchSpec](core/src/test/scala/aima/core/search/adversarial/AlphaBetaCutoffSearchSpec.scala) |
| §5.5 | Expectiminimax | [Expectiminimax](core/src/main/scala/aima/core/search/adversarial/Expectiminimax.scala) | [ExpectiminimaxSpec](core/src/test/scala/aima/core/search/adversarial/ExpectiminimaxSpec.scala) |
| 5.11 | Monte-Carlo-Tree-Search | [MonteCarloTreeSearch](core/src/main/scala/aima/core/search/adversarial/MonteCarloTreeSearch.scala) | [MonteCarloTreeSearchSpec](core/src/test/scala/aima/core/search/adversarial/MonteCarloTreeSearchSpec.scala) |
| 6.3 | AC-3 | [AC3](core/src/main/scala/aima/core/search/csp/AC3.scala) | [ArcConsistencySpec](core/src/test/scala/aima/core/search/csp/ArcConsistencySpec.scala) |
| 6.5 | Backtracking-Search | [BacktrackingSearch](core/src/main/scala/aima/core/search/csp/BacktrackingSearch.scala) | [MapColoringCSPSpec](core/src/test/scala/aima/core/search/csp/MapColoringCSPSpec.scala) |
| 6.9 | Min-Conflicts | [MinConflicts](core/src/main/scala/aima/core/search/csp/MinConflicts.scala) | [NQueensCSPSpec](core/src/test/scala/aima/core/search/csp/NQueensCSPSpec.scala) |
| 6.11 | Tree-CSP-Solver | [TreeCSPSolver](core/src/main/scala/aima/core/search/csp/TreeCSPSolver.scala) | [MapColoringCSPSpec](core/src/test/scala/aima/core/search/csp/MapColoringCSPSpec.scala) |
| — | AC-3b | [AC3b](core/src/main/scala/aima/core/search/csp/AC3b.scala) | [ArcConsistencySpec](core/src/test/scala/aima/core/search/csp/ArcConsistencySpec.scala) |
| — | AC-4 | [AC4](core/src/main/scala/aima/core/search/csp/AC4.scala) | [ArcConsistencySpec](core/src/test/scala/aima/core/search/csp/ArcConsistencySpec.scala) |
| — | N-ary-CSP | [NaryCSP](core/src/main/scala/aima/core/search/csp/NaryCSP.scala) | [NaryCSPSpec](core/src/test/scala/aima/core/search/csp/NaryCSPSpec.scala) |
| — | GAC-Domain-Splitting | [ACSolver](core/src/main/scala/aima/core/search/csp/ACSolver.scala) | [NaryCSPSpec](core/src/test/scala/aima/core/search/csp/NaryCSPSpec.scala) |
| — | AC-Search-Solver | [ACSearchSolver](core/src/main/scala/aima/core/search/csp/ACSolver.scala) | [NaryCSPSpec](core/src/test/scala/aima/core/search/csp/NaryCSPSpec.scala) |
| — | Crossword | [Crossword](core/src/main/scala/aima/core/search/problems/Crossword.scala) | [NaryCSPSpec](core/src/test/scala/aima/core/search/csp/NaryCSPSpec.scala) |
| — | Kakuro | [Kakuro](core/src/main/scala/aima/core/search/problems/Kakuro.scala) | [NaryCSPSpec](core/src/test/scala/aima/core/search/csp/NaryCSPSpec.scala) |
| 6.2 | Cryptarithmetic | [Cryptarithmetic](core/src/main/scala/aima/core/search/problems/Cryptarithmetic.scala) | [NaryCSPSpec](core/src/test/scala/aima/core/search/csp/NaryCSPSpec.scala) |
| §6.2.6 | Sudoku | [Sudoku](core/src/main/scala/aima/core/search/problems/Sudoku.scala) | [ArcConsistencySpec](core/src/test/scala/aima/core/search/csp/ArcConsistencySpec.scala) |
| ex. | Zebra-Puzzle | [Zebra](core/src/main/scala/aima/core/search/problems/Zebra.scala) | [ArcConsistencySpec](core/src/test/scala/aima/core/search/csp/ArcConsistencySpec.scala) |
| 7.1 | KB-Agent | [KBAgentProgram](core/src/main/scala/aima/core/logic/propositional/KBAgentProgram.scala) | [KBAgentProgramSpec](core/src/test/scala/aima/core/logic/propositional/KBAgentProgramSpec.scala) |
| 7.10 | TT-Entails | [TTEntails](core/src/main/scala/aima/core/logic/propositional/TTEntails.scala) | [EntailmentSpec](core/src/test/scala/aima/core/logic/propositional/EntailmentSpec.scala) |
| 7.13 | PL-Resolution | [PLResolution](core/src/main/scala/aima/core/logic/propositional/PLResolution.scala) | [EntailmentSpec](core/src/test/scala/aima/core/logic/propositional/EntailmentSpec.scala) |
| 7.15 | PL-FC-Entails? | [PLFCEntails](core/src/main/scala/aima/core/logic/propositional/PLFCEntails.scala) | [PLFCEntailsSpec](core/src/test/scala/aima/core/logic/propositional/PLFCEntailsSpec.scala) |
| 7.17 | DPLL-Satisfiable? | [DPLLSatisfiable](core/src/main/scala/aima/core/logic/propositional/DPLLSatisfiable.scala) | [SATSolversSpec](core/src/test/scala/aima/core/logic/propositional/SATSolversSpec.scala) |
| — | CDCL-Satisfiable | [CDCLSatisfiable](core/src/main/scala/aima/core/logic/propositional/CDCLSatisfiable.scala) | [SATSolversSpec](core/src/test/scala/aima/core/logic/propositional/SATSolversSpec.scala) |
| — | DPLL branching heuristics (MOMS, MOMSF, POSIT, ZM, DLIS, DLCS, JW, JW2) | [BranchingHeuristics](core/src/main/scala/aima/core/logic/propositional/BranchingHeuristics.scala) | [SATSolversSpec](core/src/test/scala/aima/core/logic/propositional/SATSolversSpec.scala) |
| 7.18 | WalkSAT | [WalkSAT](core/src/main/scala/aima/core/logic/propositional/WalkSAT.scala) | [WalkSATSpec](core/src/test/scala/aima/core/logic/propositional/WalkSATSpec.scala) |
| 7.20 | Hybrid-Wumpus-Agent | [HybridWumpusAgentProgram](core/src/main/scala/aima/core/environment/wumpus/HybridWumpusAgentProgram.scala) | [HybridWumpusAgentSpec](core/src/test/scala/aima/core/environment/wumpus/HybridWumpusAgentSpec.scala) |
| 7.22 | SATPlan | [SATPlan](core/src/main/scala/aima/core/planning/SATPlan.scala) | [ClassicalPlanningSpec](core/src/test/scala/aima/core/planning/ClassicalPlanningSpec.scala) |
| 9.1 | Unify | [Unify](core/src/main/scala/aima/core/logic/fol/Unify.scala) | [UnifySpec](core/src/test/scala/aima/core/logic/fol/UnifySpec.scala) |
| — | Unify-MM (Martelli-Montanari) | [UnifyMM](core/src/main/scala/aima/core/logic/fol/UnifyMM.scala) | [UnifyMMSpec](core/src/test/scala/aima/core/logic/fol/UnifyMMSpec.scala) |
| 9.3 | FOL-FC-Ask | [FOLFCAsk](core/src/main/scala/aima/core/logic/fol/FOLFCAsk.scala) | [ChainingSpec](core/src/test/scala/aima/core/logic/fol/ChainingSpec.scala) |
| 9.6 | FOL-BC-Ask | [FOLBCAsk](core/src/main/scala/aima/core/logic/fol/FOLBCAsk.scala) | [ChainingSpec](core/src/test/scala/aima/core/logic/fol/ChainingSpec.scala) |
| 9.8 | Append | [Append](core/src/main/scala/aima/core/logic/fol/Append.scala) | [ChainingSpec](core/src/test/scala/aima/core/logic/fol/ChainingSpec.scala) |
| §9.5 | FOL-Resolution | [FOLResolution](core/src/main/scala/aima/core/logic/fol/FOLResolution.scala) | [FOLResolutionSpec](core/src/test/scala/aima/core/logic/fol/FOLResolutionSpec.scala) |
| §9.5.5 | Demodulation, Paramodulation | [FOLResolution](core/src/main/scala/aima/core/logic/fol/FOLResolution.scala) | [FOLResolutionSpec](core/src/test/scala/aima/core/logic/fol/FOLResolutionSpec.scala) |
| 11.1 | Air-Cargo-Transport-Problem | [PlanningProblems](core/src/main/scala/aima/core/planning/PlanningProblems.scala) | [PlanningProblemsSpec](core/src/test/scala/aima/core/planning/PlanningProblemsSpec.scala) |
| 11.2 | Spare-Tire-Problem | [PlanningProblems](core/src/main/scala/aima/core/planning/PlanningProblems.scala) | [PlanningProblemsSpec](core/src/test/scala/aima/core/planning/PlanningProblemsSpec.scala) |
| 11.4 | Blocks-World | [PlanningProblems](core/src/main/scala/aima/core/planning/PlanningProblems.scala) | [PlanningProblemsSpec](core/src/test/scala/aima/core/planning/PlanningProblemsSpec.scala) |
| 10.7 (3rd ed.) | Have-Cake-And-Eat-Cake-Too-Problem | [PlanningProblems](core/src/main/scala/aima/core/planning/PlanningProblems.scala) | [PlanningProblemsSpec](core/src/test/scala/aima/core/planning/PlanningProblemsSpec.scala) |
| 10.9 (3rd ed.) | Graphplan | [GraphPlan](core/src/main/scala/aima/core/planning/GraphPlan.scala) | [GraphPlanSpec](core/src/test/scala/aima/core/planning/GraphPlanSpec.scala) |
| §11.2.1 | Forward-State-Space-Search | [ForwardPlan](core/src/main/scala/aima/core/planning/StateSpacePlanning.scala) | [StateSpacePlanningSpec](core/src/test/scala/aima/core/planning/StateSpacePlanningSpec.scala) |
| §11.2.2 | Backward-Relevant-States-Search | [BackwardPlan](core/src/main/scala/aima/core/planning/StateSpacePlanning.scala) | [StateSpacePlanningSpec](core/src/test/scala/aima/core/planning/StateSpacePlanningSpec.scala) |
| §11.3 | Ignore-Preconditions/Ignore-Delete-Lists Heuristics | [RelaxedPlanning](core/src/main/scala/aima/core/planning/StateSpacePlanning.scala) | [StateSpacePlanningSpec](core/src/test/scala/aima/core/planning/StateSpacePlanningSpec.scala) |
| §11.2.4 | CSPlan | [CSPlan](core/src/main/scala/aima/core/planning/CSPlan.scala) | [CSPlanSpec](core/src/test/scala/aima/core/planning/CSPlanSpec.scala) |
| §11.2.4 | Partial-Order-Planner | [PartialOrderPlanner](core/src/main/scala/aima/core/planning/PartialOrderPlanner.scala) | [PartialOrderPlannerSpec](core/src/test/scala/aima/core/planning/PartialOrderPlannerSpec.scala) |
| 11.13 | Job-Shop-Scheduling-Problem | [JobShopSchedulingProblem](core/src/main/scala/aima/core/planning/JobShopSchedulingProblem.scala) | [JobShopSchedulingProblemSpec](core/src/test/scala/aima/core/planning/JobShopSchedulingProblemSpec.scala) |
| 11.7 | Refinement-High-Level-Actions | [Refinement](core/src/main/scala/aima/core/planning/HierarchicalSearch.scala) | [HierarchicalPlanningSpec](core/src/test/scala/aima/core/planning/HierarchicalPlanningSpec.scala) |
| 11.8 | Hierarchical-Search | [HierarchicalSearch](core/src/main/scala/aima/core/planning/HierarchicalSearch.scala) | [HierarchicalPlanningSpec](core/src/test/scala/aima/core/planning/HierarchicalPlanningSpec.scala) |
| 11.11 | Angelic-Search | [AngelicSearch](core/src/main/scala/aima/core/planning/AngelicSearch.scala) | [HierarchicalPlanningSpec](core/src/test/scala/aima/core/planning/HierarchicalPlanningSpec.scala) |
| 18.1 | Doubles-Tennis-Problem | [DoublesTennis](core/src/main/scala/aima/core/planning/DoublesTennis.scala) | [DoublesTennisSpec](core/src/test/scala/aima/core/planning/DoublesTennisSpec.scala) |
| §18.2 | Dominant-Strategy | [StrategicGames](core/src/main/scala/aima/core/multiagent/StrategicGames.scala) | [GameTheorySpec](core/src/test/scala/aima/core/multiagent/GameTheorySpec.scala) |
| §18.2 | Iterated-Dominance | [StrategicGames](core/src/main/scala/aima/core/multiagent/StrategicGames.scala) | [GameTheorySpec](core/src/test/scala/aima/core/multiagent/GameTheorySpec.scala) |
| §18.2 | Pure-Nash-Equilibria | [StrategicGames](core/src/main/scala/aima/core/multiagent/StrategicGames.scala) | [GameTheorySpec](core/src/test/scala/aima/core/multiagent/GameTheorySpec.scala) |
| §18.2 | Zero-Sum-Game | [StrategicGames](core/src/main/scala/aima/core/multiagent/StrategicGames.scala) | [GameTheorySpec](core/src/test/scala/aima/core/multiagent/GameTheorySpec.scala) |
| §18.3 | Shapley-Value | [CooperativeGames](core/src/main/scala/aima/core/multiagent/CooperativeGames.scala) | [CollectiveDecisionsSpec](core/src/test/scala/aima/core/multiagent/CollectiveDecisionsSpec.scala) |
| §18.3 | Core | [CooperativeGames](core/src/main/scala/aima/core/multiagent/CooperativeGames.scala) | [CollectiveDecisionsSpec](core/src/test/scala/aima/core/multiagent/CollectiveDecisionsSpec.scala) |
| §18.4 | Voting (Plurality, Borda, Condorcet) | [SocialChoice](core/src/main/scala/aima/core/multiagent/SocialChoice.scala) | [CollectiveDecisionsSpec](core/src/test/scala/aima/core/multiagent/CollectiveDecisionsSpec.scala) |
| §18.4 | Vickrey-Auction | [Mechanisms](core/src/main/scala/aima/core/multiagent/Mechanisms.scala) | [CollectiveDecisionsSpec](core/src/test/scala/aima/core/multiagent/CollectiveDecisionsSpec.scala) |
| §18.4 | Contract-Net-Protocol | [Mechanisms](core/src/main/scala/aima/core/multiagent/Mechanisms.scala) | [CollectiveDecisionsSpec](core/src/test/scala/aima/core/multiagent/CollectiveDecisionsSpec.scala) |
| §18.4 | Alternating-Offers-Bargaining | [Mechanisms](core/src/main/scala/aima/core/multiagent/Mechanisms.scala) | [CollectiveDecisionsSpec](core/src/test/scala/aima/core/multiagent/CollectiveDecisionsSpec.scala) |
| 12.1 | DT-Agent | [DTAgentProgram](core/src/main/scala/aima/core/agent/DTAgentProgram.scala) | [DTAgentProgramSpec](core/src/test/scala/aima/core/agent/DTAgentProgramSpec.scala) |
| §12.3 | Full-Joint-Distribution | [JointDistribution](core/src/main/scala/aima/core/probability/JointDistribution.scala) | [JointDistributionSpec](core/src/test/scala/aima/core/probability/JointDistributionSpec.scala) |
| §13.2.3 | Hybrid-Bayesian-Network (linear Gaussian, logit) | [HybridBayesNet](core/src/main/scala/aima/core/probability/HybridBayesNet.scala) | [HybridBayesNetSpec](core/src/test/scala/aima/core/probability/HybridBayesNetSpec.scala) |
| 13.11 | Enumeration-Ask | [EnumerationAsk](core/src/main/scala/aima/core/probability/EnumerationAsk.scala) | [BayesNetInferenceSpec](core/src/test/scala/aima/core/probability/BayesNetInferenceSpec.scala) |
| 13.13 | Elimination-Ask | [EliminationAsk](core/src/main/scala/aima/core/probability/EliminationAsk.scala) | [BayesNetInferenceSpec](core/src/test/scala/aima/core/probability/BayesNetInferenceSpec.scala) |
| 13.16 | Prior-Sample | [PriorSample](core/src/main/scala/aima/core/probability/PriorSample.scala) | [BayesNetInferenceSpec](core/src/test/scala/aima/core/probability/BayesNetInferenceSpec.scala) |
| 13.17 | Rejection-Sampling | [RejectionSampling](core/src/main/scala/aima/core/probability/RejectionSampling.scala) | [BayesNetInferenceSpec](core/src/test/scala/aima/core/probability/BayesNetInferenceSpec.scala) |
| 13.18 | Likelihood-Weighting | [LikelihoodWeighting](core/src/main/scala/aima/core/probability/LikelihoodWeighting.scala) | [BayesNetInferenceSpec](core/src/test/scala/aima/core/probability/BayesNetInferenceSpec.scala) |
| 13.20 | Gibbs-Ask | [GibbsAsk](core/src/main/scala/aima/core/probability/GibbsAsk.scala) | [BayesNetInferenceSpec](core/src/test/scala/aima/core/probability/BayesNetInferenceSpec.scala) |
| 14.4 | Forward-Backward | [ForwardBackward](core/src/main/scala/aima/core/probability/temporal/ForwardBackward.scala) | [UmbrellaSpec](core/src/test/scala/aima/core/probability/temporal/UmbrellaSpec.scala) |
| §14.2.3 | Viterbi | [Viterbi](core/src/main/scala/aima/core/probability/temporal/Viterbi.scala) | [TemporalModelsSpec](core/src/test/scala/aima/core/probability/temporal/TemporalModelsSpec.scala) |
| 14.6 | Fixed-Lag-Smoothing | [FixedLagSmoothing](core/src/main/scala/aima/core/probability/temporal/FixedLagSmoothing.scala) | [UmbrellaSpec](core/src/test/scala/aima/core/probability/temporal/UmbrellaSpec.scala) |
| 14.17 | Particle-Filtering | [ParticleFiltering](core/src/main/scala/aima/core/probability/temporal/ParticleFiltering.scala) | [UmbrellaSpec](core/src/test/scala/aima/core/probability/temporal/UmbrellaSpec.scala) |
| §14.4 | Kalman-Filter | [KalmanFilter](core/src/main/scala/aima/core/probability/temporal/KalmanFilter.scala) | [TemporalModelsSpec](core/src/test/scala/aima/core/probability/temporal/TemporalModelsSpec.scala) |
| §14.5 | Dynamic-Bayesian-Network | [DynamicBayesNet](core/src/main/scala/aima/core/probability/temporal/DynamicBayesNet.scala) | [TemporalModelsSpec](core/src/test/scala/aima/core/probability/temporal/TemporalModelsSpec.scala) |
| 15.5 | OUPM | [CitationModel](core/src/main/scala/aima/core/probability/programming/CitationModel.scala) | [GenerativeProgramsSpec](core/src/test/scala/aima/core/probability/programming/GenerativeProgramsSpec.scala) |
| 15.6 | Net-Visa | [NetVisa](core/src/main/scala/aima/core/probability/programming/NetVisa.scala) | [GenerativeProgramsSpec](core/src/test/scala/aima/core/probability/programming/GenerativeProgramsSpec.scala) |
| 15.9 | Radar | [Radar](core/src/main/scala/aima/core/probability/programming/Radar.scala) | [GenerativeProgramsSpec](core/src/test/scala/aima/core/probability/programming/GenerativeProgramsSpec.scala) |
| 15.11 | Generate-Image | [GenerateImage](core/src/main/scala/aima/core/probability/programming/GenerateImage.scala) | [GenerativeProgramsSpec](core/src/test/scala/aima/core/probability/programming/GenerativeProgramsSpec.scala) |
| 15.15 | Generate-Markov-Letters | [GenerateMarkovLetters](core/src/main/scala/aima/core/probability/programming/GenerateMarkovLetters.scala) | [GenerativeProgramsSpec](core/src/test/scala/aima/core/probability/programming/GenerativeProgramsSpec.scala) |
| 16.9 | Information-Gathering-Agent | [InformationGatheringAgent](core/src/main/scala/aima/core/probability/decision/InformationGatheringAgent.scala) | [InformationGatheringAgentSpec](core/src/test/scala/aima/core/probability/decision/InformationGatheringAgentSpec.scala) |
| 17.6 | Value-Iteration | [ValueIteration](core/src/main/scala/aima/core/mdp/ValueIteration.scala) | [MDPSpec](core/src/test/scala/aima/core/mdp/MDPSpec.scala) |
| 17.9 | Policy-Iteration | [PolicyIteration](core/src/main/scala/aima/core/mdp/PolicyIteration.scala) | [MDPSpec](core/src/test/scala/aima/core/mdp/MDPSpec.scala) |
| 17.16 | POMDP-Value-Iteration | [POMDPValueIteration](core/src/main/scala/aima/core/mdp/POMDPValueIteration.scala) | [MDPSpec](core/src/test/scala/aima/core/mdp/MDPSpec.scala) |
| §17.5 | Dynamic-Decision-Network | [DynamicDecisionNetwork](core/src/main/scala/aima/core/mdp/DynamicDecisionNetwork.scala) | [DynamicDecisionNetworkSpec](core/src/test/scala/aima/core/mdp/DynamicDecisionNetworkSpec.scala) |
| 19.3 | Waiting-Decision-Tree | [SyntheticData](core/src/main/scala/aima/core/learning/SyntheticData.scala) | [SyntheticDataSpec](core/src/test/scala/aima/core/learning/SyntheticDataSpec.scala) |
| 19.5 | Learn-Decision-Tree | [DecisionTreeLearning](core/src/main/scala/aima/core/learning/DecisionTreeLearning.scala) | [DecisionTreeLearningSpec](core/src/test/scala/aima/core/learning/DecisionTreeLearningSpec.scala) |
| 19.8 | Model-Selection | [ModelSelection](core/src/main/scala/aima/core/learning/ModelSelection.scala) | [ModelSelectionSpec](core/src/test/scala/aima/core/learning/ModelSelectionSpec.scala) |
| 19.11 | Decision-List-Learning | [DecisionListLearning](core/src/main/scala/aima/core/learning/DecisionListLearning.scala) | [DecisionListLearningSpec](core/src/test/scala/aima/core/learning/DecisionListLearningSpec.scala) |
| §19.6.1 | Linear-Regression | [LinearRegression](core/src/main/scala/aima/core/learning/LinearRegression.scala) | [LearningFromExamplesSpec](core/src/test/scala/aima/core/learning/LearningFromExamplesSpec.scala) |
| §19.6.3 | Perceptron-Learning-Rule | [LinearClassifier](core/src/main/scala/aima/core/learning/LinearClassifier.scala) | [LearningFromExamplesSpec](core/src/test/scala/aima/core/learning/LearningFromExamplesSpec.scala) |
| §19.6.5 | Logistic-Regression | [LinearClassifier](core/src/main/scala/aima/core/learning/LinearClassifier.scala) | [LearningFromExamplesSpec](core/src/test/scala/aima/core/learning/LearningFromExamplesSpec.scala) |
| §19.7.1 | k-Nearest-Neighbors | [NearestNeighbors](core/src/main/scala/aima/core/learning/NearestNeighbors.scala) | [LearningFromExamplesSpec](core/src/test/scala/aima/core/learning/LearningFromExamplesSpec.scala) |
| §19.7.5 | Support-Vector-Machine | [SupportVectorMachine](core/src/main/scala/aima/core/learning/SupportVectorMachine.scala) | [LearningFromExamplesSpec](core/src/test/scala/aima/core/learning/LearningFromExamplesSpec.scala) |
| §19.8.2 | Random-Forest | [Ensembles](core/src/main/scala/aima/core/learning/Ensembles.scala) | [LearningFromExamplesSpec](core/src/test/scala/aima/core/learning/LearningFromExamplesSpec.scala) |
| 19.25 | AdaBoost | [AdaBoost](core/src/main/scala/aima/core/learning/AdaBoost.scala) | [AdaBoostSpec](core/src/test/scala/aima/core/learning/AdaBoostSpec.scala) |
| 19.2 (3rd ed.) | Current-Best-Learning | [CurrentBestLearning](core/src/main/scala/aima/core/learning/knowledge/CurrentBestLearning.scala) | [KnowledgeInLearningSpec](core/src/test/scala/aima/core/learning/knowledge/KnowledgeInLearningSpec.scala) |
| 19.3 (3rd ed.) | Version-Space-Learning | [VersionSpaceLearning](core/src/main/scala/aima/core/learning/knowledge/VersionSpaceLearning.scala) | [KnowledgeInLearningSpec](core/src/test/scala/aima/core/learning/knowledge/KnowledgeInLearningSpec.scala) |
| 19.8 (3rd ed.) | Minimal-Consistent-Det | [MinimalConsistentDet](core/src/main/scala/aima/core/learning/knowledge/MinimalConsistentDet.scala) | [KnowledgeInLearningSpec](core/src/test/scala/aima/core/learning/knowledge/KnowledgeInLearningSpec.scala) |
| 19.12 (3rd ed.) | FOIL | [FOILKnowledgeBase](core/src/main/scala/aima/core/learning/knowledge/FOIL.scala) | [KnowledgeInLearningSpec](core/src/test/scala/aima/core/learning/knowledge/KnowledgeInLearningSpec.scala) |
| §20.2.2 | Naive-Bayes | [NaiveBayes](core/src/main/scala/aima/core/learning/NaiveBayes.scala) | [ProbabilisticLearningSpec](core/src/test/scala/aima/core/learning/ProbabilisticLearningSpec.scala) |
| §20.3.1 | EM (Mixture of Gaussians) | [ExpectationMaximization](core/src/main/scala/aima/core/learning/ExpectationMaximization.scala) | [ProbabilisticLearningSpec](core/src/test/scala/aima/core/learning/ProbabilisticLearningSpec.scala) |
| §20.3.2 | EM (Bayesian network with a hidden variable) | [ExpectationMaximization](core/src/main/scala/aima/core/learning/ExpectationMaximization.scala) | [ProbabilisticLearningSpec](core/src/test/scala/aima/core/learning/ProbabilisticLearningSpec.scala) |
| §20.3.3 | Baum-Welch | [BaumWelch](core/src/main/scala/aima/core/probability/temporal/BaumWelch.scala) | [BaumWelchSpec](core/src/test/scala/aima/core/probability/temporal/BaumWelchSpec.scala) |
| §21.1 | Feed-Forward-Network | [NeuralNetwork](core/src/main/scala/aima/core/learning/neural/NeuralNetwork.scala) | [NeuralNetworkSpec](core/src/test/scala/aima/core/learning/neural/NeuralNetworkSpec.scala) |
| §21.4.1 | Back-Prop-Learning | [BackPropLearning](core/src/main/scala/aima/core/learning/neural/NeuralNetLearning.scala) | [NeuralNetworkSpec](core/src/test/scala/aima/core/learning/neural/NeuralNetworkSpec.scala) |
| §21.4 | SGD, Adam | [Optimizers](core/src/main/scala/aima/core/learning/neural/NeuralNetLearning.scala) | [NeuralNetworkSpec](core/src/test/scala/aima/core/learning/neural/NeuralNetworkSpec.scala) |
| §21.3 | Convolution, Pooling, Batch-Normalization | [Layers1D](core/src/main/scala/aima/core/learning/neural/Layers1D.scala) | [NeuralNetworkSpec](core/src/test/scala/aima/core/learning/neural/NeuralNetworkSpec.scala) |
| §22.2.1 | Direct-Utility-Estimation | [PassiveDUEAgent](core/src/main/scala/aima/core/learning/reinforcement/PassiveDUEAgent.scala) | [SARSAAndDUESpec](core/src/test/scala/aima/core/learning/reinforcement/SARSAAndDUESpec.scala) |
| 22.2 | Passive-ADP-Agent | [PassiveADPAgent](core/src/main/scala/aima/core/learning/reinforcement/PassiveADPAgent.scala) | [ReinforcementLearningSpec](core/src/test/scala/aima/core/learning/reinforcement/ReinforcementLearningSpec.scala) |
| 22.4 | Passive-TD-Agent | [PassiveTDAgent](core/src/main/scala/aima/core/learning/reinforcement/PassiveTDAgent.scala) | [ReinforcementLearningSpec](core/src/test/scala/aima/core/learning/reinforcement/ReinforcementLearningSpec.scala) |
| 22.8 | Q-Learning-Agent | [QLearningAgent](core/src/main/scala/aima/core/learning/reinforcement/QLearningAgent.scala) | [ReinforcementLearningSpec](core/src/test/scala/aima/core/learning/reinforcement/ReinforcementLearningSpec.scala) |
| §22.3.3 | SARSA-Agent | [SARSAAgent](core/src/main/scala/aima/core/learning/reinforcement/SARSAAgent.scala) | [SARSAAndDUESpec](core/src/test/scala/aima/core/learning/reinforcement/SARSAAndDUESpec.scala) |
| §23.1 | N-Gram-Models | [NgramModel](core/src/main/scala/aima/core/nlp/NgramModels.scala) | [NgramModelsSpec](core/src/test/scala/aima/core/nlp/NgramModelsSpec.scala) |
| §23.1 | Viterbi-Segmentation | [ViterbiSegmentation](core/src/main/scala/aima/core/nlp/NgramModels.scala) | [NgramModelsSpec](core/src/test/scala/aima/core/nlp/NgramModelsSpec.scala) |
| §22.3 (3rd ed.) | IR-System | [IRSystem](core/src/main/scala/aima/core/nlp/InformationRetrieval.scala) | [InformationRetrievalSpec](core/src/test/scala/aima/core/nlp/InformationRetrievalSpec.scala) |
| 22.1 (3rd ed.) | HITS | [Hits](core/src/main/scala/aima/core/nlp/Hits.scala) | [HitsSpec](core/src/test/scala/aima/core/nlp/HitsSpec.scala) |
| — | Shift-Decoder, Permutation-Decoder | [Ciphers](core/src/main/scala/aima/core/nlp/Ciphers.scala) | [CiphersSpec](core/src/test/scala/aima/core/nlp/CiphersSpec.scala) |
| §23.2 | Grammar (CFG, PCFG) | [Grammar](core/src/main/scala/aima/core/nlp/Grammar.scala) | [GrammarSpec](core/src/test/scala/aima/core/nlp/GrammarSpec.scala) |
| 23.5 | CYK-Parse | [CYKParse](core/src/main/scala/aima/core/nlp/CYKParse.scala) | [CYKParseSpec](core/src/test/scala/aima/core/nlp/CYKParseSpec.scala) |
| §23.3 | Chart-Parse | [ChartParse](core/src/main/scala/aima/core/nlp/ChartParse.scala) | [ChartParseSpec](core/src/test/scala/aima/core/nlp/ChartParseSpec.scala) |
| 23.8 | Sentence-Tree | [Treebank](core/src/main/scala/aima/core/nlp/Treebank.scala) | [TreebankSpec](core/src/test/scala/aima/core/nlp/TreebankSpec.scala) |
| §25.2.1 | Edge-Detection (gradient, Gaussian derivative, Laplacian) | [EdgeDetection](core/src/main/scala/aima/core/perception/EdgeDetection.scala) | [PerceptionSpec](core/src/test/scala/aima/core/perception/PerceptionSpec.scala) |
| §25.2.4 | Segmentation (contour detection, k-means, min cut) | [Segmentation](core/src/main/scala/aima/core/perception/Segmentation.scala) | [PerceptionSpec](core/src/test/scala/aima/core/perception/PerceptionSpec.scala) |
| §25.3 | Histogram-of-Oriented-Gradients | [EdgeDetection](core/src/main/scala/aima/core/perception/EdgeDetection.scala) | [PerceptionSpec](core/src/test/scala/aima/core/perception/PerceptionSpec.scala) |
| §25.4.1 | Optical-Flow (sum of squared differences) | [OpticalFlow](core/src/main/scala/aima/core/perception/OpticalFlow.scala) | [PerceptionSpec](core/src/test/scala/aima/core/perception/PerceptionSpec.scala) |
| §25.5 | ROI-Pooling | [RoiPooling](core/src/main/scala/aima/core/perception/RoiPooling.scala) | [PerceptionSpec](core/src/test/scala/aima/core/perception/PerceptionSpec.scala) |
| 26.6 | Monte-Carlo-Localization | [MonteCarloLocalization](core/src/main/scala/aima/core/robotics/MonteCarloLocalization.scala) | [MonteCarloLocalizationSpec](core/src/test/scala/aima/core/robotics/MonteCarloLocalizationSpec.scala) |
| 29.1 (3rd ed.) | Powers-Of-2 | [PowersOf2](core/src/main/scala/aima/core/util/PowersOf2.scala) | [PowersOf2Spec](core/src/test/scala/aima/core/util/PowersOf2Spec.scala) |

## Contributing

Every pull request must pass `sbt test` (the CI runs it on the JVM and on Scala.js) and be formatted with `sbt scalafmt`.
Open one pull request per change, and link the issue of the figure it implements.

## Other aimacode projects

[`aima-python`](https://github.com/aimacode/aima-python) · [`aima-java`](https://github.com/aimacode/aima-java) · [`aima-csharp`](https://github.com/aimacode/aima-csharp) · [`aima-julia`](https://github.com/aimacode/aima-julia) · [`aima-lisp`](https://github.com/aimacode/aima-lisp) · [`aima-javascript`](https://github.com/aimacode/aima-javascript) · [`aima-pseudocode`](https://github.com/aimacode/aima-pseudocode) · [`aima-exercises`](https://github.com/aimacode/aima-exercises) · [`aima-data`](https://github.com/aimacode/aima-data) · [`aima-glossary`](https://github.com/aimacode/aima-glossary)
