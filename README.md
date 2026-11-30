# `aima-scala` [![test](https://github.com/aimacode/aima-scala/actions/workflows/test.yml/badge.svg)](https://github.com/aimacode/aima-scala/actions/workflows/test.yml) [![Gitter](https://badges.gitter.im/aima-scala/community.svg)](https://gitter.im/aima-scala/community)

Scala code for the book *[Artificial Intelligence: A Modern Approach](https://aima.cs.berkeley.edu)*. You can use this in conjunction with a course on AI, or for study on your own.

## Index of Implemented Algorithms

The figures are those of the 3rd edition, with the matching figure of the 4th edition; the [issues](https://github.com/aimacode/aima-scala/issues) list the algorithms still to implement, one per figure.

|3rd ed.|4th ed.|Name (in book)|Code|
|:---:|:---:|:---|:---|
|§2.2|§2.2.1|Performance-Measure, Environment-Simulator|[EnvironmentSimulator](core/src/main/scala/aima/core/agent/EnvironmentSimulator.scala)|
|§2.2|§2.2.1|Vacuum-Performance-Measure|[VacuumPerformanceMeasure](core/src/main/scala/aima/core/environment/vacuum/VacuumPerformanceMeasure.scala)|
|2.3|2.3|Table-Driven-Vacuum-Agent|[TableDrivenVacuumAgentProgram](core/src/main/scala/aima/core/environment/vacuum/TableDrivenVacuumAgentProgram.scala)|
|§2.4|§2.4|Random-Agent|[RandomAgentProgram](core/src/main/scala/aima/core/agent/RandomAgentProgram.scala)|
|§2.4|§2.4|Random-Vacuum-Agent|[RandomVacuumAgentProgram](core/src/main/scala/aima/core/environment/vacuum/RandomVacuumAgentProgram.scala)|
|2.7|2.7|Table-Driven-Agent|[TableDrivenAgentProgram](core/src/main/scala/aima/core/agent/TableDrivenAgentProgram.scala)|
|2.8|2.8|Reflex-Vacuum-Agent|[SimpleReflexVacuumAgentProgram](core/src/main/scala/aima/core/environment/vacuum/SimpleReflexVacuumAgentProgram.scala)|
|2.10|2.10|Simple-Reflex-Agent|[SimpleReflexAgentProgram](core/src/main/scala/aima/core/agent/SimpleReflexAgentProgram.scala)|
|2.12|2.12|Model-Based-Reflex-Agent|[ModelBasedReflexAgentProgram](core/src/main/scala/aima/core/agent/ModelBasedReflexAgentProgram.scala)|
|3.1|x|Simple-Problem-Solving-Agent|[SimpleProblemSolvingAgentProgram](core/src/main/scala/aima/core/agent/SimpleProblemSolvingAgentProgram.scala)|
|3.7|3.7|Tree-Search|[TreeSearch](core/src/main/scala/aima/core/search/uninformed/TreeSearch.scala)|
|3.7|3.7|Graph-Search|[GraphSearch](core/src/main/scala/aima/core/search/uninformed/GraphSearch.scala)|
|3.11|3.9|Breadth-First-Search|[BreadthFirstSearch](core/src/main/scala/aima/core/search/uninformed/BreadthFirstSearch.scala)|
|§3.4.3|§3.4.3|Depth-First-Search|[DepthFirstSearch](core/src/main/scala/aima/core/search/uninformed/DepthFirstSearch.scala)|
|3.14|3.9|Uniform-Cost-Search|[UniformCostSearch](core/src/main/scala/aima/core/search/uninformed/UniformCostSearch.scala)|
|3.17|3.12|Depth-Limited-Search|[DepthLimitedTreeSearch](core/src/main/scala/aima/core/search/uninformed/DepthLimitedTreeSearch.scala)|
|3.18|3.12|Iterative-Deepening-Search|[IterativeDeepeningSearch](core/src/main/scala/aima/core/search/uninformed/IterativeDeepeningSearch.scala)|
|x|3.14|BiBF-Search|[BidirectionalBestFirstSearch](core/src/main/scala/aima/core/search/informed/BidirectionalBestFirstSearch.scala)|
|§3.5|3.7|Best-First-Search|[BestFirstSearch](core/src/main/scala/aima/core/search/informed/BestFirstSearch.scala)|
|§3.5.1|§3.5.1|Greedy-Best-First-Search|[GreedyBestFirstSearch](core/src/main/scala/aima/core/search/informed/GreedyBestFirstSearch.scala)|
|§3.5.2|§3.5.2|A\*-Search|[AStarSearch](core/src/main/scala/aima/core/search/informed/AStarSearch.scala)|
|§3.5.3|§3.5.5|IDA\*|[IterativeDeepeningAStarSearch](core/src/main/scala/aima/core/search/informed/IterativeDeepeningAStarSearch.scala)|
|3.26|3.22|Recursive-Best-First-Search|[RecursiveBestFirstSearch](core/src/main/scala/aima/core/search/informed/RecursiveBestFirstSearch.scala)|
|§3.5.3|§3.5.5|SMA\*|[SMAStarSearch](core/src/main/scala/aima/core/search/informed/SMAStarSearch.scala)|
|4.2|4.2|Hill-Climbing|[HillClimbing](core/src/main/scala/aima/core/search/local/HillClimbing.scala)|
|4.5|4.4|Simulated-Annealing|[SimulatedAnnealingSearch](core/src/main/scala/aima/core/search/local/SimulatedAnnealingSearch.scala)|
|§4.1.1|§4.1.1|Stochastic-Hill-Climbing|[StochasticHillClimbing](core/src/main/scala/aima/core/search/local/LocalSearch.scala)|
|§4.1.1|§4.1.1|First-Choice-Hill-Climbing|[FirstChoiceHillClimbing](core/src/main/scala/aima/core/search/local/LocalSearch.scala)|
|§4.1.1|§4.1.1|Random-Restart-Hill-Climbing|[RandomRestartHillClimbing](core/src/main/scala/aima/core/search/local/LocalSearch.scala)|
|§4.1.3|§4.1.3|Local-Beam-Search|[LocalBeamSearch](core/src/main/scala/aima/core/search/local/LocalSearch.scala)|
|4.8|4.7|Genetic-Algorithm|[GeneticAlgorithm](core/src/main/scala/aima/core/search/local/GeneticAlgorithm.scala)|
|4.11|4.10|And-Or-Graph-Search|[AndOrGraphSearch](core/src/main/scala/aima/core/search/contingency/AndOrGraphSearch.scala)|
|4.21|4.20|Online-DFS-Agent|[OnlineDFSAgent](core/src/main/scala/aima/core/agent/basic/OnlineDFSAgent.scala)|
|4.24|4.23|LRTA\*-Agent|[LRTAStarAgent](core/src/main/scala/aima/core/agent/basic/LRTAStarAgent.scala)|
|5.3|5.3|Minimax-Decision|[MinimaxSearch](core/src/main/scala/aima/core/search/adversarial/MinimaxSearch.scala)|
|5.7|5.7|Alpha-Beta-Search|[AlphaBetaSearch](core/src/main/scala/aima/core/search/adversarial/AlphaBetaSearch.scala)|
|§5.4|§5.3|Alpha-Beta-Cutoff-Search|[AlphaBetaCutoffSearch](core/src/main/scala/aima/core/search/adversarial/AlphaBetaCutoffSearch.scala)|
|§5.4|§5.3.2|Iterative-Deepening-Alpha-Beta|[IterativeDeepeningAlphaBetaSearch](core/src/main/scala/aima/core/search/adversarial/IterativeDeepeningAlphaBetaSearch.scala)|
|§5.5|§5.5|Expectiminimax|[Expectiminimax](core/src/main/scala/aima/core/search/adversarial/Expectiminimax.scala)|
|x|5.11|Monte-Carlo-Tree-Search|[MonteCarloTreeSearch](core/src/main/scala/aima/core/search/adversarial/MonteCarloTreeSearch.scala)|
|6.3|6.3|AC-3|[AC3](core/src/main/scala/aima/core/search/csp/AC3.scala)|
|6.5|6.5|Backtracking-Search|[BacktrackingSearch](core/src/main/scala/aima/core/search/csp/BacktrackingSearch.scala)|
|6.8|6.9|Min-Conflicts|[MinConflicts](core/src/main/scala/aima/core/search/csp/MinConflicts.scala)|
|6.11|6.11|Tree-CSP-Solver|[TreeCSPSolver](core/src/main/scala/aima/core/search/csp/TreeCSPSolver.scala)|
|x|x|AC-3b|[AC3b](core/src/main/scala/aima/core/search/csp/AC3b.scala)|
|x|x|AC-4|[AC4](core/src/main/scala/aima/core/search/csp/AC4.scala)|
|x|x|N-ary-CSP|[NaryCSP](core/src/main/scala/aima/core/search/csp/NaryCSP.scala)|
|x|x|GAC-Domain-Splitting|[ACSolver](core/src/main/scala/aima/core/search/csp/ACSolver.scala)|
|x|x|AC-Search-Solver|[ACSearchSolver](core/src/main/scala/aima/core/search/csp/ACSolver.scala)|
|x|x|Crossword|[Crossword](core/src/main/scala/aima/core/search/problems/Crossword.scala)|
|x|x|Kakuro|[Kakuro](core/src/main/scala/aima/core/search/problems/Kakuro.scala)|
|6.2|6.2|Cryptarithmetic|[Cryptarithmetic](core/src/main/scala/aima/core/search/problems/Cryptarithmetic.scala)|
|§6.2.6|§6.2.6|Sudoku|[Sudoku](core/src/main/scala/aima/core/search/problems/Sudoku.scala)|
|ex.|ex.|Zebra-Puzzle|[Zebra](core/src/main/scala/aima/core/search/problems/Zebra.scala)|
|7.1|7.1|KB-Agent|[KBAgentProgram](core/src/main/scala/aima/core/logic/propositional/KBAgentProgram.scala)|
|7.10|7.10|TT-Entails|[TTEntails](core/src/main/scala/aima/core/logic/propositional/TTEntails.scala)|
|7.12|7.13|PL-Resolution|[PLResolution](core/src/main/scala/aima/core/logic/propositional/PLResolution.scala)|
|7.15|7.15|PL-FC-Entails?|[PLFCEntails](core/src/main/scala/aima/core/logic/propositional/PLFCEntails.scala)|
|7.17|7.17|DPLL-Satisfiable?|[DPLLSatisfiable](core/src/main/scala/aima/core/logic/propositional/DPLLSatisfiable.scala)|
|x|x|CDCL-Satisfiable|[CDCLSatisfiable](core/src/main/scala/aima/core/logic/propositional/CDCLSatisfiable.scala)|
|x|x|DPLL branching heuristics (MOMS, MOMSF, POSIT, ZM, DLIS, DLCS, JW, JW2)|[BranchingHeuristics](core/src/main/scala/aima/core/logic/propositional/BranchingHeuristics.scala)|
|7.18|7.18|WalkSAT|[WalkSAT](core/src/main/scala/aima/core/logic/propositional/WalkSAT.scala)|
|7.20|7.20|Hybrid-Wumpus-Agent|[HybridWumpusAgentProgram](core/src/main/scala/aima/core/environment/wumpus/HybridWumpusAgentProgram.scala)|
|7.22|7.22|SATPlan|[SATPlan](core/src/main/scala/aima/core/planning/SATPlan.scala)|
|9.1|9.1|Unify|[Unify](core/src/main/scala/aima/core/logic/fol/Unify.scala)|
|x|x|Unify-MM (Martelli-Montanari)|[UnifyMM](core/src/main/scala/aima/core/logic/fol/UnifyMM.scala)|
|9.3|9.3|FOL-FC-Ask|[FOLFCAsk](core/src/main/scala/aima/core/logic/fol/FOLFCAsk.scala)|
|9.6|9.6|FOL-BC-Ask|[FOLBCAsk](core/src/main/scala/aima/core/logic/fol/FOLBCAsk.scala)|
|9.8|9.8|Append|[Append](core/src/main/scala/aima/core/logic/fol/Append.scala)|
|§9.5|§9.5|FOL-Resolution|[FOLResolution](core/src/main/scala/aima/core/logic/fol/FOLResolution.scala)|
|§9.5.5|§9.5.5|Demodulation, Paramodulation|[FOLResolution](core/src/main/scala/aima/core/logic/fol/FOLResolution.scala)|
|10.1|11.1|Air-Cargo-Transport-Problem|[PlanningProblems](core/src/main/scala/aima/core/planning/PlanningProblems.scala)|
|10.2|11.2|Spare-Tire-Problem|[PlanningProblems](core/src/main/scala/aima/core/planning/PlanningProblems.scala)|
|10.3|11.4|Blocks-World|[PlanningProblems](core/src/main/scala/aima/core/planning/PlanningProblems.scala)|
|10.7|x|Have-Cake-And-Eat-Cake-Too-Problem|[PlanningProblems](core/src/main/scala/aima/core/planning/PlanningProblems.scala)|
|10.9|x|Graphplan|[GraphPlan](core/src/main/scala/aima/core/planning/GraphPlan.scala)|
|§10.2.1|§11.2.1|Forward-State-Space-Search|[ForwardPlan](core/src/main/scala/aima/core/planning/StateSpacePlanning.scala)|
|§10.2.2|§11.2.2|Backward-Relevant-States-Search|[BackwardPlan](core/src/main/scala/aima/core/planning/StateSpacePlanning.scala)|
|§10.2.3|§11.3|Ignore-Preconditions/Ignore-Delete-Lists Heuristics|[RelaxedPlanning](core/src/main/scala/aima/core/planning/StateSpacePlanning.scala)|
|§10.4.3|§11.2.4|CSPlan|[CSPlan](core/src/main/scala/aima/core/planning/CSPlan.scala)|
|§10.4.4|§11.2.4|Partial-Order-Planner|[PartialOrderPlanner](core/src/main/scala/aima/core/planning/PartialOrderPlanner.scala)|
|11.1|11.13|Job-Shop-Scheduling-Problem|[JobShopSchedulingProblem](core/src/main/scala/aima/core/planning/JobShopSchedulingProblem.scala)|
|11.4|11.7|Refinement-High-Level-Actions|[Refinement](core/src/main/scala/aima/core/planning/HierarchicalSearch.scala)|
|11.5|11.8|Hierarchical-Search|[HierarchicalSearch](core/src/main/scala/aima/core/planning/HierarchicalSearch.scala)|
|11.8|11.11|Angelic-Search|[AngelicSearch](core/src/main/scala/aima/core/planning/AngelicSearch.scala)|
|11.10|18.1|Doubles-Tennis-Problem|[DoublesTennis](core/src/main/scala/aima/core/planning/DoublesTennis.scala)|
|§17.5.1|§18.2|Dominant-Strategy|[StrategicGames](core/src/main/scala/aima/core/multiagent/StrategicGames.scala)|
|x|§18.2|Iterated-Dominance|[StrategicGames](core/src/main/scala/aima/core/multiagent/StrategicGames.scala)|
|§17.5.1|§18.2|Pure-Nash-Equilibria|[StrategicGames](core/src/main/scala/aima/core/multiagent/StrategicGames.scala)|
|§17.5.1|§18.2|Zero-Sum-Game|[StrategicGames](core/src/main/scala/aima/core/multiagent/StrategicGames.scala)|
|x|§18.3|Shapley-Value|[CooperativeGames](core/src/main/scala/aima/core/multiagent/CooperativeGames.scala)|
|x|§18.3|Core|[CooperativeGames](core/src/main/scala/aima/core/multiagent/CooperativeGames.scala)|
|§17.6|§18.4|Voting (Plurality, Borda, Condorcet)|[SocialChoice](core/src/main/scala/aima/core/multiagent/SocialChoice.scala)|
|§17.6|§18.4|Vickrey-Auction|[Mechanisms](core/src/main/scala/aima/core/multiagent/Mechanisms.scala)|
|x|§18.4|Contract-Net-Protocol|[Mechanisms](core/src/main/scala/aima/core/multiagent/Mechanisms.scala)|
|x|§18.4|Alternating-Offers-Bargaining|[Mechanisms](core/src/main/scala/aima/core/multiagent/Mechanisms.scala)|
|13.1|12.1|DT-Agent|[DTAgentProgram](core/src/main/scala/aima/core/agent/DTAgentProgram.scala)|
|§13.3|§12.3|Full-Joint-Distribution|[JointDistribution](core/src/main/scala/aima/core/probability/JointDistribution.scala)|
|§14.3|§13.2.3|Hybrid-Bayesian-Network (linear Gaussian, logit)|[HybridBayesNet](core/src/main/scala/aima/core/probability/HybridBayesNet.scala)|
|14.9|13.11|Enumeration-Ask|[EnumerationAsk](core/src/main/scala/aima/core/probability/EnumerationAsk.scala)|
|14.11|13.13|Elimination-Ask|[EliminationAsk](core/src/main/scala/aima/core/probability/EliminationAsk.scala)|
|14.13|13.16|Prior-Sample|[PriorSample](core/src/main/scala/aima/core/probability/PriorSample.scala)|
|14.14|13.17|Rejection-Sampling|[RejectionSampling](core/src/main/scala/aima/core/probability/RejectionSampling.scala)|
|14.15|13.18|Likelihood-Weighting|[LikelihoodWeighting](core/src/main/scala/aima/core/probability/LikelihoodWeighting.scala)|
|14.16|13.20|Gibbs-Ask|[GibbsAsk](core/src/main/scala/aima/core/probability/GibbsAsk.scala)|
|15.4|14.4|Forward-Backward|[ForwardBackward](core/src/main/scala/aima/core/probability/temporal/ForwardBackward.scala)|
|§15.2.3|§14.2.3|Viterbi|[Viterbi](core/src/main/scala/aima/core/probability/temporal/Viterbi.scala)|
|15.6|14.6|Fixed-Lag-Smoothing|[FixedLagSmoothing](core/src/main/scala/aima/core/probability/temporal/FixedLagSmoothing.scala)|
|15.17|14.17|Particle-Filtering|[ParticleFiltering](core/src/main/scala/aima/core/probability/temporal/ParticleFiltering.scala)|
|§15.4|§14.4|Kalman-Filter|[KalmanFilter](core/src/main/scala/aima/core/probability/temporal/KalmanFilter.scala)|
|§15.5|§14.5|Dynamic-Bayesian-Network|[DynamicBayesNet](core/src/main/scala/aima/core/probability/temporal/DynamicBayesNet.scala)|
|x|15.5|OUPM|[CitationModel](core/src/main/scala/aima/core/probability/programming/CitationModel.scala)|
|x|15.6|Net-Visa|[NetVisa](core/src/main/scala/aima/core/probability/programming/NetVisa.scala)|
|x|15.9|Radar|[Radar](core/src/main/scala/aima/core/probability/programming/Radar.scala)|
|x|15.11|Generate-Image|[GenerateImage](core/src/main/scala/aima/core/probability/programming/GenerateImage.scala)|
|x|15.15|Generate-Markov-Letters|[GenerateMarkovLetters](core/src/main/scala/aima/core/probability/programming/GenerateMarkovLetters.scala)|
|16.9|16.9|Information-Gathering-Agent|[InformationGatheringAgent](core/src/main/scala/aima/core/probability/decision/InformationGatheringAgent.scala)|
|17.4|17.6|Value-Iteration|[ValueIteration](core/src/main/scala/aima/core/mdp/ValueIteration.scala)|
|17.7|17.9|Policy-Iteration|[PolicyIteration](core/src/main/scala/aima/core/mdp/PolicyIteration.scala)|
|17.9|17.16|POMDP-Value-Iteration|[POMDPValueIteration](core/src/main/scala/aima/core/mdp/POMDPValueIteration.scala)|
|17.11|§17.5|Dynamic-Decision-Network|[DynamicDecisionNetwork](core/src/main/scala/aima/core/mdp/DynamicDecisionNetwork.scala)|
|18.2|19.3|Waiting-Decision-Tree|[SyntheticData](core/src/main/scala/aima/core/learning/SyntheticData.scala)|
|18.5|19.5|Learn-Decision-Tree|[DecisionTreeLearning](core/src/main/scala/aima/core/learning/DecisionTreeLearning.scala)|
|18.8|19.8|Model-Selection|[ModelSelection](core/src/main/scala/aima/core/learning/ModelSelection.scala)|
|18.11|19.11|Decision-List-Learning|[DecisionListLearning](core/src/main/scala/aima/core/learning/DecisionListLearning.scala)|
|§18.6.1|§19.6.1|Linear-Regression|[LinearRegression](core/src/main/scala/aima/core/learning/LinearRegression.scala)|
|§18.6.3|§19.6.3|Perceptron-Learning-Rule|[LinearClassifier](core/src/main/scala/aima/core/learning/LinearClassifier.scala)|
|§18.6.4|§19.6.5|Logistic-Regression|[LinearClassifier](core/src/main/scala/aima/core/learning/LinearClassifier.scala)|
|§18.8.1|§19.7.1|k-Nearest-Neighbors|[NearestNeighbors](core/src/main/scala/aima/core/learning/NearestNeighbors.scala)|
|§18.9|§19.7.5|Support-Vector-Machine|[SupportVectorMachine](core/src/main/scala/aima/core/learning/SupportVectorMachine.scala)|
|§18.10|§19.8.2|Random-Forest|[Ensembles](core/src/main/scala/aima/core/learning/Ensembles.scala)|
|18.34|19.25|AdaBoost|[AdaBoost](core/src/main/scala/aima/core/learning/AdaBoost.scala)|
|19.2|x|Current-Best-Learning|[CurrentBestLearning](core/src/main/scala/aima/core/learning/knowledge/CurrentBestLearning.scala)|
|19.3|x|Version-Space-Learning|[VersionSpaceLearning](core/src/main/scala/aima/core/learning/knowledge/VersionSpaceLearning.scala)|
|19.8|x|Minimal-Consistent-Det|[MinimalConsistentDet](core/src/main/scala/aima/core/learning/knowledge/MinimalConsistentDet.scala)|
|19.12|x|FOIL|[FOILKnowledgeBase](core/src/main/scala/aima/core/learning/knowledge/FOIL.scala)|
|§20.2.2|§20.2.2|Naive-Bayes|[NaiveBayes](core/src/main/scala/aima/core/learning/NaiveBayes.scala)|
|§20.3.1|§20.3.1|EM (Mixture of Gaussians)|[ExpectationMaximization](core/src/main/scala/aima/core/learning/ExpectationMaximization.scala)|
|§20.3.2|§20.3.2|EM (Bayesian network with a hidden variable)|[ExpectationMaximization](core/src/main/scala/aima/core/learning/ExpectationMaximization.scala)|
|§20.3.3|§20.3.3|Baum-Welch|[BaumWelch](core/src/main/scala/aima/core/probability/temporal/BaumWelch.scala)|
|§18.7|§21.1|Feed-Forward-Network|[NeuralNetwork](core/src/main/scala/aima/core/learning/neural/NeuralNetwork.scala)|
|18.24|§21.4.1|Back-Prop-Learning|[BackPropLearning](core/src/main/scala/aima/core/learning/neural/NeuralNetLearning.scala)|
|x|§21.4|SGD, Adam|[Optimizers](core/src/main/scala/aima/core/learning/neural/NeuralNetLearning.scala)|
|x|§21.3|Convolution, Pooling, Batch-Normalization|[Layers1D](core/src/main/scala/aima/core/learning/neural/Layers1D.scala)|
|§21.2.1|§22.2.1|Direct-Utility-Estimation|[PassiveDUEAgent](core/src/main/scala/aima/core/learning/reinforcement/PassiveDUEAgent.scala)|
|21.2|22.2|Passive-ADP-Agent|[PassiveADPAgent](core/src/main/scala/aima/core/learning/reinforcement/PassiveADPAgent.scala)|
|21.4|22.4|Passive-TD-Agent|[PassiveTDAgent](core/src/main/scala/aima/core/learning/reinforcement/PassiveTDAgent.scala)|
|21.8|22.8|Q-Learning-Agent|[QLearningAgent](core/src/main/scala/aima/core/learning/reinforcement/QLearningAgent.scala)|
|§21.3.2|§22.3.3|SARSA-Agent|[SARSAAgent](core/src/main/scala/aima/core/learning/reinforcement/SARSAAgent.scala)|
|§22.1|§23.1|N-Gram-Models|[NgramModel](core/src/main/scala/aima/core/nlp/NgramModels.scala)|
|§22.1|§23.1|Viterbi-Segmentation|[ViterbiSegmentation](core/src/main/scala/aima/core/nlp/NgramModels.scala)|
|§22.3|x|IR-System|[IRSystem](core/src/main/scala/aima/core/nlp/InformationRetrieval.scala)|
|22.1|x|HITS|[Hits](core/src/main/scala/aima/core/nlp/Hits.scala)|
|x|x|Shift-Decoder, Permutation-Decoder|[Ciphers](core/src/main/scala/aima/core/nlp/Ciphers.scala)|
|§23.1|§23.2|Grammar (CFG, PCFG)|[Grammar](core/src/main/scala/aima/core/nlp/Grammar.scala)|
|23.5|23.5|CYK-Parse|[CYKParse](core/src/main/scala/aima/core/nlp/CYKParse.scala)|
|§23.2|§23.3|Chart-Parse|[ChartParse](core/src/main/scala/aima/core/nlp/ChartParse.scala)|
|23.6|23.8|Sentence-Tree|[Treebank](core/src/main/scala/aima/core/nlp/Treebank.scala)|
|§24.2.1|§25.2.1|Edge-Detection (gradient, Gaussian derivative, Laplacian)|[EdgeDetection](core/src/main/scala/aima/core/perception/EdgeDetection.scala)|
|§24.2.4|§25.2.4|Segmentation (contour detection, k-means, min cut)|[Segmentation](core/src/main/scala/aima/core/perception/Segmentation.scala)|
|§24.3|§25.3|Histogram-of-Oriented-Gradients|[EdgeDetection](core/src/main/scala/aima/core/perception/EdgeDetection.scala)|
|§24.4.1|§25.4.1|Optical-Flow (sum of squared differences)|[OpticalFlow](core/src/main/scala/aima/core/perception/OpticalFlow.scala)|
|x|§25.5|ROI-Pooling|[RoiPooling](core/src/main/scala/aima/core/perception/RoiPooling.scala)|
|25.9|26.6|Monte-Carlo-Localization|[MonteCarloLocalization](core/src/main/scala/aima/core/robotics/MonteCarloLocalization.scala)|
|29.1|x|Powers-Of-2|[PowersOf2](core/src/main/scala/aima/core/util/PowersOf2.scala)|

## Formatting the code
```bash
sbt scalafmt
```

## Test Coverage
```
sbt ";clean;test"
sbt coverageReport
```

reports are generated in the target/scoverage-report folder of the sub-projects

## Other aimacode projects

[`aima-python`](https://github.com/aimacode/aima-python) · [`aima-java`](https://github.com/aimacode/aima-java) · [`aima-csharp`](https://github.com/aimacode/aima-csharp) · [`aima-julia`](https://github.com/aimacode/aima-julia) · [`aima-lisp`](https://github.com/aimacode/aima-lisp) · [`aima-javascript`](https://github.com/aimacode/aima-javascript) · [`aima-pseudocode`](https://github.com/aimacode/aima-pseudocode) · [`aima-exercises`](https://github.com/aimacode/aima-exercises) · [`aima-data`](https://github.com/aimacode/aima-data) · [`aima-glossary`](https://github.com/aimacode/aima-glossary)
