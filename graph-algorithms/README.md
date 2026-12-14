# Graph algorithms: teaching tools

Served at <https://projects.fairflow.co.uk/graph-algorithms/>.

- `network-flow/`: maximum flow and minimum cut (Ford–Fulkerson; widest-path or Edmonds–Karp rule).
- `spanning-trees/`: minimum spanning trees (Kruskal, Prim).
- `lib/algorithms.js`: the algorithms, returning every intermediate state.
- `lib/graphs.js`: the fixed examples and the seeded random graph generators.
- `lib/draw.js`, `lib/style.css`: drawing and page controls, shared by both tools.
- `test/algorithms.test.mjs`: `node --test graph-algorithms/test/*.test.mjs`. Max flow is checked
  against a brute-force minimum cut, spanning trees against brute force over all spanning trees.
  The deploy workflow runs the tests before it publishes.

Rebuilt in December 2026 from the 2014 Mathematica CDF tools by Matthew Fairtlough with Janka
Chlebíková (University of Portsmouth). Network-flow examples 1 and 2 are the networks of that
code (capacities from its `edgeFlows` lists). The original CDFs are in
[fairflow/fairflow-web](https://github.com/fairflow/fairflow-web/tree/main/wolfram/downloads).

No build step: plain ES modules. Every page carries a build stamp that the deploy workflow fills in.
