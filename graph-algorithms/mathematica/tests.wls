#!/usr/bin/env wolframscript
(* Tests for GraphAlgorithms.wl. Run once, it exits:
     wolframscript -file graph-algorithms/mathematica/tests.wls
   Our step-by-step functions are checked against the built-ins
   (FindMaximumFlow, FindSpanningTree) and against the known values of the
   examples (max flow 17 and 6, minimum spanning tree weight 29). *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "GraphAlgorithms.wl"}]];

pass = 0; fail = 0; failures = {};
SetAttributes[check, HoldRest];
check[name_, expr_] := With[{r = Check[TrueQ[expr], $Failed]},
  If[r === True, pass++, fail++; If[Length[failures] < 40, AppendTo[failures, name]]]];

(* The largest bottleneck of any s-t path in the residual network. *)
bestBottleneck[net_, flow_] := Module[{arcs = ResidualArcs[net["Edges"], flow], ws},
  ws = Reverse[Union[#["R"] & /@ arcs]];
  SelectFirst[ws, Function[w, With[{g = Graph[Range[net["N"]], DirectedEdge[#["From"], #["To"]] & /@ Select[arcs, #["R"] >= w &]]},
    MemberQ[VertexOutComponent[g, net["S"]], net["T"]]]], 0]];

(* Fewest arcs on an s-t path in the residual network. *)
fewestArcs[net_, flow_] := GraphDistance[
  Graph[Range[net["N"]], DirectedEdge[#["From"], #["To"]] & /@ ResidualArcs[net["Edges"], flow]], net["S"], net["T"]];

checkNetwork[net_, tag_] := Module[{builtin = MaxFlowBuiltin[net], bcut = MinCutBuiltin[net]},
  Do[With[{states = MaxFlowSteps[net, rule]}, With[{final = Last[states]},
      check[{tag, rule, "value = FindMaximumFlow"}, final["Value"] == builtin];
      check[{tag, rule, "value = own cut capacity"}, final["Value"] == CutCapacity[net["Edges"], final["Reach"]]];
      check[{tag, rule, "t not on source side"}, ! MemberQ[final["Reach"], net["T"]]];
      check[{tag, rule, "every state feasible"}, AllTrue[states, FeasibleFlowQ[net, #["Flow"]] &]];
      check[{tag, rule, "values rise by the bottleneck"},
        And @@ MapThread[#2["Value"] == #1["Value"] + #1["Bottleneck"] &, {Most[states], Rest[states]}]];
      check[{tag, rule, "path rule respected"},
        AllTrue[Most[states], If[rule === "Widest",
          #["Bottleneck"] == bestBottleneck[net, #["Flow"]],
          Length[#["Path"]] == fewestArcs[net, #["Flow"]]] &]]]],
    {rule, {"Widest", "Shortest"}}];
  check[{tag, "built-in flow feasible"}, FeasibleFlowQ[net, bcut["Flow"]]];
  check[{tag, "built-in cut capacity = FindMaximumFlow"}, bcut["Capacity"] == builtin == bcut["Value"]]];

checkWeighted[g_, tag_] := Module[{builtin = MSTWeightBuiltin[g], k = KruskalSteps[g], kt, tree},
  kt = Last[k["States"]];
  tree = Flatten[Position[kt["Status"], "Accepted"]];
  check[{tag, "Kruskal = FindSpanningTree"}, kt["Total"] == builtin];
  check[{tag, "Kruskal tree spans"}, Length[tree] == g["N"] - 1 &&
    ConnectedGraphQ[Graph[Range[g["N"]], UndirectedEdge @@@ g["Edges"][[tree, ;; 2]]]]];
  check[{tag, "Kruskal total = edge weights"}, TreeWeight[g, tree] == kt["Total"]];
  check[{tag, "Kruskal rejects only cycle edges"}, AllTrue[Rest[k["States"]],
    #["Verdict"] === "Accepted" || #["Component"][[g["Edges"][[#["Edge"], 1]]]] == #["Component"][[g["Edges"][[#["Edge"], 2]]]] &]];
  Do[With[{ps = PrimSteps[g, v]},
      check[{tag, "Prim from " <> ToString[v] <> " = Kruskal"}, Last[ps]["Total"] == kt["Total"] &&
        Length[Last[ps]["Tree"]] == g["N"] - 1 && Length[Last[ps]["InTree"]] == g["N"]]],
    {v, g["N"]}]];

(* Fixed examples and their known values *)
check["Example 1 max flow 17", Last[MaxFlowSteps[FlowExamples[[1]]]]["Value"] == 17];
check["Example 2 max flow 6", Last[MaxFlowSteps[FlowExamples[[2]]]]["Value"] == 6];
check["MST example weight 29", Last[KruskalSteps[MSTExamples[[1]]]["States"]]["Total"] == 29];
Do[checkNetwork[FlowExamples[[i]], FlowExamples[[i]]["Name"]], {i, Length[FlowExamples]}];
checkWeighted[MSTExamples[[1]], "MST example"];

(* Seeded random graphs *)
Do[
  With[{n = 4 + Mod[seed, 11]},
    With[{net = RandomFlowNetwork[seed, n, 2 n, {1, 20}], g = RandomWeightedGraph[seed, n + 2, 2 n + 4, {1, 20}]},
      check[{"seed", seed, "network reproducible"}, net === RandomFlowNetwork[seed, n, 2 n, {1, 20}]];
      check[{"seed", seed, "weighted graph connected"}, ConnectedGraphQ[ToWeightedGraph[g]]];
      checkNetwork[net, {"flow seed", seed}];
      checkWeighted[g, {"tree seed", seed}]]],
  {seed, 1, 100}];

(* The explorers' views evaluate without messages at every step *)
Do[With[{states = MaxFlowSteps[net, rule]},
    check[{"FlowView", net["Name"], rule}, AllTrue[Range[0, Length[states] - 1],
      Function[k, Head[FlowView[net, states, k, False]] === Column && Head[FlowView[net, states, k, True]] === Column]]]],
  {net, Join[FlowExamples, {RandomFlowNetwork[5, 12, 24, {1, 20}]}]}, {rule, {"Widest", "Shortest"}}];
Do[With[{g = gg},
    check[{"SpanningTreeView Kruskal", g["Name"]}, AllTrue[Range[0, Length[KruskalSteps[g]["States"]]],
      Head[SpanningTreeView[g, "Kruskal", 1, #]] === Column &]];
    check[{"SpanningTreeView Prim", g["Name"]}, AllTrue[Range[0, g["N"]],
      Head[SpanningTreeView[g, "Prim", 2, #]] === Column &]]],
  {gg, Join[MSTExamples, {RandomWeightedGraph[5, 12, 24, {1, 20}]}]}];

Print["Wolfram ", $Version];
Print["passed ", pass, ", failed ", fail];
If[fail > 0, Print["failures: ", failures]];
Exit[If[fail == 0, 0, 1]];
