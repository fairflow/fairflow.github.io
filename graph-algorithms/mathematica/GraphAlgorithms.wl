(* ::Package:: *)

(* GraphAlgorithms.wl

   Maximum flow / minimum cut (Ford-Fulkerson, with a choice of augmenting-path
   rule) and minimum spanning trees (Kruskal, Prim), written so that every
   intermediate state is returned and can drive a Manipulate.

   Companion to the HTML/JS tools in ../lib/algorithms.js; the same examples,
   the same tie-breaking rules. Current Wolfram Language (tested on 15.0):
   results are cross-checked against FindMaximumFlow, its "OptimumFlowData"
   cut, and FindSpanningTree (see tests.wls).

   A rebuild of the 2014 Mathematica CDF tools by Matthew Fairtlough with
   Janka Chlebikova (University of Portsmouth).

   Data
     flow network:    <|"Name", "N", "S", "T", "Edges" -> {{u, v, c}, ...}, "Coordinates"|>
                      edges directed u -> v with capacity c; vertices 1 .. N
     weighted graph:  <|"Name", "N", "Edges" -> {{u, v, w}, ...}, "Coordinates"|>
                      edges undirected with weight w
   Edge identity is the position in the "Edges" list.
*)

BeginPackage["GraphAlgorithms`"];

$GraphAlgorithmsVersion::usage = "$GraphAlgorithmsVersion is the date of this version of the package.";

FlowExamples::usage = "FlowExamples is the list of the two flow networks of the 2014 tool.";
MSTExamples::usage = "MSTExamples is the list of fixed weighted graphs for the spanning-tree tool.";
RandomFlowNetwork::usage = "RandomFlowNetwork[seed, n, m, {cmin, cmax}] is a random plane flow network on n vertices with up to m edges, source 1 at the left and sink n at the right. The same seed gives the same network.";
RandomWeightedGraph::usage = "RandomWeightedGraph[seed, n, m, {wmin, wmax}] is a random connected plane weighted graph on n vertices with up to m edges.";
ToFlowGraph::usage = "ToFlowGraph[net] is the directed Graph of a flow network, with EdgeCapacity and VertexCoordinates.";
ToWeightedGraph::usage = "ToWeightedGraph[g] is the undirected Graph of a weighted graph, with EdgeWeight and VertexCoordinates.";

ResidualArcs::usage = "ResidualArcs[edges, flow] lists the residual arcs: a forward arc for each edge with spare capacity, a backward arc for each edge carrying flow.";
ResidualReach::usage = "ResidualReach[n, edges, flow, s] is the sorted list of vertices reachable from s along residual arcs.";
MaxFlowSteps::usage = "MaxFlowSteps[net, rule] runs Ford-Fulkerson from the zero flow with rule \"Widest\" (largest bottleneck) or \"Shortest\" (Edmonds-Karp), and returns the list of states. State k is the flow after k augmentations, with the augmenting path to the next state (None in the last), its bottleneck, the vertices reachable from s in the residual network, and the edges leaving that set.";
FlowValue::usage = "FlowValue[edges, flow, s] is the net flow out of s.";
CutCapacity::usage = "CutCapacity[edges, sourceSide] is the total capacity of the edges from sourceSide to its complement.";
FeasibleFlowQ::usage = "FeasibleFlowQ[net, flow] is True when flow respects the capacities and is conserved at every vertex other than s and t.";
MaxFlowBuiltin::usage = "MaxFlowBuiltin[net] is FindMaximumFlow on ToFlowGraph[net].";
MinCutBuiltin::usage = "MinCutBuiltin[net] takes the optimum flow of FindMaximumFlow[..., \"OptimumFlowData\"] and gives its value, the flow on each edge, the source side of the cut it determines, the cut edges and their capacity.";

KruskalOrder::usage = "KruskalOrder[edges] lists the edge indices by weight, ties by position.";
KruskalSteps::usage = "KruskalSteps[g] runs Kruskal's algorithm and returns <|\"Order\", \"States\"|>. State 1 is before any edge is examined; each later state records the edge examined, \"Accepted\" or \"Rejected\", the status of every edge, the component of every vertex and the total weight.";
PrimSteps::usage = "PrimSteps[g, start] runs Prim's algorithm from start and returns the list of states: the tree so far, the vertices in it, the candidate edges and the lightest candidate (ties go to the earlier edge).";
MSTWeightBuiltin::usage = "MSTWeightBuiltin[g] is the weight of FindSpanningTree[ToWeightedGraph[g]].";
TreeWeight::usage = "TreeWeight[g, edgeIndices] is the total weight of the listed edges.";

FlowPlot::usage = "FlowPlot[net, state, residual] draws a flow state; with residual True it draws the residual network instead.";
FlowView::usage = "FlowView[net, states, k, residual] is the picture and the commentary for state k (from 0).";
SpanningTreePlot::usage = "SpanningTreePlot[g, state, \"Kruskal\" | \"Prim\"] draws a spanning-tree state.";
SpanningTreeView::usage = "SpanningTreeView[g, alg, start, k] is the picture and the commentary for step k (from 0).";
FlowExplorer::usage = "FlowExplorer[] is the interactive maximum flow / minimum cut explorer. Manipulate options may be given, e.g. SaveDefinitions -> True for a self-contained copy.";
SpanningTreeExplorer::usage = "SpanningTreeExplorer[] is the interactive minimum spanning tree explorer. Manipulate options may be given.";

Begin["`Private`"];

$GraphAlgorithmsVersion = "2026-12-14";

(* ::Section:: *)
(* Layout helpers *)

(* Fit points to x in [0, 1], y in [0, h]. *)
fit[pts_List, h_] := Module[{xs = N[pts[[All, 1]]], ys = N[pts[[All, 2]]]},
  Transpose[{Rescale[xs],
    If[Max[ys] == Min[ys], ConstantArray[h/2, Length[ys]], h Rescale[ys]]}]];

(* Points spread over a box with a minimum separation. *)
scatter[count_Integer, {{x0_, x1_}, {y0_, y1_}}, d_, fixed_List : {}] :=
  Module[{pts = fixed, tries = 0, p, dd},
    While[Length[pts] < Length[fixed] + count && tries < 20000,
      tries++;
      p = {RandomReal[{x0, x1}], RandomReal[{y0, y1}]};
      dd = If[tries > 15000, 0.6 d, d];
      If[AllTrue[pts, EuclideanDistance[p, #] >= dd &], AppendTo[pts, p]]];
    pts];

(* A connected plane graph on the points with up to m edges, as vertex pairs.
   Edges come from the Delaunay triangulation, so none cross: first a
   spanning tree (Kruskal on randomly perturbed lengths), then the shortest
   remaining edges. *)
planeEdges[pts_List, m_Integer] := Module[{n = Length[pts], mesh, idx, pairs, keyed, comp, find, chosen = {}, rest = {}},
  mesh = DelaunayMesh[pts];
  idx = First /@ Nearest[pts -> "Index", MeshCoordinates[mesh]];
  pairs = Union[Sort /@ (idx[[#]] & /@ (MeshCells[mesh, 1][[All, 1]]))];
  keyed = SortBy[pairs, EuclideanDistance @@ pts[[#]] (0.75 + 0.5 RandomReal[]) &];
  comp = Range[n];
  find[x_] := If[comp[[x]] == x, x, comp[[x]] = find[comp[[x]]]];
  Do[With[{a = find[p[[1]]], b = find[p[[2]]]},
      If[a != b, comp[[a]] = b; AppendTo[chosen, p], AppendTo[rest, p]]], {p, keyed}];
  Join[chosen, Take[SortBy[rest, EuclideanDistance @@ pts[[#]] &], UpTo[Max[0, m - Length[chosen]]]]]];

(* ::Section:: *)
(* Examples and random graphs *)

FlowExamples = {
  <|"Name" -> "Example 1", "N" -> 6, "S" -> 1, "T" -> 6,
    "Edges" -> {{1, 4, 11}, {1, 2, 10}, {2, 3, 12}, {2, 5, 4}, {4, 3, 8}, {4, 5, 2}, {5, 6, 14}, {3, 6, 11}},
    "Coordinates" -> fit[{{-1, 0.5}, {0, 1}, {1, 1}, {0, 0}, {1, 0}, {2, 0.5}}, 0.55]|>,
  <|"Name" -> "Example 2", "N" -> 8, "S" -> 1, "T" -> 8,
    "Edges" -> {{1, 2, 4}, {1, 4, 3}, {1, 7, 1}, {2, 3, 10}, {2, 4, 7}, {2, 6, 8}, {3, 4, 9}, {3, 5, 9},
      {3, 6, 4}, {3, 8, 9}, {4, 6, 2}, {4, 7, 10}, {5, 6, 2}, {5, 8, 10}, {6, 8, 4}},
    "Coordinates" -> fit[{{-0.6354, 0.6025}, {1.747, 1.016}, {2.433, 0.7246}, {1.224, 0.4282},
      {3.229, 0.1086}, {2.183, 0.1377}, {0.01535, 0.2016}, {3.862, 0.6025}}, 0.55]|>};

(* Nine towns and the cost of laying cable between neighbours. *)
MSTExamples = {
  <|"Name" -> "Example", "N" -> 9,
    "Edges" -> ({#1 + 1, #2 + 1, #3} & @@@ {
      {0, 1, 4}, {0, 2, 8}, {1, 2, 11}, {1, 3, 8}, {1, 4, 7}, {2, 3, 7}, {2, 5, 1}, {3, 4, 2},
      {3, 5, 6}, {3, 6, 4}, {4, 6, 9}, {4, 7, 14}, {5, 6, 2}, {5, 8, 10}, {6, 7, 10}, {6, 8, 6}, {7, 8, 3}}),
    "Coordinates" -> fit[{#1, 1 - #2} & @@@ {
      {0.06, 0.5}, {0.26, 0.12}, {0.27, 0.86}, {0.45, 0.47}, {0.55, 0.1}, {0.62, 0.82},
      {0.76, 0.42}, {0.94, 0.15}, {0.93, 0.78}}, 0.75]|>};

RandomWeightedGraph[seed_Integer, n_Integer?(# >= 4 &), m_Integer, {wmin_Integer, wmax_Integer}] :=
  BlockRandom[
    Module[{pts, pairs},
      pts = scatter[n, {{0.05, 0.95}, {0.07, 0.93}}, 0.75/Sqrt[n]];
      pairs = planeEdges[pts, Max[n - 1, m]];
      <|"Name" -> "Random " <> ToString[seed], "N" -> n,
        "Edges" -> ({#[[1]], #[[2]], RandomInteger[{wmin, wmax}]} & /@ pairs),
        "Coordinates" -> fit[pts, 0.75]|>],
    RandomSeeding -> seed];

(* Source 1 at the left, sink n at the right; edges mostly left to right,
   a few the other way so that cycles occur. *)
RandomFlowNetwork[seed_Integer, n_Integer?(# >= 4 &), m_Integer, {cmin_Integer, cmax_Integer}] :=
  BlockRandom[
    Module[{s = {0.03, 0.5}, t = {0.97, 0.5}, inner, pts, pairs, edges},
      inner = Drop[scatter[n - 2, {{0.17, 0.83}, {0.06, 0.94}}, 0.7/Sqrt[n], {s, t}], 2];
      pts = Join[{s}, SortBy[inner, First], {t}];
      pairs = planeEdges[pts, Max[n - 1, m]];
      edges = Map[
        Function[pr, Module[{a, b},
          {a, b} = If[pts[[pr[[1]], 1]] <= pts[[pr[[2]], 1]], pr, Reverse[pr]];
          If[! MemberQ[{1, n}, a] && ! MemberQ[{1, n}, b] && RandomReal[] < 0.15, {a, b} = {b, a}];
          {a, b, RandomInteger[{cmin, cmax}]}]], pairs];
      <|"Name" -> "Random " <> ToString[seed], "N" -> n, "S" -> 1, "T" -> n,
        "Edges" -> edges, "Coordinates" -> fit[pts, 0.75]|>],
    RandomSeeding -> seed];

ToFlowGraph[net_Association] := Graph[Range[net["N"]], DirectedEdge @@@ net["Edges"][[All, ;; 2]],
  EdgeCapacity -> net["Edges"][[All, 3]], VertexCoordinates -> net["Coordinates"], VertexLabels -> "Name"];

ToWeightedGraph[g_Association] := Graph[Range[g["N"]], UndirectedEdge @@@ g["Edges"][[All, ;; 2]],
  EdgeWeight -> g["Edges"][[All, 3]], VertexCoordinates -> g["Coordinates"], VertexLabels -> "Name"];

(* ::Section:: *)
(* Flows *)

ResidualArcs[edges_List, flow_List] := Flatten[
  MapIndexed[
    Function[{e, pos}, With[{i = First[pos], f = flow[[First[pos]]]},
      Join[
        If[f < e[[3]], {<|"From" -> e[[1]], "To" -> e[[2]], "Edge" -> i, "Dir" -> 1, "R" -> e[[3]] - f|>}, {}],
        If[f > 0, {<|"From" -> e[[2]], "To" -> e[[1]], "Edge" -> i, "Dir" -> -1, "R" -> f|>}, {}]]]],
    edges], 1];

ResidualReach[n_Integer, edges_List, flow_List, s_Integer] :=
  Module[{arcs = ResidualArcs[edges, flow], seen = ConstantArray[False, n], stack = {s}, x},
    seen[[s]] = True;
    While[stack =!= {},
      x = Last[stack]; stack = Most[stack];
      Do[If[a["From"] == x && ! seen[[a["To"]]], seen[[a["To"]]] = True; AppendTo[stack, a["To"]]], {a, arcs}]];
    Flatten[Position[seen, True]]];

walkBack[prev_List, s_, t_] := Module[{path = {}, x = t},
  While[x != s, PrependTo[path, prev[[x]]]; x = prev[[x]]["From"]];
  path];

(* Shortest augmenting path (fewest arcs): breadth-first, arcs in edge
   order, forward before backward. The Edmonds-Karp rule. *)
shortestPath[n_, arcs_, s_, t_] :=
  Module[{prev = ConstantArray[None, n], seen = ConstantArray[False, n], queue = {s}, x},
    seen[[s]] = True;
    While[queue =!= {},
      x = First[queue]; queue = Rest[queue];
      Do[If[a["From"] == x && ! seen[[a["To"]]],
          seen[[a["To"]]] = True; prev[[a["To"]]] = a; AppendTo[queue, a["To"]]], {a, arcs}]];
    If[seen[[t]], walkBack[prev, s, t], None]];

(* Widest augmenting path: largest bottleneck, ties to fewer arcs. The rule
   of the 2014 tool, which listed every simple s-t path and took the one with
   the largest bottleneck; this Dijkstra-style search finds the same value. *)
widestPath[n_, arcs_, s_, t_] :=
  Module[{width = ConstantArray[0, n], hops = ConstantArray[Infinity, n], prev = ConstantArray[None, n],
      done = ConstantArray[False, n], x, w, h},
    width[[s]] = Infinity; hops[[s]] = 0;
    While[True,
      x = 0;
      Do[If[! done[[i]] && width[[i]] =!= 0 &&
          (x == 0 || width[[i]] > width[[x]] || (width[[i]] == width[[x]] && hops[[i]] < hops[[x]])), x = i], {i, n}];
      If[x == 0, Break[]];
      done[[x]] = True;
      If[x == t, Break[]];
      Do[If[a["From"] == x && ! done[[a["To"]]],
          w = Min[width[[x]], a["R"]]; h = hops[[x]] + 1;
          If[w > width[[a["To"]]] || (w == width[[a["To"]]] && h < hops[[a["To"]]]),
            width[[a["To"]]] = w; hops[[a["To"]]] = h; prev[[a["To"]]] = a]], {a, arcs}]];
    If[width[[t]] =!= 0, walkBack[prev, s, t], None]];

FlowValue[edges_List, flow_List, s_Integer] :=
  Total[MapThread[Which[#1[[1]] == s, #2, #1[[2]] == s, -#2, True, 0] &, {edges, flow}]];

CutCapacity[edges_List, side_List] :=
  Total[Cases[edges, {u_, v_, c_} /; MemberQ[side, u] && ! MemberQ[side, v] :> c]];

FeasibleFlowQ[net_Association, flow_List] := Module[{e = net["Edges"], net0},
  net0 = ConstantArray[0, net["N"]];
  Do[net0[[e[[i, 1]]]] -= flow[[i]]; net0[[e[[i, 2]]]] += flow[[i]], {i, Length[e]}];
  And @@ MapThread[0 <= #1 <= #2 &, {flow, e[[All, 3]]}] &&
    And @@ Table[v == net["S"] || v == net["T"] || net0[[v]] == 0, {v, net["N"]}]];

MaxFlowSteps[net_Association, rule_String : "Widest", limit_Integer : 1000] :=
  Module[{n = net["N"], edges = net["Edges"], s = net["S"], t = net["T"], find, flow, states = {},
      arcs, path, bn, reach, cut},
    find = Switch[rule, "Widest", widestPath, "Shortest", shortestPath];
    flow = ConstantArray[0, Length[edges]];
    Do[
      arcs = ResidualArcs[edges, flow];
      path = find[n, arcs, s, t];
      bn = If[path === None, 0, Min[#["R"] & /@ path]];
      reach = ResidualReach[n, edges, flow, s];
      cut = Flatten[Position[edges, {u_, v_, _} /; MemberQ[reach, u] && ! MemberQ[reach, v], {1}, Heads -> False]];
      AppendTo[states, <|"Flow" -> flow, "Value" -> FlowValue[edges, flow, s], "Path" -> path,
        "Bottleneck" -> bn, "Reach" -> reach, "CutEdges" -> cut|>];
      If[path === None, Break[]];
      Do[flow[[a["Edge"]]] += a["Dir"] bn, {a, path}],
      {k, 0, limit}];
    states];

MaxFlowBuiltin[net_Association] := FindMaximumFlow[ToFlowGraph[net], net["S"], net["T"]];

(* The built-in optimum flow, its residual network, and the cut it gives.
   (In 15.0 the "ResidualGraph" property of OptimumFlowData does not
   evaluate, so the residual reach is computed here from "FlowMatrix".) *)
MinCutBuiltin[net_Association] := Module[{data, fm, flow, side},
  data = FindMaximumFlow[ToFlowGraph[net], net["S"], net["T"], "OptimumFlowData"];
  fm = data["FlowMatrix"];
  flow = fm[[#[[1]], #[[2]]]] & /@ net["Edges"];
  side = ResidualReach[net["N"], net["Edges"], flow, net["S"]];
  <|"Value" -> data["FlowValue"], "Flow" -> flow, "SourceSide" -> side,
    "CutEdges" -> Flatten[Position[net["Edges"], {u_, v_, _} /; MemberQ[side, u] && ! MemberQ[side, v], {1}, Heads -> False]],
    "Capacity" -> CutCapacity[net["Edges"], side]|>];

(* ::Section:: *)
(* Spanning trees *)

KruskalOrder[edges_List] := SortBy[Range[Length[edges]], {edges[[#, 3]] &, Identity}];

KruskalSteps[g_Association] :=
  Module[{n = g["N"], edges = g["Edges"], order, comp, find, status, states, total = 0, acc = 0, a, b, verdict, snap},
    order = KruskalOrder[edges];
    comp = Range[n];
    find[x_] := If[comp[[x]] == x, x, comp[[x]] = find[comp[[x]]]];
    snap[edge_, v_] := <|"Edge" -> edge, "Verdict" -> v, "Status" -> status,
      "Component" -> (find /@ Range[n]), "Total" -> total|>;
    status = ConstantArray["Waiting", Length[edges]];
    states = {snap[None, None]};
    Do[
      If[acc == n - 1, Break[]];
      a = find[edges[[i, 1]]]; b = find[edges[[i, 2]]];
      If[a == b, verdict = "Rejected",
        comp[[Max[a, b]]] = Min[a, b]; verdict = "Accepted"; total += edges[[i, 3]]; acc++];
      status[[i]] = verdict;
      AppendTo[states, snap[i, verdict]],
      {i, order}];
    <|"Order" -> order, "States" -> states|>];

PrimSteps[g_Association, start_Integer : 1] :=
  Module[{n = g["N"], edges = g["Edges"], inTree, tree = {}, states = {}, total = 0, cands, best},
    inTree = ConstantArray[False, n]; inTree[[start]] = True;
    While[True,
      cands = Select[Range[Length[edges]], inTree[[edges[[#, 1]]]] =!= inTree[[edges[[#, 2]]]] &];
      best = If[cands === {}, None, First[MinimalBy[cands, edges[[#, 3]] &]]];
      AppendTo[states, <|"Tree" -> tree, "InTree" -> Flatten[Position[inTree, True]],
        "Candidates" -> cands, "Best" -> best, "Total" -> total|>];
      If[best === None, Break[]];
      AppendTo[tree, best]; total += edges[[best, 3]];
      inTree[[edges[[best, 1]]]] = True; inTree[[edges[[best, 2]]]] = True];
    states];

TreeWeight[g_Association, idx_List] := Total[g["Edges"][[idx, 3]]];

MSTWeightBuiltin[g_Association] := Module[{w},
  w = AssociationThread[(Sort /@ g["Edges"][[All, ;; 2]]) -> g["Edges"][[All, 3]]];
  Total[w[Sort[List @@ #]] & /@ EdgeList[FindSpanningTree[ToWeightedGraph[g]]]]];

(* ::Section:: *)
(* Drawing *)

$r = 0.03;
red = RGBColor[0.84, 0.19, 0.15]; blue = RGBColor[0.16, 0.4, 0.74]; green = RGBColor[0.12, 0.58, 0.3];
orange = RGBColor[0.93, 0.55, 0.1]; purple = RGBColor[0.5, 0.25, 0.65]; pale = RGBColor[0.82, 0.9, 1.];

normal[p_, q_] := With[{d = Normalize[q - p]}, {-d[[2]], d[[1]]}];

arrow[p_, q_, off_] := With[{d = Normalize[q - p], nn = normal[p, q]},
  Arrow[{p + off nn + 1.1 $r d, q + off nn - 1.1 $r d}]];

label[p_, q_, off_, txt_, col_] :=
  Text[Style[txt, 10, col, Bold, Background -> Directive[White, Opacity[0.85]]], (p + q)/2 + off normal[p, q]];

vertex[p_, lbl_, fill_] := {EdgeForm[{GrayLevel[0.25], AbsoluteThickness[1]}], FaceForm[fill], Disk[p, $r],
  Text[Style[lbl, 10, Bold, GrayLevel[0.1]], p]};

frame[prims_] := Graphics[prims, ImageSize -> 560, PlotRange -> All, PlotRangePadding -> Scaled[0.06]];

FlowPlot[net_Association, st_Association, residual_ : False] :=
  Module[{c = net["Coordinates"], e = net["Edges"], f = st["Flow"], path, pathKeys, final, edgePrims, vtx},
    path = Replace[st["Path"], None -> {}];
    pathKeys = {#["Edge"], #["Dir"]} & /@ path;
    final = st["Path"] === None;
    edgePrims = If[! TrueQ[residual],
      Table[With[{p = c[[e[[i, 1]]]], q = c[[e[[i, 2]]]], onPath = MemberQ[pathKeys[[All, 1]], i],
          onCut = final && MemberQ[st["CutEdges"], i]},
        {Arrowheads[0.025],
          Which[onPath, Directive[red, AbsoluteThickness[4]],
            onCut, Directive[purple, AbsoluteThickness[1.5 + 3 f[[i]]/e[[i, 3]]], Dashing[{0.012, 0.008}]],
            f[[i]] > 0, Directive[blue, AbsoluteThickness[1.5 + 3 f[[i]]/e[[i, 3]]]],
            True, Directive[GrayLevel[0.6], AbsoluteThickness[1.2]]],
          arrow[p, q, 0],
          label[p, q, 0.035, ToString[f[[i]]] <> "/" <> ToString[e[[i, 3]]], If[onPath, red, GrayLevel[0.15]]]}],
        {i, Length[e]}],
      Map[Function[a, With[{p = c[[a["From"]]], q = c[[a["To"]]], onPath = MemberQ[pathKeys, {a["Edge"], a["Dir"]}]},
          {Arrowheads[0.022],
            Which[onPath, Directive[red, AbsoluteThickness[3.5]],
              a["Dir"] == 1, Directive[GrayLevel[0.45], AbsoluteThickness[1.3]],
              True, Directive[orange, AbsoluteThickness[1.3]]],
            arrow[p, q, -0.014],
            label[p, q, -0.045, ToString[a["R"]], Which[onPath, red, a["Dir"] == 1, GrayLevel[0.3], True, orange]]}]],
        ResidualArcs[e, f]]];
    vtx = Table[vertex[c[[v]], Which[v == net["S"], "s", v == net["T"], "t", True, ToString[v]],
        If[MemberQ[st["Reach"], v], pale, White]], {v, net["N"]}];
    frame[{edgePrims, vtx}]];

pathString[path_List] := StringJoin[ToString[path[[1]]["From"]],
  (If[#["Dir"] == 1, " \[RightArrow] ", " \[LeftArrow] "] <> ToString[#["To"]]) & /@ path];

FlowView[net_Association, states_List, k0_Integer, residual_ : False] :=
  Module[{last = Length[states] - 1, k, st, txt},
    k = Clip[k0, {0, last}];
    st = states[[k + 1]];
    txt = If[st["Path"] === None,
      Column[{
        Row[{"Step ", k, " of ", last, ": no augmenting path remains, so the flow is maximum. Value ", Style[st["Value"], Bold], "."}],
        Row[{"Minimum cut: source side {", Row[st["Reach"], ", "], "} (shaded), capacity ",
          Style[CutCapacity[net["Edges"], st["Reach"]], Bold], " (cut edges dashed)."}],
        Row[{"Built-in check: FindMaximumFlow gives ", MaxFlowBuiltin[net], "."}]}],
      Column[{
        Row[{"Step ", k, " of ", last, ": flow value ", Style[st["Value"], Bold], "."}],
        Row[{"Augmenting path ", Style[pathString[st["Path"]], red],
          If[MemberQ[#["Dir"] & /@ st["Path"], -1], " (\[LeftArrow] is a backward arc)", ""], ", bottleneck ",
          Style[st["Bottleneck"], Bold], "."}],
        Row[{"Shaded: vertices reachable from s in the residual network."}]}]];
    Column[{FlowPlot[net, st, residual], txt}, Spacings -> 1]];

componentColours[comp_List] := With[{ids = DeleteDuplicates[comp]},
  (ColorData[97][First[FirstPosition[ids, #]]] &) /@ comp];

SpanningTreePlot[g_Association, st_Association, "Kruskal"] :=
  Module[{c = g["Coordinates"], e = g["Edges"], cols},
    cols = componentColours[st["Component"]];
    frame[{
      Table[With[{p = c[[e[[i, 1]]]], q = c[[e[[i, 2]]]], s = st["Status"][[i]], cur = st["Edge"] === i},
        {If[cur, {Opacity[0.35], Yellow, AbsoluteThickness[14], Line[{p, q}]}, {}],
          Switch[s, "Accepted", Directive[green, AbsoluteThickness[4]],
            "Rejected", Directive[red, AbsoluteThickness[1.5], Dashing[{0.01, 0.01}]],
            _, Directive[GrayLevel[0.6], AbsoluteThickness[1.2]]],
          Line[{p, q}], label[p, q, 0.03, ToString[e[[i, 3]]], GrayLevel[0.15]]}], {i, Length[e]}],
      Table[vertex[c[[v]], ToString[v], Lighter[cols[[v]], 0.55]], {v, g["N"]}]}]];

SpanningTreePlot[g_Association, st_Association, "Prim"] :=
  Module[{c = g["Coordinates"], e = g["Edges"]},
    frame[{
      Table[With[{p = c[[e[[i, 1]]]], q = c[[e[[i, 2]]]]},
        {Which[st["Best"] === i, Directive[red, AbsoluteThickness[4]],
            MemberQ[st["Tree"], i], Directive[green, AbsoluteThickness[4]],
            MemberQ[st["Candidates"], i], Directive[orange, AbsoluteThickness[2]],
            True, Directive[GrayLevel[0.6], AbsoluteThickness[1.2]]],
          Line[{p, q}], label[p, q, 0.03, ToString[e[[i, 3]]], GrayLevel[0.15]]}], {i, Length[e]}],
      Table[vertex[c[[v]], ToString[v], If[MemberQ[st["InTree"], v], Lighter[green, 0.6], White]], {v, g["N"]}]}]];

edgeString[g_, i_] := With[{e = g["Edges"][[i]]}, ToString[e[[1]]] <> "\[Dash]" <> ToString[e[[2]]] <> " (" <> ToString[e[[3]]] <> ")"];

SpanningTreeView[g_Association, "Kruskal", _, k0_Integer] :=
  Module[{states = KruskalSteps[g]["States"], last, k, st, txt},
    last = Length[states] - 1; k = Clip[k0, {0, last}]; st = states[[k + 1]];
    txt = Column[{
      Which[k == 0, "Step 0: edges are taken lightest first; each joins two components or is rejected.",
        st["Verdict"] === "Accepted", Row[{"Step ", k, " of ", last, ": edge ", edgeString[g, st["Edge"]],
          " accepted: it joins two components."}],
        True, Row[{"Step ", k, " of ", last, ": edge ", edgeString[g, st["Edge"]],
          " rejected: its ends are already in one component, so it would make a cycle."}]],
      Row[{"Weight so far ", Style[st["Total"], Bold],
        If[k == last, Row[{". Done: minimum spanning tree. Built-in check: FindSpanningTree gives ", MSTWeightBuiltin[g], "."}], "."]}]}];
    Column[{SpanningTreePlot[g, st, "Kruskal"], txt}, Spacings -> 1]];

SpanningTreeView[g_Association, "Prim", start_Integer, k0_Integer] :=
  Module[{states = PrimSteps[g, Clip[start, {1, g["N"]}]], last, k, st, txt},
    last = Length[states] - 1; k = Clip[k0, {0, last}]; st = states[[k + 1]];
    txt = Column[{
      If[st["Best"] === None,
        Row[{"Step ", k, " of ", last, ": every vertex is in the tree. Done: weight ", Style[st["Total"], Bold],
          ". Built-in check: FindSpanningTree gives ", MSTWeightBuiltin[g], "."}],
        Row[{"Step ", k, " of ", last, ": tree weight ", Style[st["Total"], Bold], ". ", Length[st["Candidates"]],
          " candidate edges (orange) leave the tree; the lightest is ", Style[edgeString[g, st["Best"]], red], "."}]]}];
    Column[{SpanningTreePlot[g, st, "Prim"], txt}, Spacings -> 1]];

(* ::Section:: *)
(* Explorers *)

pickNetwork[ex_, seed_, n_] := Switch[ex,
  "Example 1", FlowExamples[[1]], "Example 2", FlowExamples[[2]],
  _, RandomFlowNetwork[seed, n, 2 n, {1, 20}]];

pickWeighted[ex_, seed_, n_] := If[ex === "Example", MSTExamples[[1]], RandomWeightedGraph[seed, n, 2 n, {1, 20}]];

(* The outer Manipulate chooses the graph; the inner one steps through the
   run, so its slider always has the right length and restarts at 0. *)
flowStepper[net_Association, rule_String] := With[{states = MaxFlowSteps[net, rule]},
  With[{last = Max[1, Length[states] - 1]},
    Manipulate[FlowView[net, states, k, residual],
      {{k, 0, "step"}, 0, last, 1, Appearance -> {"Labeled", "Open"}, AnimationRate -> 1},
      {{residual, False, "draw"}, {False -> "flow", True -> "residual network"}},
      FrameMargins -> 0, Paneled -> False]]];

FlowExplorer[opts : OptionsPattern[]] := Manipulate[flowStepper[pickNetwork[network, seed, n], rule],
  {{network, "Example 1", "network"}, {"Example 1", "Example 2", "Random"}},
  {{rule, "Widest", "path rule"}, {"Widest" -> "widest (largest bottleneck)", "Shortest" -> "shortest (Edmonds\[Dash]Karp)"}},
  Delimiter,
  Style["random networks", Italic],
  {{seed, 1, "seed"}, 1, 999, 1, Appearance -> "Labeled"},
  {{n, 8, "vertices"}, 4, 14, 1, Appearance -> "Labeled"},
  opts, TrackedSymbols :> {network, rule, seed, n}];

treeStepper[g_Association, alg_String, start_Integer] :=
  With[{last = Max[1, If[alg === "Kruskal", Length[KruskalSteps[g]["States"]], Length[PrimSteps[g, Clip[start, {1, g["N"]}]]]] - 1]},
    Manipulate[SpanningTreeView[g, alg, start, k],
      {{k, 0, "step"}, 0, last, 1, Appearance -> {"Labeled", "Open"}, AnimationRate -> 1},
      FrameMargins -> 0, Paneled -> False]];

SpanningTreeExplorer[opts : OptionsPattern[]] := Manipulate[treeStepper[pickWeighted[graph, seed, n], alg, start],
  {{graph, "Example", "graph"}, {"Example", "Random"}},
  {{alg, "Kruskal", "algorithm"}, {"Kruskal", "Prim"}},
  {{start, 1, "Prim start vertex"}, 1, 16, 1, Appearance -> "Labeled"},
  Delimiter,
  Style["random graphs", Italic],
  {{seed, 1, "seed"}, 1, 999, 1, Appearance -> "Labeled"},
  {{n, 9, "vertices"}, 4, 16, 1, Appearance -> "Labeled"},
  opts, TrackedSymbols :> {graph, alg, start, seed, n}];

End[];
EndPackage[];
