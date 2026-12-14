#!/usr/bin/env wolframscript
(* Builds GraphAlgorithmsExplorer.nb from this script, so the notebook is
   reproducible and carries no hand-edited code. Run once, it exits:
     wolframscript -file graph-algorithms/mathematica/build.wls
   Every Input cell is evaluated here first (in this kernel, with the
   package loaded); the build stops if any of them raises a message. The
   notebook is saved without outputs. *)

dir = DirectoryName[$InputFileName];
Get[FileNameJoin[{dir, "GraphAlgorithms.wl"}]];

git = StringTrim[RunProcess[{"git", "-C", dir, "rev-parse", "--short", "HEAD"}, "StandardOutput"]];
stamp = DateString[{"Year", "-", "Month", "-", "Day", " ", "Hour", ":", "Minute", " ", "TimeZoneName"}];

text[s_] := Cell[s, "Text"];
code[s_] := Cell[s, "Input"];
(* A question whose answer is hidden in a closed group: click the triangle. *)
qa[q_, a_] := Cell[CellGroupData[{
    Cell[q, "Item", ShowGroupOpener -> True],
    Cell[a, "ItemParagraph", Background -> RGBColor[0.95, 0.97, 1.]]}, Closed]];

loadCell = "Get[FileNameJoin[{NotebookDirectory[], \"GraphAlgorithms.wl\"}]]";

cells = {
  Cell["Graph algorithms explorer", "Title"],
  Cell["Maximum flow and minimum cut; minimum spanning trees", "Subtitle"],
  Cell["Built " <> stamp <> " from commit " <> git <> " of fairflow/fairflow.github.io, with Wolfram " <>
    ToString[$VersionNumber] <> ". Package version " <> $GraphAlgorithmsVersion <> ".", "Text",
    FontColor -> GrayLevel[0.4], FontSize -> 11],
  text["Interactive tools for learning how classic graph algorithms work, one step at a time. A rebuild in current \
Wolfram Language of the 2014 teaching tools by Matthew Fairtlough with Janka Chlebíková (University of Portsmouth). \
The browser version is at https://projects.fairflow.co.uk/graph-algorithms/."],
  text["To start, evaluate the notebook (Evaluation \[FilledRightTriangle] Evaluate Notebook). The code is all in \
GraphAlgorithms.wl, which must sit in the same folder as this notebook."],
  Cell[CellGroupData[{
    Cell["Setup", "Section"],
    code[loadCell]}, Open]],

  Cell[CellGroupData[{
    Cell["Maximum flow and minimum cut", "Section"],
    text["How much can flow from the source s to the sink t, when each edge carries at most its capacity? \
Ford\[Dash]Fulkerson starts from the zero flow and repeatedly finds an augmenting path in the residual network: \
a path from s to t that uses edges with spare capacity forwards, or edges already carrying flow backwards \
(cancelling some of that flow). The flow along the path rises by its bottleneck, the smallest spare capacity on it. \
When no augmenting path remains, the vertices still reachable from s form the source side of a cut whose \
capacity equals the flow: the flow is maximum and the cut minimum."],
    text["Labels show flow/capacity. Red: the augmenting path to the next step. Shaded vertices: reachable from s \
in the residual network. In the last step the cut edges are dashed. Switch the drawing to the residual network to \
see the arcs the next path can use; orange arcs are backward."],
    code["FlowExplorer[]"],
    Cell[CellGroupData[{
      Cell["Try this", "Subsection"],
      qa["In Example 1 with the widest-path rule, how many augmentations are needed, and what is the maximum flow?",
        "Four augmentations, with bottlenecks 10, 4, 2, 1: the maximum flow is 17."],
      qa["The second augmenting path in Example 1 (widest rule) has a backward arc. Which, and what does it do?",
        "The path is 1 \[RightArrow] 4 \[RightArrow] 3 \[LeftArrow] 2 \[RightArrow] 5 \[RightArrow] 6. The arc 3 \[LeftArrow] 2 \
cancels 4 units of the flow that the first path sent along edge 2 \[RightArrow] 3, so that those units can go \
2 \[RightArrow] 5 \[RightArrow] 6 instead, while vertex 3 now receives 4 units from 4."],
      qa["Find the minimum cut of Example 1 and check its capacity.",
        "Source side {1, 2, 3, 4}. The edges leaving it are 2 \[RightArrow] 5 (4), 4 \[RightArrow] 5 (2) and \
3 \[RightArrow] 6 (11): capacity 17, equal to the maximum flow."],
      qa["Switch to the shortest-path rule (Edmonds\[Dash]Karp). Does Example 1 take a different route to the same answer?",
        "Yes. The paths are now 1\[RightArrow]4\[RightArrow]3\[RightArrow]6 (8), 1\[RightArrow]4\[RightArrow]5\[RightArrow]6 (2), \
1\[RightArrow]2\[RightArrow]3\[RightArrow]6 (3), 1\[RightArrow]2\[RightArrow]5\[RightArrow]6 (4): four augmentations, no \
backward arcs, and the same maximum 17 with the same minimum cut."],
      qa["Why must the capacity of the final cut equal the value of the flow?",
        "No residual arc leaves the source side. So every edge from the source side to the sink side is full, and \
every edge back from the sink side carries nothing. The flow across the cut is therefore exactly its capacity, and \
no flow can exceed the capacity of any cut: this is the max-flow min-cut theorem."],
      qa["Example 2 has maximum flow 6. Which two edges form its minimum cut?",
        "Source side {1, 4, 7}; the cut edges are 1 \[RightArrow] 2 (capacity 4) and 4 \[RightArrow] 6 (capacity 2)."]},
      Open]]}, Open]],

  Cell[CellGroupData[{
    Cell["Minimum spanning trees", "Section"],
    text["Connect every vertex as cheaply as possible. Kruskal's algorithm takes the edges lightest first and \
accepts an edge unless both its ends are already in one component (vertices of one colour), when it would make \
a cycle. Prim's algorithm grows a single tree from a start vertex, each time adding the lightest edge that leaves it."],
    text["Kruskal: green edges are accepted, red dashed edges rejected; the edge being examined is highlighted. \
Prim: green is the tree, orange the candidate edges, red the lightest candidate, added at the next step."],
    code["SpanningTreeExplorer[]"],
    Cell[CellGroupData[{
      Cell["Try this", "Subsection"],
      qa["Run Kruskal on the example. Which edge is rejected, and why?",
        "Edge 4\[Dash]6 (weight 6). By then 4 and 6 are already joined through 4\[Dash]7 and 6\[Dash]7, so it would close a cycle."],
      qa["Kruskal stops after examining 9 of the 17 edges. Why can it stop early?",
        "A spanning tree on 9 vertices has 8 edges. Once 8 edges are accepted the tree is complete, and the remaining \
edges could only make cycles."],
      qa["Run Prim from vertex 1 and from vertex 9. Do you get the same tree?",
        "The same 8 edges, of total weight 29, added in a different order. Here the minimum spanning tree is unique; \
when several spanning trees share the minimum weight, different start vertices can give different ones."],
      qa["Is the minimum spanning tree of the example unique, although some weights repeat?",
        "Yes: checking all 24310 sets of 8 edges finds exactly one spanning tree of weight 29. Distinct weights are \
enough for uniqueness but not necessary."],
      qa["Why is the lightest edge leaving Prim's tree always safe to add?",
        "Cut property: for any division of the vertices into two sets, a lightest edge crossing it belongs to some \
minimum spanning tree. Prim applies this to the cut between the tree and the rest; Kruskal to the cut around one \
of the two components an accepted edge joins."]},
      Open]]}, Open]],

  Cell[CellGroupData[{
    Cell["Using the functions directly", "Section"],
    text["The explorers are built on functions that return every intermediate state. They agree with the built-in \
FindMaximumFlow and FindSpanningTree on the examples and on 100 random graphs (tests.wls)."],
    code["MaxFlowSteps[FlowExamples[[1]], \"Widest\"][[All, {\"Value\", \"Bottleneck\"}]] // Dataset"],
    code["FindMaximumFlow[ToFlowGraph[FlowExamples[[1]]], 1, 6, \"OptimumFlowData\"][\"FlowGraph\"]"],
    code["KruskalSteps[MSTExamples[[1]]][\"States\"][[All, {\"Edge\", \"Verdict\", \"Total\"}]] // Dataset"],
    code["With[{g = ToWeightedGraph[MSTExamples[[1]]]}, HighlightGraph[g, FindSpanningTree[g]]]"],
    code["FlowView[RandomFlowNetwork[42, 10, 20, {1, 20}], MaxFlowSteps[RandomFlowNetwork[42, 10, 20, {1, 20}]], 0, False]"]},
    Open]]};

(* Evaluate every Input cell here, the load cell with this folder in place of NotebookDirectory[]. *)
inputs = Cases[cells, Cell[s_String, "Input", ___] :> s, Infinity];
bad = Select[inputs, Function[s,
  Check[ToExpression[StringReplace[s, "NotebookDirectory[]" -> ToString[dir, InputForm]]]; False, True]]];
If[bad =!= {}, Print["cells raising messages: ", bad]; Exit[1]];
Print["evaluated ", Length[inputs], " input cells without messages"];

nb = Notebook[cells, StyleDefinitions -> "Default.nb", WindowTitle -> "Graph algorithms explorer"];
out = FileNameJoin[{dir, "GraphAlgorithmsExplorer.nb"}];
Export[out, nb, "NB"];
Print["wrote ", out, " (commit ", git, ", ", stamp, ")"];
