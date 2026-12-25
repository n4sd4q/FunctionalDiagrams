
(* ========================================================================= *)
(*  22. Diagrams as Einstein sums                                            *)
(*                                                                           *)
(*  A diagram evaluated on a grid is a sum, over its internal points, of a   *)
(*  product of arrays, one for each line: DiagramEinsum reads the indices of *)
(*  the arrays from the labels of the lines. It gives data, in the form      *)
(*  {{x, z}, {z, y}} -> {x, y} of Einsum (package Summa), and loads nothing. *)
(* ========================================================================= *)

DiagramEinsum::externals = "`1` is not a list of external labels, all different: use {x, y, ...}, or {} for a vacuum diagram.";
DiagramEinsum::label = "The label `1` of `2` is neither external nor integrated: add it to the external labels, or integrate over it with IntegralOver.";
DiagramEinsum::absent = "The external label `1` is in no line of the term `2`.";
DiagramEinsum::free = "The integration variable `1` is in no line of the term `2`: its integral is a volume, not a contraction.";
DiagramEinsum::grassmann = "The term `1` contains Grassmann-odd factors, `2`: only diagrams with the sources set to zero (SetSourcesToZero) are Einstein sums.";
DiagramEinsum::factor = "The factor `1` is neither a line, that is a function of labels or a positive integer power of it, nor a constant.";

(* the terms as they are written, once the products are expanded and the delta functions of integrated labels are gone. They
   are not brought to the canonical form, which takes most of the time of a long sum: a result of the package has it
   already, and the value of a sum does not depend on it. The first term that is not an Einstein sum stops the reading,
   since a sum without one of its terms would be a wrong number *)
DiagramEinsum[e_, externals_List] /; ! hasDuplicatesQ[externals] :=
  Catch[einsumTerm[namedDummies[#], externals] & /@ rawTermsOf[e], einsumFailure];
DiagramEinsum[_, externals_] := (Message[DiagramEinsum::externals, externals]; $Failed);

(* the working names of the integration variables replaced by z1, z2, ... in the order of the integral: those of a result
   of the package come back *)
namedDummies[t : diagramTerm[_, _, {}]] := t;
namedDummies[diagramTerm[c_, o_, d_]] := With[{names = Table[DummyVariable[1, k], {k, Length[d]}]},
   With[{rules = Dispatch[Thread[d -> names]]}, diagramTerm[c /. rules, o /. rules, names]]];

SetAttributes[einsumFail, HoldFirst];
einsumFail[message_, arguments__] := (Message[message, arguments]; Throw[$Failed, einsumFailure]);

einsumTerm[t : diagramTerm[c_, o_, d_], externals_List] := Module[{labels = Join[externals, d], factors, lineQ, lines, used, missing},
   If[o =!= {}, einsumFail[DiagramEinsum::grassmann, userForm[termToExpression[t]], o]];
   factors = expandIntegerPowers[factorList[c]];
   lineQ = einsumLineQ[#, labels] & /@ factors;
   lines = Pick[factors, lineQ];
   used = Union @@ (List @@@ lines);
   missing = Select[labels, ! MemberQ[used, #] &];
   If[missing =!= {}, With[{l = First[missing]},
     If[MemberQ[externals, l], einsumFail[DiagramEinsum::absent, l, userForm[termToExpression[t]]],
      einsumFail[DiagramEinsum::free, l, userForm[termToExpression[t]]]]]];
   <|"Weight" -> Times @@ Pick[factors, lineQ, False], "Rule" -> (List @@@ lines) -> externals, "Lines" -> Head /@ lines, "Internal" -> d|>];

(* True for a line, False for a constant, which goes in the weight. Any function that is not built in is taken for a line,
   also when none of its arguments is a label of the diagram: a mistyped or forgotten label gives a message, and is not
   hidden in the weight *)
einsumLineQ[f_, labels_List] := Which[
   MemberQ[labels, f], einsumFail[DiagramEinsum::factor, f],
   AtomQ[f], False,
   lineShapeQ[f, labels], With[{unknown = Select[List @@ f, ! MemberQ[labels, #] &]}, Which[
      unknown === {}, True,
      AtomQ[First[unknown]], einsumFail[DiagramEinsum::label, First[unknown], userForm[f]],
      True, einsumFail[DiagramEinsum::factor, userForm[f]]]],
   FreeQ[f, Alternatives @@ labels] && FreeQ[f, h_[__] /; ! builtinHeadQ[h]], False,
   True, einsumFail[DiagramEinsum::factor, userForm[f]]];
lineShapeQ[f_, labels_List] := Length[f] > 0 && (! builtinHeadQ[Head[f]] || SubsetQ[labels, List @@ f]) && ! MemberQ[$compositeHeads, Head[f]];
builtinHeadQ[h_Symbol] := Context[h] === "System`";
builtinHeadQ[_] := False;
