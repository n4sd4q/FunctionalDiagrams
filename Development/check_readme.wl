(* ::Package:: *)

(* Checks that the code of README.md gives what is shown after it. The code blocks of the opening and of the section "A first example" are one session: they are run in order in this kernel, with the package of this repository. After a block there is
   - a picture, Documentation/readme_N.svg, the panel N of Development/readme_gallery.tex, which draws it from the figures of
     the showcase (Showcase/figures/NAME.terms, written by Showcase/make_figures.wl): one sum per DiagramPlot of the block
     (\ordersum), one row per order (\orderrow{order}{\fig{NAME}}). For every DiagramPlot the check takes the same call with
     DiagramToTikZ, at the size of the showcase's pictures (pictureOptions of make_figures.wl), splits its terms by order as
     make_figures.wl does, and compares them with the rows of the panel: the same orders, and in each the same weights and
     the same TikZ code, in the same order;
   - or a picture of a formula (\formula{NAME} in the panel): the block ends with the LaTeX of Showcase/figures/formula_NAME.tex,
     which this script writes when the environment has README_WRITE=1;
   - or a text, the InputForm of its last expression.

     wolfram -script Development/check_readme.wl

   Run it after changing the code of the README, its panels, or the package (with the figures of the showcase computed again). It
   needs Mathematica; the pictures are drawn by Development/make_readme_figure.sh. *)

Begin["CheckReadme`"];

$root = ParentDirectory[DirectoryName[$InputFileName]];
Get[FileNameJoin[{$root, "FunctionalDiagrams.wl"}]];
failures = 0;
fail[msg__] := (failures++; Print["FAIL ", msg]);

(* ---------------------------------------------------------------- the README *)
(* the code blocks of the opening and of the section "A first example", each with what the README shows before the next one: the
   number N of a picture readme_N.svg, a text *)
readme = ReadString[FileNameJoin[{$root, "README.md"}]];
opening = First[StringSplit[readme, "\n## "]];
example = First[StringCases[readme, "\n## A first example\n" ~~ s : Shortest[___] ~~ "\n## " :> s, 1]];
blocks = Join @@ Table[
   StringCases[part, "```mathematica\n" ~~ code : Shortest[___] ~~ "\n```" ~~ after : Shortest[___] ~~
      (("\n```mathematica\n") | EndOfString) :> <|"Code" -> code,
       "Picture" -> First[StringCases[after, "Documentation/readme_" ~~ n : DigitCharacter .. ~~ ".svg" :> ToExpression[n], 1], None],
       "Text" -> First[StringCases[after, "```text\n" ~~ t : Shortest[___] ~~ "\n```" :> t, 1], None]|>, Overlaps -> True],
   {part, {opening, example}}];

(* the statements of a block, as in a notebook: a line that completes an expression ends a statement *)
withoutComments[s_String] := StringReplace[s, "(*" ~~ Shortest[___] ~~ "*)" -> ""];
statements[code_String] := Module[{buffer = "", out = {}},
   Do[buffer = If[buffer === "", line, buffer <> "\n" <> line];
    If[StringTrim[withoutComments[buffer]] === "", If[StringFreeQ[buffer, "(*"] || SyntaxQ[buffer], buffer = ""],
     If[SyntaxQ[buffer], AppendTo[out, buffer]; buffer = ""]],
    {line, StringSplit[code, "\n", All]}];
   If[StringTrim[buffer] =!= "", AppendTo[out, buffer]];
   out];

(* ---------------------------------------------------------------- the panels *)
(* the panels of the README (readme_gallery.tex without the panel of the social preview), each a list of sums, each sum a
   list of bands {order, figure}: the order as {coupling, power}, "V^2" -> {"V", 2}, "\\lambda" -> {"lambda", 1}; a figure
   NAME_alone is NAME without the sign before its first term (Showcase/assemble.py) *)
gallery = ReadString[FileNameJoin[{$root, "Development", "readme_gallery.tex"}]];
readmePart = First[StringCases[gallery, "\\ifdefined\\socialpreviewpanel" ~~ Shortest[___] ~~ "\n\\else\n" ~~ rest___ :> rest, 1]];
orderOf[label_String] := Module[{base, power},
   {base, power} = First[StringCases[StringTrim[label],
      {b : Except["^"] .. ~~ "^{" ~~ p : DigitCharacter .. ~~ "}" :> {b, p}, b : Except["^"] .. ~~ "^" ~~ p : DigitCharacter :> {b, p},
       b : Except["^"] .. :> {b, "1"}}, 1]];
   {StringDelete[base, "\\"], ToExpression[power]}];
panelTexts = StringCases[readmePart, "\\begin{panel}" ~~ body : Shortest[___] ~~ "\\end{panel}" :> body];
panels = Table[
   Table[{orderOf[#1], StringDelete[#2, "_alone" ~~ EndOfString]} & @@@ StringCases[sum, "\\orderrow{" ~~ order : Except["}"] .. ~~ "}{\\fig{" ~~ name : Except["}"] .. ~~ "}}" :> {order, name}],
    {sum, Rest[StringSplit[panel, "\\ordersum"]]}],
   {panel, panelTexts}];
(* the name of the formula of a panel that is one formula *)
formulaOf[n_] := First[StringCases[StringTrim[panelTexts[[n]]], StartOfString ~~ "$\\displaystyle\\formula{" ~~ name : Except["}"] .. ~~ "}$" ~~ EndOfString :> name], None];

(* ---------------------------------------------------------------- the figures of the showcase *)
figures = FileNameJoin[{$root, "Showcase", "figures"}];
figureBlocks[name_String] := With[{file = FileNameJoin[{figures, name <> ".terms"}]},
   If[FileExistsQ[file], StringTrim /@ StringSplit[ReadString[file], "%%TERM%%"], Missing[name]]];
(* the size of the pictures of the showcase, read from make_figures.wl *)
pictureOptions = ToExpression[First[StringCases[ReadString[FileNameJoin[{$root, "Showcase", "make_figures.wl"}]],
     "\npictureOptions = " ~~ o : Shortest[___] ~~ ";\n" :> o, 1]]];
(* the terms of an expression drawn by DiagramToTikZ, with their orders in a coupling, as make_figures.wl splits them *)
integrationCount[t_] := Total[Cases[{t}, FunctionalDiagrams`IntegralOver[_, vars_List] :> Length[vars], Infinity]];
orderOfTerm[t_, v_] := SelectFirst[Range[0, 12], FunctionalDiagrams`OrderPart[t, v, #] =!= 0 &];

(* ---------------------------------------------------------------- running the blocks *)
evaluate[statement_String] := Block[{$Context = "Global`"}, ToExpression[statement, InputForm]];
(* the arguments of a statement DiagramPlot[e, ext, opts], evaluated, or None *)
plotArguments[statement_String] := Module[{held = Block[{$Context = "Global`"}, ToExpression[statement, InputForm, HoldComplete]]},
   If[MatchQ[held, HoldComplete[FunctionalDiagrams`DiagramPlot[__]]],
    Block[{$Context = "Global`"}, ReleaseHold[held /. HoldComplete[FunctionalDiagrams`DiagramPlot[args__]] :> HoldComplete[{args}]]],
    None]];

compare[where_String, args_List, sum_List] := Module[{e = args[[1]], ext = If[Length[args] > 1 && ListQ[args[[2]]], args[[2]], {}],
    opts = Cases[Rest[args], _Rule], terms, parts, coupling, orders, shown, drawn},
   coupling = Symbol["Global`" <> sum[[1, 1, 1]]];
   terms = FunctionalDiagrams`DiagramTerms[e];
   parts = FunctionalDiagrams`DiagramToTikZ[e, ext, Sequence @@ opts, "Output" -> "List", Sequence @@ pictureOptions];
   If[Length[parts] =!= Length[terms], fail[where, ": DiagramToTikZ draws ", Length[parts], " terms of ", Length[terms]]; Return[]];
   orders = orderOfTerm[#, coupling] & /@ terms[[Ordering[integrationCount /@ terms]]];
   shown = sum[[All, 1, 2]];
   If[Complement[Union[orders], shown] =!= {},
    fail[where, ": the orders ", Complement[Union[orders], shown], " of ", coupling, " are not in the panel"]];
   Do[With[{m = band[[1, 2]], name = band[[2]]},
     drawn = StringTrim[#[[1]] <> "\n%%PICTURE%%\n" <> #[[2]]] & /@ Pick[parts, orders, m];
     Which[
      MissingQ[figureBlocks[name]], fail[where, ": Showcase/figures/", name, ".terms is missing"],
      drawn === figureBlocks[name], Print["  ", coupling, "^", m, ": ", Length[drawn], If[Length[drawn] == 1, " diagram", " diagrams"], ", as ", name],
      Length[drawn] =!= Length[figureBlocks[name]],
      fail[where, ": order ", m, " of ", coupling, " has ", Length[drawn], " diagrams, ", name, " ", Length[figureBlocks[name]]],
      Sort[drawn] === Sort[figureBlocks[name]], fail[where, ": order ", m, " of ", coupling, ": the diagrams of ", name, " in another order"],
      True, fail[where, ": order ", m, " of ", coupling, ": the weights or the pictures differ from ", name]]],
    {band, sum}]];

(* the formula of a panel against the LaTeX that the block gives *)
compareFormula[where_String, name_String, tex_] := Module[{file = FileNameJoin[{figures, "formula_" <> name <> ".tex"}]},
   If[Environment["README_WRITE"] === "1" && StringQ[tex], Export[file, tex, "Text"]];
   Which[! FileExistsQ[file], fail[where, ": Showcase/figures/formula_", name, ".tex is missing (README_WRITE=1 writes it)"],
    StringTrim[ReadString[file]] === tex, Print[where, ": the formula of ", name],
    True, fail[where, ": the block gives\n", tex, "\nnot the formula of ", name]]];

Module[{plots, n, where, last},
 If[blocks === {}, fail["README.md: no code block in the opening and in the section A first example"]];
 Do[
  n = block["Picture"]; plots = {}; last = Null;
  Do[With[{a = plotArguments[s]}, If[a === None, last = evaluate[s], AppendTo[plots, a]]], {s, statements[block["Code"]]}];
  where = "README block " <> ToString[k];
  Which[
   plots === {} && n === None && block["Text"] === None, Null,
   plots === {} && n =!= None && n <= Length[panels] && formulaOf[n] =!= None, compareFormula[where, formulaOf[n], last],
   plots === {} && block["Text"] =!= None,
   If[ToString[last, InputForm] === block["Text"], Print[where, ": ", block["Text"]],
    fail[where, ": the block gives ", ToString[last, InputForm], ", not ", block["Text"]]],
   n === None || n > Length[panels], fail[where, ": no panel of readme_gallery.tex follows it"],
   Length[plots] =!= Length[panels[[n]]],
   fail[where, ": ", Length[plots], " DiagramPlot, but panel ", n, " (readme_", n, ".svg) has ", Length[panels[[n]]], " sums"],
   True,
   Print[where, " (readme_", n, ".svg):"];
   MapIndexed[compare[where <> ", DiagramPlot " <> ToString[First[#2]], #1, panels[[n, First[#2]]]] &, plots]],
  {k, Length[blocks]}, {block, {blocks[[k]]}}]];

Print[If[failures === 0, "README: the code gives what is shown after it", "README: " <> ToString[failures] <> " failures"]];
End[];
Exit[If[CheckReadme`failures === 0, 0, 1]];
