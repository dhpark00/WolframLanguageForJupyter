(************************************************
				ShorteningUtilities.wl
*************************************************
Description:
	Utilities for shortening results that are too
		long to be read, like the notebook
		interface of Mathematica does; only what
		is displayed is shortened, and never the
		values of % and Out[]
Symbols defined:
	$OutputLineLimit,
	FullOutput,
	shortenBoxes,
	resultToBoxes,
	shortenText,
	longSumOrListQ,
	outputTooLongQ,
	shorteningNote
*************************************************)

(************************************
	symbols for use by the user, and
		by the rest of
		WolframLanguageForJupyter
*************************************)

(* $OutputLineLimit, open to the user, is the approximate number of lines above which an output is shortened;
	use Infinity to never shorten any output *)
(* FullOutput, open to the user, is a wrapper for asking that a result be displayed in full *)
{$OutputLineLimit, FullOutput, shortenBoxes, resultToBoxes, shortenText, longSumOrListQ, outputTooLongQ, shorteningNote};

(************************************
	private symbols
*************************************)

(* begin the private context for WolframLanguageForJupyter *)
(* NOTE: this has to be done outside of the Get[] guard, as the guard is parsed as a single expression *)
Begin["`Private`"];

(************************************
	Get[] guard
*************************************)

If[
	!TrueQ[WolframLanguageForJupyter`Private`$GotShorteningUtilities],
	
	WolframLanguageForJupyter`Private`$GotShorteningUtilities = True;

(************************************
	settings
*************************************)

	(* the default number of lines above which an output is shortened *)
	$defaultLineLimit = 50;

	(* the approximate number of lines that are left of an output that is shortened *)
	$shortenedLines = 10;

	(* the approximate number of characters in a line *)
	$charactersPerLine = 90;

	(* the number of characters that parts of a sum or a list are not shortened below, as long as
		dropping other parts is enough *)
	$partSize = 200;

	(* the number of characters below which a part is replaced as a whole *)
	$minimumSize = 12;

	(* the number of characters that a line counts as at least, however short it is *)
	$minimumLineSize = 45;

	(* the number of terms or elements that a very long sum or list is cut to before it is converted to boxes *)
	$convertedParts = 500;

	(* the number of parts of the outermost sum or list that have been omitted before the conversion *)
	$omittedParts = 0;

	$OutputLineLimit = $defaultLineLimit;

	(* the current limit, ignoring any invalid setting *)
	lineLimit[] :=
		If[
			$OutputLineLimit === Infinity || TrueQ[$OutputLineLimit > 0],
			$OutputLineLimit,
			$defaultLineLimit
		];

	(* the number of characters to leave of an output that is shortened *)
	shortenedSize[] := Ceiling[$charactersPerLine * Min[$shortenedLines, lineLimit[]]];

	(* is an output with a given number of characters too long? *)
	outputTooLongQ[size_] := size > $charactersPerLine * lineLimit[];

	(* the note to display with a shortened result, given the number of its output line *)
	shorteningNote[line_Integer] := StringJoin["Output shortened. Use FullOutput[Out[", ToString[line], "]] to display all of it."];
	shorteningNote[_] := "Output shortened.";

(************************************
	size of boxes
*************************************)

	(* the boxes that only change how their first argument is displayed *)
	wrapperBoxes = InterpretationBox | TagBox | StyleBox | FormBox | FrameBox | PanelBox | PaneBox | ItemBox | TooltipBox | AdjustmentBox;

	(* the boxes that display all of their arguments, except for options *)
	compositeBoxes =
		FractionBox | SqrtBox | RadicalBox | SuperscriptBox | SubscriptBox | SubsuperscriptBox |
			OverscriptBox | UnderscriptBox | UnderoverscriptBox;

	optionQ[_Rule | _RuleDelayed] := True;
	optionQ[_] := False;

	(* the approximate number of characters that boxes are displayed with *)
	boxSize[box_String] := StringLength[box];
	boxSize[RowBox[boxes_List]] := Total[boxSize /@ boxes];
	(* an object that is displayed as a panel with an icon ends up as a single line *)
	boxSize[InterpretationBox[RowBox[{TagBox[_, "SummaryHead", ___], ___}], ___]] := $minimumSize;
	boxSize[wrapperBoxes[box_, ___]] := boxSize[box];
	boxSize[GridBox[rows : {___List}, ___]] := Max[Total[boxSize /@ Catenate[rows]], $minimumLineSize * Length[rows]];
	boxSize[TemplateBox[boxes_List, ___]] := Total[boxSize /@ boxes];
	boxSize[compositeBoxes[boxes___]] := Total[boxSize /@ DeleteCases[{boxes}, _?optionQ]];
	boxSize[_] := 1;

(************************************
	helper utilities for shortening
		boxes
*************************************)

	(* the boxes for a number of omitted parts, as Short and Skeleton display it *)
	skeletonBox[n_] := RowBox[{"\[LeftSkeleton]", ToString[n], "\[RightSkeleton]"}];

	(* the size that parts can have at most, so that all of them fit into a total size *)
	partLimit[sizes_, total_] :=
		Module[
			{left = total, sorted = Sort[sizes], count = Length[sizes], limit = total},
			Do[
				If[
					sorted[[i]] * (count - i + 1) > left,
					limit = Quotient[Max[left, 0], count - i + 1];
					Break[];
				];
				left -= sorted[[i]];,
				{i, count}
			];
			limit
		];

	(* shorten each of a list of boxes, such that all of them fit into a total size *)
	shortenParts[boxes_List, size_] :=
		With[
			{limit = partLimit[boxSize /@ boxes, size]},
			(shortenBox[#1, limit] &) /@ boxes
		];

	(* split the boxes of a row into the terms of a sum, or the elements of a list,
		each of which includes the operator before it *)
	splitRow[boxes_] :=
		Which[
			Count[boxes, "+" | "-"] > 1,
				Split[boxes, !MatchQ[#2, "+" | "-"] &],
			Count[boxes, ","] > 1,
				Split[boxes, (#2 =!= ",") &],
			True,
				{boxes}
		];

	(* shorten the boxes of a row, by omitting parts in the middle, and then shortening what is left *)
	shortenRow[boxes_, size_] :=
		Module[
			{
				(* the terms or elements of the row *)
				parts,
				(* the size that each of them needs at least *)
				sizes,
				(* the number of parts to keep before the omitted ones *)
				count,
				(* the size that each of the remaining parts can have at most *)
				limit,
				(* the number of parts that have already been omitted *)
				omitted
			},
			parts = splitRow[boxes];
			If[
				Length[parts] == 1,
				Return[
					If[
						Length[boxes] > Max[3, size / 2],
						(* a row of very many parts, such as a product *)
						With[
							{kept = Max[1, Quotient[Floor[size], 4]]},
							Join[
								shortenParts[boxes[[;; kept]], size / 2],
								{skeletonBox[Length[boxes] - 2 * kept]},
								shortenParts[boxes[[-kept ;;]], size / 2]
							]
						],
						shortenParts[boxes, size]
					],
					Module
				];
			];
			omitted = $omittedParts;
			$omittedParts = 0;
			sizes = Min[#1, $partSize, size / 3] & /@ ((Total[boxSize /@ #1] &) /@ parts);
			count =
				Max[
					1,
					LengthWhile[Accumulate[Most[sizes]], (#1 <= size - Last[sizes] - $minimumSize) &]
				];
			If[
				count < Length[parts] - 1,
				parts =
					Join[
						parts[[;; count]],
						{{If[MatchQ[First[Last[parts]], ","], ",", "+"], skeletonBox[Length[parts] - count - 1 + omitted]}},
						{Last[parts]}
					];
			];
			sizes = (Total[boxSize /@ #1] &) /@ parts;
			limit = partLimit[sizes, size];
			Catenate[
				MapThread[
					If[#2 <= limit, #1, shortenParts[#1, limit]] &,
					{parts, sizes}
				]
			]
		];

	(* omit the elements in the middle of a list, putting a replacement in their place *)
	omitMiddle[list_, count_, replacement_] :=
		If[
			Length[list] <= count,
			list,
			Join[list[[;; count - 2]], {replacement}, {Last[list]}]
		];

(************************************
	shortening of boxes
*************************************)

	(* shorten a box expression to approximately a given size *)
	shortenBox[box_, size_] /; boxSize[box] <= size := box;

	(* keep indices as they are *)
	shortenBox[(head : SubscriptBox | SubsuperscriptBox)[base_, scripts__], size_] /; boxSize[RowBox[{scripts}]] <= Max[size, 60] :=
		With[
			{shortened = shortenBox[base, Max[size - boxSize[RowBox[{scripts}]], $minimumSize]]},
			head[shortened, scripts]
		];
	shortenBox[TemplateBox[{base_, sub_}, "Subscript", ___], size_] := shortenBox[SubscriptBox[base, sub], size];
	shortenBox[TemplateBox[{base_, sub_, sup_}, "Subsuperscript", ___], size_] := shortenBox[SubsuperscriptBox[base, sub, sup], size];

	shortenBox[_, size_] /; size < $minimumSize := skeletonBox[1];

	shortenBox[box_String, size_] :=
		Module[
			{quote, contents, kept},
			(* boxes embedded in a string cannot be cut *)
			If[
				StringContainsQ[box, "\!" | "\*" | FromCharacterCode[63425]],
				Return[box, Module];
			];
			quote = If[StringLength[box] > 1 && StringStartsQ[box, "\""] && StringEndsQ[box, "\""], "\"", ""];
			contents =
				If[
					quote === "",
					(* drop the precision mark of a number *)
					StringDelete[box, RegularExpression["`+[\\d.]*$"]],
					StringTake[box, {2, -2}]
				];
			kept = Max[1, Quotient[Floor[size] - 8, 2]];
			If[
				StringLength[contents] <= 2 * kept,
				Return[StringJoin[quote, contents, quote], Module];
			];
			RowBox[
				{
					(* do not cut an escape sequence in half *)
					StringJoin[quote, StringDelete[StringTake[contents, kept], RegularExpression["\\\\+$"]], quote],
					skeletonBox[StringLength[contents] - 2 * kept],
					StringJoin[quote, StringTake[contents, -kept], quote]
				}
			]
		];

	shortenBox[RowBox[boxes_List], size_] := RowBox[shortenRow[boxes, size]];
	shortenBox[TemplateBox[boxes_List, "RowDefault", ___], size_] := RowBox[shortenRow[boxes, size]];
	shortenBox[TemplateBox[{_, separator_, boxes___}, "RowWithSeparators", ___], size_] :=
		RowBox[shortenRow[Riffle[{boxes}, separator], size]];

	(* the interpretation is of no use for displaying the contents *)
	shortenBox[InterpretationBox[contents_, ___], size_] := shortenBox[contents, size];
	shortenBox[(head : wrapperBoxes)[contents_, rest___], size_] := head[shortenBox[contents, size], rest];

	shortenBox[GridBox[rows : {__List}, options___], size_] :=
		Module[
			{columnCount, rowCount, shortened, limit},
			columnCount = Min[Max[Length /@ rows], 10];
			rowCount = Max[3, Min[Quotient[Floor[size / $minimumSize], Max[columnCount, 1]], Quotient[Floor[size], $minimumLineSize]]];
			shortened = (omitMiddle[#1, 10, "\[CenterEllipsis]"] &) /@ rows;
			shortened = omitMiddle[shortened, rowCount, ConstantArray["\[CenterEllipsis]", columnCount]];
			limit = partLimit[boxSize /@ Catenate[shortened], size];
			GridBox[Map[shortenBox[#1, limit] &, shortened, {2}], options]
		];

	shortenBox[TemplateBox[boxes_List, rest___], size_] := TemplateBox[shortenParts[boxes, size], rest];
	shortenBox[(head : compositeBoxes)[boxes___], size_] :=
		head @@ Join[shortenParts[DeleteCases[{boxes}, _?optionQ], size], Cases[{boxes}, _?optionQ]];

	shortenBox[box_, _] := box;

(************************************
	main utilities
*************************************)

	(* shorten a box expression, if it is too long,
		returning the box expression to display and whether it has been shortened *)
	shortenBoxes[boxes_] :=
		If[
			lineLimit[] =!= Infinity && outputTooLongQ[boxSize[boxes]],
			{shortenBox[boxes, shortenedSize[]], True},
			{boxes, False}
		];

	(* is an expression a sum or a list with so many parts that it is too long in any case? *)
	longSumOrListQ[expr_] :=
		lineLimit[] =!= Infinity &&
			MatchQ[Head[Unevaluated[expr]], Plus | List] &&
			Length[Unevaluated[expr]] > $convertedParts &&
			outputTooLongQ[3 * Length[Unevaluated[expr]]];

	(* convert a result to boxes, and shorten them if they are too long,
		returning the boxes to display, whether they have been shortened, and the boxes before shortening them *)
	(* NOTE: the conversion of, e.g., thousands of indexed tensors is slow, so omit most of them before it *)
	resultToBoxes[result_?longSumOrListQ, form_] :=
		With[
			{boxes = ToBoxes[result[[Append[Range[$convertedParts], -1]]], form]},
			Block[
				{$omittedParts = Length[result] - $convertedParts - 1},
				{shortenBox[boxes, Min[shortenedSize[], boxSize[boxes] - 1]], True, boxes}
			]
		];
	resultToBoxes[result_, form_] :=
		With[
			{boxes = ToBoxes[result, form]},
			Append[shortenBoxes[boxes], boxes]
		];

	(* shorten a string, if it is too long, by omitting lines or characters in the middle *)
	shortenText[text_String] :=
		Module[
			{lines, ending, kept},
			lines = StringSplit[text, "\n"];
			If[
				lineLimit[] === Infinity ||
					!outputTooLongQ[
						Max[
							(* blanks are only used for alignment *)
							StringLength[StringDelete[text, WhitespaceCharacter]],
							(* a line of a formula takes several lines of text *)
							($minimumLineSize / 2) * Count[lines, _?(StringTrim[#1] =!= "" &)]
						]
					],
				Return[text, Module];
			];
			ending = If[StringEndsQ[text, "\n"], "\n", ""];
			kept = Ceiling[Min[$shortenedLines, lineLimit[]]];
			If[
				Length[lines] > kept + 3,
				lines = Join[lines[[;; kept]], {StringJoin["<<", ToString[Length[lines] - kept - 2], " lines>>"]}, lines[[-2 ;;]]];
			];
			(* some of the lines can still be very long *)
			lines =
				If[
					StringLength[#1] > shortenedSize[],
					With[
						{half = Quotient[shortenedSize[], 2]},
						StringJoin[StringTake[#1, half], "<<", ToString[StringLength[#1] - 2 * half], ">>", StringTake[#1, -half]]
					],
					#1
				] & /@ lines;
			StringJoin[StringRiffle[lines, "\n"], ending]
		];

(************************************
	Get[] guard
*************************************)

]; (* WolframLanguageForJupyter`Private`$GotShorteningUtilities *)

(* end the private context for WolframLanguageForJupyter *)
End[]; (* `Private` *)
