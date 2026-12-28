(************************************************
				LaTeXUtilities.wl
*************************************************
Description:
	Utilities for converting the StandardForm
		boxes of expressions into LaTeX, so that
		typeset results (e.g., indexed tensors
		formatted through MakeBoxes) are displayed
		as formulas in Jupyter notebooks
Symbols defined:
	boxesToLaTeX,
	resultToLaTeX,
	printToLaTeX
*************************************************)

(************************************
	load required
		WolframLanguageForJupyter
		files
*************************************)

(* NOTE: these are loaded before the rest of this file is parsed, so that the symbols they define are found
	from within the private context below *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Initialization.wl"}]]; (* $outputSetToTeXForm,
																				$outputSetToTraditionalForm *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "OutputHandlingUtilities.wl"}]]; (* textQ, textFormQ, containsPUAQ *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "ShorteningUtilities.wl"}]]; (* $OutputLineLimit, FullOutput, shortenBoxes, resultToBoxes, shorteningNote *)

(************************************
	symbols for use by the rest of
		WolframLanguageForJupyter
*************************************)

{boxesToLaTeX, resultToLaTeX, printToLaTeX};

(************************************
	private symbols
*************************************)

(* begin the private context for WolframLanguageForJupyter *)
(* NOTE: this has to be done outside of the Get[] guard, as the guard is parsed as a single expression;
	otherwise, the (short) names used below would be visible to the user, and shadow the user's symbols *)
Begin["`Private`"];

(************************************
	Get[] guard
*************************************)

If[
	!TrueQ[WolframLanguageForJupyter`Private`$GotLaTeXUtilities],
	
	WolframLanguageForJupyter`Private`$GotLaTeXUtilities = True;

(************************************
	settings
*************************************)

	(* the approximate width, in characters, above which a sum is broken into several lines *)
	$latexLineWidth = 90;

	(* the time, in seconds, after which a conversion is given up *)
	$latexTimeLimit = 10;

	(* the space between factors *)
	(* NOTE: KaTeX, which VS Code uses, implements \, as a macro, and stops after 1000 macro expansions *)
	$thinSpace = "\\mskip3mu";

	(* are we converting the contents of a subscript or a superscript? *)
	$inScript = False;

(************************************
	conversion of characters
*************************************)

	(* characters that need a LaTeX command *)
	(* NOTE: commands that MathJax implements as macros (e.g., \implies) are avoided,
		since MathJax refuses to expand them in long formulas *)
	latexCharacters =
		Association[
			"\[Alpha]" -> "\\alpha", "\[Beta]" -> "\\beta", "\[Gamma]" -> "\\gamma", "\[Delta]" -> "\\delta",
			"\[Epsilon]" -> "\\epsilon", "\[CurlyEpsilon]" -> "\\varepsilon", "\[Zeta]" -> "\\zeta",
			"\[Eta]" -> "\\eta", "\[Theta]" -> "\\theta", "\[CurlyTheta]" -> "\\vartheta", "\[Iota]" -> "\\iota",
			"\[Kappa]" -> "\\kappa", "\[Lambda]" -> "\\lambda", "\[Mu]" -> "\\mu", "\[Nu]" -> "\\nu",
			"\[Xi]" -> "\\xi", "\[Omicron]" -> "o", "\[Pi]" -> "\\pi", "\[CurlyPi]" -> "\\varpi",
			"\[Rho]" -> "\\rho", "\[CurlyRho]" -> "\\varrho", "\[Sigma]" -> "\\sigma", "\[FinalSigma]" -> "\\varsigma",
			"\[Tau]" -> "\\tau", "\[Upsilon]" -> "\\upsilon", "\[Phi]" -> "\\phi", "\[CurlyPhi]" -> "\\varphi",
			"\[Chi]" -> "\\chi", "\[Psi]" -> "\\psi", "\[Omega]" -> "\\omega",
			"\[CapitalGamma]" -> "\\Gamma", "\[CapitalDelta]" -> "\\Delta", "\[CapitalTheta]" -> "\\Theta",
			"\[CapitalLambda]" -> "\\Lambda", "\[CapitalXi]" -> "\\Xi", "\[CapitalPi]" -> "\\Pi",
			"\[CapitalSigma]" -> "\\Sigma", "\[CapitalUpsilon]" -> "\\Upsilon", "\[CapitalPhi]" -> "\\Phi",
			"\[CapitalPsi]" -> "\\Psi", "\[CapitalOmega]" -> "\\Omega",
			"\[PartialD]" -> "\\partial", "\[Del]" -> "\\nabla", "\[Square]" -> "\\square",
			"\[ScriptCapitalL]" -> "\\mathcal{L}", "\[ScriptCapitalD]" -> "\\mathcal{D}",
			"\[ScriptCapitalR]" -> "\\mathcal{R}", "\[HBar]" -> "\\hbar", "\[ScriptL]" -> "\\ell",
			"\[ImaginaryI]" -> "i", "\[ImaginaryJ]" -> "j", "\[ExponentialE]" -> "e", "\[DifferentialD]" -> "d",
			"\[CapitalDifferentialD]" -> "D", "\[Infinity]" -> "\\infty", "\[Degree]" -> "{}^{\\circ}",
			"\[Wedge]" -> "\\wedge", "\[Vee]" -> "\\vee",
			"\[Not]" -> "\\neg", "\[CenterDot]" -> "\\cdot", "\[Times]" -> "\\times", "\[Cross]" -> "\\times",
			"\[CircleTimes]" -> "\\otimes", "\[CirclePlus]" -> "\\oplus", "\[FilledCircle]" -> "\\bullet",
			"\[Star]" -> "\\star", "\[PlusMinus]" -> "\\pm", "\[MinusPlus]" -> "\\mp",
			"\[Integral]" -> "\\int", "\[Sum]" -> "\\sum", "\[Product]" -> "\\prod", "\[Prime]" -> "\\prime",
			"\[Dagger]" -> "\\dagger", "\[Conjugate]" -> "*", "\[Transpose]" -> "\\mathsf{T}",
			"\[Equal]" -> "=", "\[LongEqual]" -> "=", "\[NotEqual]" -> "\\neq", "\[LessEqual]" -> "\\leq",
			"\[GreaterEqual]" -> "\\geq", "\[TildeTilde]" -> "\\approx", "\[Congruent]" -> "\\equiv",
			"\[Proportional]" -> "\\propto", "\[Element]" -> "\\in", "\[NotElement]" -> "\\notin",
			"\[Rule]" -> "\\rightarrow", "\[RuleDelayed]" -> ":\\rightarrow", "\[RightArrow]" -> "\\rightarrow",
			"\[LeftArrow]" -> "\\leftarrow", "\[LeftRightArrow]" -> "\\leftrightarrow",
			"\[Implies]" -> "\\Rightarrow", "\[Function]" -> "\\mapsto",
			"\[Ellipsis]" -> "\\ldots", "\[CenterEllipsis]" -> "\\cdots",
			"\[LeftAssociation]" -> "\\langle|", "\[RightAssociation]" -> "|\\rangle",
			"\[LeftAngleBracket]" -> "\\langle", "\[RightAngleBracket]" -> "\\rangle",
			"\[LeftDoubleBracket]" -> "[[", "\[RightDoubleBracket]" -> "]]",
			"\[LeftBracketingBar]" -> "|", "\[RightBracketingBar]" -> "|",
			"\[InvisibleTimes]" -> $thinSpace, "\[InvisibleSpace]" -> "", "\[InvisibleComma]" -> "",
			"\[InvisibleApplication]" -> "", "\[NoBreak]" -> "", "\[Null]" -> "", "\[AutoSpace]" -> "",
			"\[ThinSpace]" -> $thinSpace, "\[MediumSpace]" -> $thinSpace, "\[VeryThinSpace]" -> "", "\[NonBreakingSpace]" -> "\\ ",
			"\[And]" -> "\\land", "\[Or]" -> "\\lor", "\[Xor]" -> "\\veebar", "\[Equivalent]" -> "\\Leftrightarrow",
			"\[ForAll]" -> "\\forall", "\[Exists]" -> "\\exists", "\[NotExists]" -> "\\nexists",
			"\[Union]" -> "\\cup", "\[Intersection]" -> "\\cap", "\[EmptySet]" -> "\\varnothing",
			"\[Subset]" -> "\\subset", "\[SubsetEqual]" -> "\\subseteq",
			"\[Superset]" -> "\\supset", "\[SupersetEqual]" -> "\\supseteq",
			"\[TensorProduct]" -> "\\otimes", "\[TensorWedge]" -> "\\wedge", "\[SmallCircle]" -> "\\circ",
			"\[Distributed]" -> "\\sim", "\[Conditioned]" -> "|", "\[DirectedEdge]" -> "\\rightarrow",
			"\[UndirectedEdge]" -> "\\leftrightarrow", "\[TwoWayRule]" -> "\\leftrightarrow",
			"\[Limit]" -> "\\lim", "\[MaxLimit]" -> "\\limsup", "\[MinLimit]" -> "\\liminf",
			"\[DifferenceDelta]" -> "\\Delta", "\[ContourIntegral]" -> "\\oint",
			"\[ConjugateTranspose]" -> "\\dagger", "\[HermitianConjugate]" -> "\\dagger",
			"\[LeftDoubleBracketingBar]" -> "\\|", "\[RightDoubleBracketingBar]" -> "\\|",
			"\[LeftFloor]" -> "\\lfloor", "\[RightFloor]" -> "\\rfloor",
			"\[LeftCeiling]" -> "\\lceil", "\[RightCeiling]" -> "\\rceil",
			"\[LeftSkeleton]" -> "\\ll", "\[RightSkeleton]" -> "\\gg", "\[Continuation]" -> "\\ldots",
			"\[Micro]" -> "\\mu", "\[WeierstrassP]" -> "\\wp", "\[Aleph]" -> "\\aleph", "\[Digamma]" -> "\\digamma",
			"\[Piecewise]" -> "\\{", "\[InvisiblePrefixScriptBase]" -> "{}", "\[InvisiblePostfixScriptBase]" -> "{}",
			"\\" -> "\\backslash", "{" -> "\\{", "}" -> "\\}", "$" -> "\\$", "%" -> "\\%", "#" -> "\\#",
			"&" -> "\\&", "_" -> "\\_", "^" -> "\\hat{\\ }", "~" -> "\\sim", " " -> "\\ "
		];

	(* the character with a given Wolfram Language name, or Nothing if there is none *)
	namedCharacter[name_] :=
		Replace[
			Quiet[ToExpression[StringJoin["\"\\[", name, "]\""], InputForm]],
			Except[_String?(StringLength[#1] == 1 &)] -> Nothing
		];

	(* add the letters that Wolfram fonts have in several styles *)
	(* NOTE: letters that are already in the table keep their command *)
	latexCharacters =
		Join[
			Association[
				Flatten[
					Table[
						With[
							{upper = ToUpperCase[letter]},
							{
								namedCharacter["ScriptCapital" <> upper] -> "\\mathcal{" <> upper <> "}",
								namedCharacter["GothicCapital" <> upper] -> "\\mathfrak{" <> upper <> "}",
								namedCharacter["Gothic" <> upper] -> "\\mathfrak{" <> letter <> "}",
								namedCharacter["DoubleStruckCapital" <> upper] -> "\\mathbb{" <> upper <> "}",
								(* the fonts of MathJax and KaTeX lack the lowercase letters of these two styles *)
								namedCharacter["Script" <> upper] -> "\\mathsf{" <> letter <> "}",
								namedCharacter["DoubleStruck" <> upper] -> "\\mathbf{" <> letter <> "}",
								namedCharacter["FormalCapital" <> upper] -> upper,
								namedCharacter["Formal" <> upper] -> letter
							}
						],
						{letter, CharacterRange["a", "z"]}
					]
				]
			],
			latexCharacters
		];

	(* convert a character for use in math mode *)
	characterToLaTeX[char_] :=
		Lookup[
			latexCharacters,
			char,
			Which[
				First[ToCharacterCode[char, "Unicode"]] < 32,
					Throw[$Failed, latexTag],
				(* use the name of a character that only Wolfram fonts have *)
				containsPUAQ[char],
					First[
						StringCases[
							ToString[char, InputForm, CharacterEncoding -> "PrintableASCII"],
							"\\[" ~~ name : LetterCharacter .. ~~ "]" :> StringJoin["\\mathrm{", name, "}"]
						],
						Throw[$Failed, latexTag]
					],
				True,
					char
			]
		];

	(* convert every character of a string for use in math mode *)
	charactersToLaTeX[str_] := StringRiffle[characterToLaTeX /@ Characters[str], " "];

	(* convert a string for use inside of \text and the like *)
	escapeText[str_] :=
		If[
			StringContainsQ[str, "\n" | "\r" | "\t"],
			Throw[$Failed, latexTag],
			StringDelete[
				StringReplace[
					str,
					{
						char : ("{" | "}" | "$") :> StringJoin["\\", char],
						(* the other special characters are only available, in all renderers, in math mode *)
						char : Except[" "] /; KeyExistsQ[latexCharacters, char] || containsPUAQ[char] :>
							StringJoin["}", characterToLaTeX[char], "\\text{"]
					}
				],
				(* ... and drop what is left between two of them *)
				"\\text{}"
			]
		];

(************************************
	conversion of tokens
*************************************)

	(* the contents of a string, as opposed to a symbol or an operator *)
	stringToLaTeX[str_] :=
		Which[
			StringTrim[str] === "",
				StringRepeat["\\ ", StringLength[str]],
			(* a formatted number *)
			StringMatchQ[str, RegularExpression["-?\\d+(\\.\\d*)?"]],
				str,
			(* a sequence of single characters, as in " = " or "\[Alpha] = " *)
			!StringContainsQ[str, RegularExpression["[\\p{L}]{2}"]] && StringContainsQ[str, "=" | "+" | "<" | ">"],
				charactersToLaTeX[StringDelete[str, " "]],
			(* index names, as in Subscript["R", "abcd"], or a single character *)
			$inScript || StringLength[str] == 1,
				charactersToLaTeX[str],
			True,
				StringJoin["\\text{", escapeText[str], "}"]
		];

	(* the operators made of several characters that have a better form than their characters *)
	latexOperators =
		Association[
			"->" -> "\\rightarrow", ":>" -> ":\\rightarrow", "<=" -> "\\leq", ">=" -> "\\geq", "!=" -> "\\neq",
			"*^" -> "\\times 10^", "&&" -> "\\land", "||" -> "\\lor", "<->" -> "\\leftrightarrow"
		];

	(* a number, in the form that StandardForm gives it: digits, precision mark, and exponent *)
	numberPattern = RegularExpression["^(\\d+\\.?\\d*|\\.\\d+)(`+[\\d.]*)?(\\*\\^(-?\\d+))?$"];

	(* boxes embedded in a string, as in "\[CapitalGamma][\!\(\*OverscriptBox[\(x\), \(.\)]\)]" *)
	embeddedBoxesPattern =
		RegularExpression["\\x{F7C1}(\\x{F7C9}(?:[^\\x{F7C9}\\x{F7C0}]|(?1))*\\x{F7C0})"];
	embeddedBoxesToLaTeX[str_] :=
		Replace[
			(* without the leading \!, the contents evaluate to the boxes themselves *)
			ToExpression[str, InputForm, HoldComplete],
			{
				HoldComplete[boxes_] :> boxToLaTeX[boxes],
				_ :> Throw[$Failed, latexTag]
			}
		];

	(* convert a string that contains embedded boxes, one part after the other *)
	mixedStringToLaTeX[token_] :=
		With[
			{quote = If[StringStartsQ[token, "\""], "\"", ""]},
			StringRiffle[
				Replace[
					StringSplit[StringTrim[token, "\""], embeddedBoxesPattern :> embedded["$1"]],
					{
						embedded[str_] :> embeddedBoxesToLaTeX[str],
						"" -> "",
						str_ :> tokenToLaTeX[StringJoin[quote, str, quote]]
					},
					{1}
				],
				" "
			]
		];

	(* convert a token of a box expression *)
	tokenToLaTeX[token_] :=
		Which[
			(* boxes in a string, which can be used for the names of tensors *)
			StringContainsQ[token, embeddedBoxesPattern],
				mixedStringToLaTeX[token],
			(* string *)
			StringLength[token] > 1 && StringStartsQ[token, "\""] && StringEndsQ[token, "\""],
				stringToLaTeX[StringReplace[StringTake[token, {2, -2}], {"\\\"" -> "\"", "\\\\" -> "\\", "\\n" -> "\n", "\\t" -> "\t"}]],
			(* multiplication *)
			token =!= "" && StringTrim[token] === "",
				$thinSpace,
			KeyExistsQ[latexOperators, token],
				latexOperators[token],
			StringMatchQ[token, numberPattern],
				First[
					StringCases[
						token,
						numberPattern :>
							If["$4" === "", "$1", StringJoin["$1", "\\times 10^{", "$4", "}"]]
					]
				],
			(* symbol with a long name *)
			StringLength[token] > 1 && StringMatchQ[token, RegularExpression["[A-Za-z$][A-Za-z0-9$`]*"]],
				StringJoin["\\mathrm{", StringReplace[token, "$" -> "\\$"], "}"],
			True,
				charactersToLaTeX[token]
		];

(************************************
	helper utilities for boxes
*************************************)

	(* does a box only take up space? *)
	blankBoxQ[StyleBox[_, ___, ShowContents -> False, ___]] := True;
	blankBoxQ[box_String] := StringMatchQ[box, RegularExpression["\\s*|\"\\s*\""]];
	blankBoxQ[_] := False;

	(* remove the wrappers of a box that do not affect how it looks *)
	unwrapBox[(InterpretationBox | StyleBox | TagBox | FormBox)[box_, ___]] := unwrapBox[box];
	unwrapBox[box_] := box;

	(* put a LaTeX string in a group, unless it is a single token *)
	groupLaTeX[tex_] :=
		If[
			StringMatchQ[tex, RegularExpression["[A-Za-z0-9]|\\\\[A-Za-z]+"]],
			tex,
			StringJoin["{", tex, "}"]
		];

	(* convert the contents of a subscript or a superscript *)
	scriptToLaTeX[box_] := Block[{$inScript = True}, boxToLaTeX[box]];

	(* the slots of a subscript or a superscript *)
	scriptSlots[TemplateBox[boxes_List, "RowDefault", ___]] := boxes;
	(* spaces are used for alignment in, e.g., Subsuperscript["\[CapitalGamma]", "ab", "  c"] *)
	scriptSlots[box_String] /; StringMatchQ[box, RegularExpression["\"[^\\\\]*\""]] :=
		(StringJoin["\"", #1, "\""] &) /@ Characters[StringTake[box, {2, -2}]];
	scriptSlots[box_] := {box};

	(* does a subscript or a superscript only have blank slots? *)
	blankScriptQ[box_] := AllTrue[scriptSlots[box], blankBoxQ];

	(* join the slots of a script, where a blank slot takes the width of the slot opposite to it *)
	joinSlots[slots_, opposites_] :=
		Module[
			{
				(* the number of slots left after dropping the blank slots at the end *)
				length
			},
			length = LengthWhile[Reverse[slots], blankBoxQ];
			length = Length[slots] - length;
			StringRiffle[
				(* put adjacent blank slots in one \phantom *)
				Replace[
					SplitBy[Transpose[{slots, opposites}][[;; length]], blankBoxQ[First[#1]] &],
					{
						group : {{_?blankBoxQ, _}, ___} :>
							StringJoin["\\phantom{", StringRiffle[scriptToLaTeX /@ group[[All, 2]], " "], "}"],
						group_ :> StringRiffle[scriptToLaTeX /@ group[[All, 1]], " "]
					},
					{1}
				],
				" "
			]
		];

	(* convert a base with both a subscript and a superscript *)
	scriptsToLaTeX[base_, sub_, sup_] :=
		Module[
			{subSlots, supSlots, length, subTeX, supTeX},
			subSlots = scriptSlots[sub];
			supSlots = scriptSlots[sup];
			length = Max[Length[subSlots], Length[supSlots]];
			subSlots = PadRight[subSlots, length, " "];
			supSlots = PadRight[supSlots, length, " "];
			subTeX = joinSlots[subSlots, supSlots];
			supTeX = joinSlots[supSlots, subSlots];
			StringJoin[
				groupLaTeX[boxToLaTeX[base]],
				If[subTeX === "", "", {"_{", subTeX, "}"}],
				If[supTeX === "", "", {"^{", supTeX, "}"}]
			]
		];

	(* the accents that have a LaTeX command: {for a single token, for anything else} *)
	overAccents =
		Association[
			"." -> {"\\dot", "\\dot"}, ".." -> {"\\ddot", "\\ddot"},
			"^" -> {"\\hat", "\\widehat"}, "~" -> {"\\tilde", "\\widetilde"},
			"_" -> {"\\bar", "\\overline"}, "-" -> {"\\bar", "\\overline"}, "\[OverBracket]" -> {"\\bar", "\\overline"},
			"\[RightVector]" -> {"\\vec", "\\overrightarrow"}, "\[RightArrow]" -> {"\\vec", "\\overrightarrow"}
		];

	(* the accent in a box, without any quotes *)
	accentName[box_String] := StringTrim[box, "\""];
	accentName[_] := None;

	(* the colors that have the same name in MathJax, KaTeX, and LaTeX *)
	colorName[RGBColor[r_?NumericQ, g_?NumericQ, b_?NumericQ]] :=
		Lookup[
			Association[
				{1., 0., 0.} -> "red", {1., 0.5, 0.} -> "orange", {1., 0., 1.} -> "magenta",
				{0., 0., 1.} -> "blue", {0., 1., 0.} -> "green"
			],
			Key[N[{r, g, b}]],
			None
		];
	colorName[_] := None;

	(* apply the font weight and the color of a StyleBox to a LaTeX string *)
	applyStyles[tex_, styles_] :=
		Module[
			{color},
			color = SelectFirst[colorName /@ Replace[styles, (FontColor -> value_) :> value, {1}], StringQ, None];
			Fold[
				StringJoin[#2, "{", #1, "}"] &,
				tex,
				{
					If[MemberQ[styles, (FontWeight -> "Bold" | Bold) | Bold | "Bold"], "\\boldsymbol", Nothing],
					If[StringQ[color], StringJoin["\\textcolor{", color, "}"], Nothing]
				}
			]
		];

	(* does a LaTeX string need brackets that grow? *)
	tallQ[tex_] := StringContainsQ[tex, "\\frac" | "\\sqrt" | "\\begin" | "\\int" | "\\sum" | "\\prod"];

	(* convert the boxes of a row, letting the brackets around tall contents grow *)
	rowToLaTeX[boxes_List] :=
		Module[
			{
				(* the converted boxes *)
				texs,
				(* the positions of the brackets that are still open *)
				open = {},
				(* the position of an opening bracket *)
				start
			},
			texs = boxToLaTeX /@ boxes;
			Do[
				Switch[
					boxes[[pos]],
					"(" | "[" | "{",
						AppendTo[open, pos];,
					")" | "]" | "}",
						If[
							open =!= {} && MatchQ[{boxes[[Last[open]]], boxes[[pos]]}, {"(", ")"} | {"[", "]"} | {"{", "}"}],
							start = Last[open];
							open = Most[open];
							If[
								tallQ[StringJoin[texs[[start + 1 ;; pos - 1]]]],
								texs[[start]] = StringJoin["\\left", texs[[start]]];
								texs[[pos]] = StringJoin["\\right", texs[[pos]]];
							];
						];
				],
				{pos, Length[boxes]}
			];
			StringRiffle[DeleteCases[texs, ""], " "]
		];

(************************************
	conversion of boxes
*************************************)

	(* the operators that have their limits below and above them, rather than any other script *)
	limitsPattern =
		"\[Sum]" | "\[Product]" | "\[Integral]" | "\[Limit]" | "\[MaxLimit]" | "\[MinLimit]";

	(* the units of a quantity, which are upright *)
	unitToLaTeX[box_] := StringJoin["\\mathrm{", scriptToLaTeX[box], "}"];

	(* the one-line textual form of an object that is displayed as a panel with an icon (e.g., InterpolatingFunction) *)
	summaryToLaTeX[head_, expr_] :=
		With[
			{str = ToString[Unevaluated[expr], OutputForm, PageWidth -> Infinity]},
			If[
				StringLength[str] <= $latexLineWidth && !StringContainsQ[str, "\n"],
				StringJoin["\\text{", escapeText[str], "}"],
				StringJoin[boxToLaTeX[head], " [ \\ldots ]"]
			]
		];
	SetAttributes[summaryToLaTeX, HoldRest];

	(* the function that the frontend displays a type of TemplateBox with *)
	templateFunction[name_String] :=
		With[
			{
				function =
					If[
						$canUseFrontEnd,
						Quiet[UsingFrontEnd[CurrentValue[{StyleDefinitions, name, "TemplateBoxOptionsDisplayFunction"}]]],
						None
					]
			},
			(* remember the function, as asking the frontend is slow *)
			If[Head[function] === Function, templateFunction[name] = function, None]
		];
	templateFunction[_] := None;

	(* the boxes that a display function gives for the arguments of a TemplateBox *)
	applyTemplate[function_, boxes_] :=
		(
			function /.
				{
					TemplateSlotSequence[n_Integer, separator_] :> RuleCondition[Sequence @@ Riffle[Drop[boxes, n - 1], separator]],
					TemplateSlotSequence[n_Integer] :> RuleCondition[Sequence @@ Drop[boxes, n - 1]]
				}
		) @@ boxes;

	(* convert a box expression, throwing $Failed if it contains anything unknown *)
	boxToLaTeX[box_String] := tokenToLaTeX[box];
	boxToLaTeX[box_Integer] := ToString[box];
	boxToLaTeX[RowBox[boxes_List]] := rowToLaTeX[boxes];

	boxToLaTeX[box : StyleBox[contents_, ___]] /; blankBoxQ[box] := StringJoin["\\phantom{", boxToLaTeX[contents], "}"];
	boxToLaTeX[StyleBox[contents_, styles___]] := applyStyles[boxToLaTeX[contents], {styles}];
	boxToLaTeX[InterpretationBox[RowBox[{TagBox[head_, "SummaryHead", ___], ___}], expr_, ___]] := summaryToLaTeX[head, expr];
	(* a part that the frontend displays as an icon, such as a long condition in a ConditionalExpression *)
	boxToLaTeX[InterpretationBox[DynamicModuleBox[_, TemplateBox[_, "IconizedObject", ___], ___], expr_, ___]] :=
		boxToLaTeX[First[shortenBoxes[ToBoxes[expr, StandardForm]]]];
	(* a frame that has been asked for, as opposed to one that is a part of how an expression is displayed *)
	boxToLaTeX[FrameBox[contents_, ___, StripOnInput -> False, ___]] := StringJoin["\\boxed{", boxToLaTeX[contents], "}"];
	boxToLaTeX[
		(InterpretationBox | TagBox | FormBox | AdjustmentBox | FrameBox | PanelBox | PaneBox | ItemBox | TooltipBox)[contents_, ___]
	] := boxToLaTeX[contents];
	(* the dots after the digits of, e.g., a Root object *)
	boxToLaTeX[DynamicBox[FEPrivate`FrontEndResource["FEExpressions", "NumericalApproximationElider"], ___]] := "\\ldots";

	boxToLaTeX[SubscriptBox[base_, sub_, ___]] := scriptsToLaTeX[base, sub, " "];
	(* put a power of something that already has a superscript in parentheses,
		as the exponent would look like another index otherwise *)
	boxToLaTeX[SuperscriptBox[base_, sup_, ___]] :=
		If[
			MatchQ[unwrapBox[base], SubsuperscriptBox[_, _, Except[_?blankScriptQ], ___] | _SuperscriptBox],
			StringJoin["( ", boxToLaTeX[base], " )^{", scriptToLaTeX[sup], "}"],
			scriptsToLaTeX[base, " ", sup]
		];
	boxToLaTeX[SubsuperscriptBox[base_, sub_, sup_, ___]] := scriptsToLaTeX[base, sub, sup];

	boxToLaTeX[OverscriptBox[base_, over_, ___]] :=
		With[
			{tex = boxToLaTeX[base], accents = Lookup[overAccents, accentName[over], None]},
			If[
				ListQ[accents],
				StringJoin[If[groupLaTeX[tex] === tex, First[accents], Last[accents]], "{", tex, "}"],
				StringJoin["\\overset{", scriptToLaTeX[over], "}{", tex, "}"]
			]
		];
	boxToLaTeX[UnderscriptBox[base : limitsPattern, under_, ___]] :=
		StringJoin[boxToLaTeX[base], "_{", scriptToLaTeX[under], "}"];
	boxToLaTeX[UnderscriptBox[base_, under_, ___]] :=
		If[
			accentName[under] === "_",
			StringJoin["\\underline{", boxToLaTeX[base], "}"],
			StringJoin["\\underset{", scriptToLaTeX[under], "}{", boxToLaTeX[base], "}"]
		];
	boxToLaTeX[UnderoverscriptBox[base : limitsPattern, under_, over_, ___]] :=
		StringJoin[boxToLaTeX[base], "_{", scriptToLaTeX[under], "}^{", scriptToLaTeX[over], "}"];
	boxToLaTeX[UnderoverscriptBox[base_, under_, over_, ___]] :=
		boxToLaTeX[UnderscriptBox[OverscriptBox[base, over], under]];

	boxToLaTeX[FractionBox[num_, den_, ___]] := StringJoin["\\frac{", boxToLaTeX[num], "}{", boxToLaTeX[den], "}"];
	boxToLaTeX[SqrtBox[contents_, ___]] := StringJoin["\\sqrt{", boxToLaTeX[contents], "}"];
	boxToLaTeX[RadicalBox[contents_, index_, ___]] :=
		StringJoin["\\sqrt[", scriptToLaTeX[index], "]{", boxToLaTeX[contents], "}"];
	boxToLaTeX[GridBox[{{"\[Piecewise]", cases_}}, ___]] :=
		Replace[
			unwrapBox[cases],
			{
				GridBox[rows : {__List}, ___] :>
					StringJoin[
						"\\begin{cases} ",
						StringRiffle[(StringRiffle[(groupLaTeX[boxToLaTeX[#1]] &) /@ #1, " & "] &) /@ rows, " \\\\ "],
						" \\end{cases}"
					],
				_ :> Throw[$Failed, latexTag]
			}
		];
	boxToLaTeX[GridBox[rows : {__List}, ___]] :=
		StringJoin[
			"\\begin{array}{", StringRepeat["c", Max[1, Length /@ rows]], "} ",
			StringRiffle[(StringRiffle[(groupLaTeX[boxToLaTeX[#1]] &) /@ #1, " & "] &) /@ rows, " \\\\ "],
			" \\end{array}"
		];

	boxToLaTeX[TemplateBox[boxes_List, "RowDefault", ___]] := rowToLaTeX[boxes];
	boxToLaTeX[TemplateBox[{_, separator_, boxes___}, "RowWithSeparators", ___]] := rowToLaTeX[Riffle[{boxes}, separator]];
	boxToLaTeX[TemplateBox[{base_, sub_}, "Subscript", ___]] := boxToLaTeX[SubscriptBox[base, sub]];
	boxToLaTeX[TemplateBox[{base_, sup_}, "Superscript", ___]] := boxToLaTeX[SuperscriptBox[base, sup]];
	boxToLaTeX[TemplateBox[{base_, sub_, sup_}, "Subsuperscript", ___]] := boxToLaTeX[SubsuperscriptBox[base, sub, sup]];
	(* a constant of integration *)
	boxToLaTeX[TemplateBox[{index_}, "C", ___]] := boxToLaTeX[SubscriptBox["c", index]];
	boxToLaTeX[TemplateBox[{number_, unit_, ___}, "Quantity", ___]] :=
		StringJoin[boxToLaTeX[number], " ", $thinSpace, " ", unitToLaTeX[unit]];
	boxToLaTeX[TemplateBox[{name_, ___}, "Entity" | "EntityClass" | "EntityProperty", ___]] := boxToLaTeX[name];
	(* an exact number that is displayed through its approximate value *)
	boxToLaTeX[TemplateBox[{name_, number_, ___}, "NumericalApproximation", ___]] :=
		StringJoin["\\mathrm{", name, "} [ ", boxToLaTeX[number], " ]"];
	boxToLaTeX[TemplateBox[boxes_List, _, ___, DisplayFunction -> function_, ___]] := boxToLaTeX[applyTemplate[function, boxes]];
	(* any other template (e.g., ConditionalExpression, KroneckerDelta), as the frontend displays it *)
	boxToLaTeX[TemplateBox[boxes_List, name_, ___]] /; templateFunction[name] =!= None :=
		boxToLaTeX[applyTemplate[templateFunction[name], boxes]];

	(* graphics, dynamic objects, and so on *)
	boxToLaTeX[_] := Throw[$Failed, latexTag];

(************************************
	line breaking
*************************************)

	(* the approximate number of characters that are visible in a LaTeX string *)
	latexWidth[tex_] :=
		StringLength[
			StringReplace[
				tex,
				{
					RegularExpression["\\\\phantom\\{[^{}]*\\}"] -> "",
					$thinSpace -> " ",
					RegularExpression["\\\\(frac|left|right|boldsymbol|mathrm|text|textcolor\\{[a-z]*\\})(?![a-z])"] -> "",
					RegularExpression["\\\\[A-Za-z]+"] -> "x",
					RegularExpression["[\\s{}_^\\\\]"] -> ""
				}
			]
		];

	(* convert a whole box expression, breaking a long sum into lines at its terms *)
	topToLaTeX[RowBox[boxes_List]] /; Count[boxes, "+" | "-"] > 1 :=
		Module[
			{terms, lines},
			(* each term starts with its sign *)
			terms = rowToLaTeX /@ Split[boxes, !MatchQ[#2, "+" | "-"] &];
			If[
				latexWidth[StringJoin[terms]] <= $latexLineWidth,
				Return[rowToLaTeX[boxes], Module];
			];
			(* fill the lines *)
			lines =
				Fold[
					If[
						latexWidth[StringJoin[Last[#1], #2]] <= $latexLineWidth,
						ReplacePart[#1, -1 -> StringJoin[Last[#1], " ", #2]],
						Append[#1, #2]
					] &,
					{First[terms]},
					Rest[terms]
				];
			(* {} makes a sign at the start of a line a binary operator *)
			StringJoin["\\begin{aligned} & ", StringRiffle[lines, " \\\\ & {} "], " \\end{aligned}"]
		];
	topToLaTeX[(TagBox | FormBox)[contents_, ___]] := topToLaTeX[contents];
	topToLaTeX[box_] := boxToLaTeX[box];

(************************************
	main utilities
*************************************)

	(* convert a box expression into LaTeX, returning $Failed if that is not possible *)
	boxesToLaTeX[boxes_] :=
		TimeConstrained[
			Catch[topToLaTeX[boxes], latexTag],
			(* converting a long result takes time, but it has been asked for *)
			If[$OutputLineLimit === Infinity, 6, 1] * $latexTimeLimit,
			$Failed
		];

	(* mark a LaTeX string as math, in a way that keeps it aligned to the left like any other output *)
	markLaTeX[tex_String] := StringJoin["$\\displaystyle ", tex, "$"];
	markLaTeX[_] := $Failed;

	(* add a note below a LaTeX string *)
	addNote[tex_String, note_] :=
		StringJoin["\\begin{array}{l} \\displaystyle ", tex, " \\\\[8pt] \\scriptsize{\\text{", note, "}} \\end{array}"];
	addNote[_, _] := $Failed;

	(* do boxes contain anything that plain text cannot represent well? *)
	typesetQ[boxes_] :=
		!FreeQ[
			boxes,
			SubscriptBox | SuperscriptBox | SubsuperscriptBox | OverscriptBox | UnderscriptBox | UnderoverscriptBox |
				FractionBox | SqrtBox | RadicalBox | GridBox | InterpretationBox |
				TemplateBox[_, "Subscript" | "Superscript" | "Subsuperscript", ___] |
				(box_String /; StringContainsQ[box, "\!\("])
		];

	(* the LaTeX form of the result of an evaluation,
		or $Failed if the result should be displayed as text or as an image;
		line is the number of its output line, for the note that is added if the result is shortened *)
	resultToLaTeX[FullOutput[result_], line_] := Block[{$OutputLineLimit = Infinity}, resultToLaTeX[result, line]];
	resultToLaTeX[result_, line_] :=
		Module[
			{boxes, shortened, fullBoxes, typeset, tex},
			(* respect any format that has been asked for explicitly *)
			If[
				textFormQ[result] || $outputSetToTeXForm,
				Return[$Failed, Module];
			];
			{boxes, shortened, fullBoxes} =
				resultToBoxes[result, If[$outputSetToTraditionalForm, TraditionalForm, StandardForm]];
			typeset = typesetQ[fullBoxes];
			If[
				typeset,
				tex = boxesToLaTeX[boxes];
				Return[markLaTeX[If[shortened, addNote[tex, shorteningNote[line]], tex]], Module];
			];
			(* keep simple results as text, and long results that cannot be broken into lines as well,
				since text is wrapped *)
			If[
				textQ[result],
				Return[$Failed, Module];
			];
			tex = boxesToLaTeX[boxes];
			If[
				StringQ[tex] && (latexWidth[tex] <= $latexLineWidth || StringStartsQ[tex, "\\begin{aligned}"]),
				markLaTeX[If[shortened, addNote[tex, shorteningNote[line]], tex]],
				$Failed
			]
		];

	(* the LaTeX form of the arguments of Print, or $Failed if they should be printed as text *)
	printToLaTeX[args_List] :=
		With[
			{boxes = ToBoxes[Row[args], StandardForm]},
			If[
				MemberQ[args, _InputForm | _OutputForm | _FullForm | _TeXForm] || !typesetQ[boxes],
				$Failed,
				markLaTeX[boxesToLaTeX[First[shortenBoxes[boxes]]]]
			]
		];

(************************************
	Get[] guard
*************************************)

]; (* WolframLanguageForJupyter`Private`$GotLaTeXUtilities *)

(* end the private context for WolframLanguageForJupyter *)
End[]; (* `Private` *)
