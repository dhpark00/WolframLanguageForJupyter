(************************************************
				OutputHandlingUtilities.wl
*************************************************
Description:
	Utilities for handling the result
		of Wolfram Language expressions
		so that, as outputs, they are
		reasonably displayed in Jupyter
		notebooks
Symbols defined:
	textQ,
	textFormQ,
	imageQ,
	toText,
	toResultText,
	toOutTextHTML,
	toImageData,
	toOutImageHTML
*************************************************)

(************************************
	Get[] guard
*************************************)

If[
	!TrueQ[WolframLanguageForJupyter`Private`$GotOutputHandlingUtilities],
	
	WolframLanguageForJupyter`Private`$GotOutputHandlingUtilities = True;

(************************************
	load required
		WolframLanguageForJupyter
		files
*************************************)

	Get[FileNameJoin[{DirectoryName[$InputFileName], "Initialization.wl"}]]; (* $canUseFrontEnd, $outputSetToTeXForm,
																					$outputSetToTraditionalForm,
																					$trueFormatType, $truePageWidth *)

	Get[FileNameJoin[{DirectoryName[$InputFileName], "ShorteningUtilities.wl"}]]; (* FullOutput, shortenText, longSumOrListQ,
																						outputTooLongQ, shorteningNote *)

(************************************
	private symbols
*************************************)

	(* begin the private context for WolframLanguageForJupyter *)
	Begin["`Private`"];

(************************************
	helper utility for converting
		an expression into a
		textual form
*************************************)

	(* convert an expression into a textual form,
		using as much of the options already set for $Output as possible for ToString *)
	(* NOTE: toOutTextHTML used to call toStringUsingOutput *)
	toStringUsingOutput[expr_] :=
		ToString[
			expr,
			Sequence @@
				Cases[
					Options[$Output],
					Verbatim[Rule][opt_, val_] /;
						MemberQ[
							Keys[Options[ToString]],
							opt
						]
				]
		];

(************************************
	helper utility for determining
		if a result should be
		displayed as text or an image
*************************************)

	(* check if a string contains any private use area characters *)
	containsPUAQ[str_] :=
		AnyTrue[
			ToCharacterCode[str, "Unicode"],
			(57344 <= #1 <= 63743 || 983040 <= #1 <= 1048575 || 1048576 <= #1 <= 1114111) &
		];

(************************************
	utility for determining if a
		result should be displayed
		as text or an image
*************************************)

	(* determine if a result does not depend on any Wolfram Language frontend functionality,
		such that it should be displayed as text *)
	textQ[expr_] := Module[
		{
			(* the head of expr *)
			exprHead,

			(* pattern objects *)
			pObjects
		}, 

		(* if we cannot use the frontend, use text *)
		If[
			!$canUseFrontEnd,
			Return[True];
		];

		(* save the head of the expression *)
		exprHead = Head[expr];

		(* if the expression is wrapped with InputForm or OutputForm,
			automatically format as text *)
		If[exprHead === InputForm || exprHead === OutputForm,
			Return[True]
		];

		(* if the FormatType of $Output is set to TeXForm, or if the expression is wrapped with TeXForm,
			and the expression has an acceptable textual form, format as text *)
		If[($outputSetToTeXForm || exprHead == TeXForm) && !containsPUAQ[ToString[expr]],
			Return[True];
		];

		(* if the FormatType of $Output is set to TraditionalForm,
			or if the expression is wrapped with TraditionalForm,
			do not use text *)
		If[$outputSetToTraditionalForm || exprHead === TraditionalForm,
			Return[False]
		];

		(* breakdown expr into atomic objects organized by their Head *)
		pObjects = 
			GroupBy[
				Complement[
					Quiet[Cases[
						expr, 
						elem_ /; (Depth[Unevaluated[elem]] == 1) -> Hold[elem], 
						{0, Infinity}, 
						Heads -> True
					]],
					(* these symbols are fine *)
					{Hold[List], Hold[Association]}
				],
				(
					Replace[
						#1,
						Hold[elem_] :> Head[Unevaluated[elem]]
					]
				) &
			];

	   	(* if expr just contains atomic objects of the types listed above, return True *)
		If[
			ContainsOnly[Keys[pObjects], {Integer, Real}],
			Return[True];
	   	];

	   	(* if expr just contains atomic objects of the types listed above, along with some symbols,
	   		return True only if the symbols have no attached rules *)
		If[
			ContainsOnly[Keys[pObjects], {Integer, Real, String, Symbol}],
	   		Return[
				AllTrue[
						Lookup[pObjects, String, {}], 
						(!containsPUAQ[ReleaseHold[#1]]) &
					] &&
		   			AllTrue[
		   				Lookup[pObjects, Symbol, {}], 
		   				(
							Replace[
								#1,
								Hold[elem_] :> ToString[Definition[elem]]
							] === "Null"
		   				) &
		   			]
	   		];
	   	];

	   	(* otherwise, no, the result should not be displayed as text *)
	   	Return[False];
	];

(************************************
	utilities for determining if a
		result that has no LaTeX form
		should be displayed as an image
*************************************)

	(* determine if a result is wrapped with a form that asks for a textual format *)
	textFormQ[expr_] :=
		MatchQ[Head[expr], InputForm | OutputForm | FullForm | TeXForm | MathMLForm | CForm | FortranForm];

	(* the boxes that can only be displayed as an image: graphics, colors, dynamic objects, and controls *)
	imageBoxes =
		GraphicsBox | Graphics3DBox | RasterBox | DynamicBox | DynamicModuleBox |
			SliderBox | Slider2DBox | CheckboxBox | RadioButtonBox | PopupMenuBox | InputFieldBox | ColorSetterBox |
			TemplateBox[_, _String?(StringContainsQ[#1, "Swatch"] &), ___];

	(* determine if a result can only be displayed as an image *)
	imageQ[FullOutput[expr_]] := imageQ[expr];
	imageQ[expr_] :=
		Which[
			(* NOTE: textQ considers these to be text, but their textual form shows their internal structure *)
			$canUseFrontEnd && Head[expr] === Dataset,
				True,
			textQ[expr] || textFormQ[expr],
				False,
			(* these have no reasonable textual form *)
			$outputSetToTeXForm || $outputSetToTraditionalForm || Head[expr] === TraditionalForm,
				True,
			True,
				!FreeQ[
					(* the icons of objects such as InterpolatingFunction, and the dots after the digits of
						objects such as Root, do not count *)
					ReplaceAll[
						ToBoxes[expr, StandardForm],
						{
							InterpretationBox[RowBox[{TagBox[_, "SummaryHead", ___], ___}], ___] -> "",
							InterpretationBox[DynamicModuleBox[_, TemplateBox[_, "IconizedObject", ___], ___], ___] -> "",
							DynamicBox[FEPrivate`FrontEndResource["FEExpressions", _], ___] -> ""
						}
					],
					imageBoxes
				]
		];

(************************************
	utilities for generating
		HTML for displaying
		results as text and images
*************************************)

	(* generate the textual form of a result using a given page width *)
	(* NOTE: the OutputForm (which ToString uses) of any expressions wrapped with, say, InputForm should
		be identical to the string result of an InputForm-wrapped expression itself *)
	toText[result_, pageWidth_] :=
		ToString[
			(* make sure to apply $trueFormatType to the result if the result is not already headed by TeXForm *)
			If[
				Head[result] === TeXForm,
				result,
				$trueFormatType[result]
			],
			(* also, use the given page width *)
			PageWidth -> pageWidth
		];
	(* generate the textual form of a result using the current PageWidth setting for $Output *)
	toText[result_] := toText[result, $truePageWidth];

	(* generate the textual form of a result, shortened if it is too long;
		line is the number of its output line, for the note that is added if the result is shortened *)
	toResultText[FullOutput[result_], line_] := toText[result];
	toResultText[result_, line_] :=
		Module[
			{text, short},
			(* NOTE: the full text of a very long result takes a long time to generate *)
			If[
				longSumOrListQ[result] && !$outputSetToTeXForm,
				text = toText[Short[result, 10]];
				If[
					StringContainsQ[text, "<<"],
					Return[StringJoin[shortenText[text], "\n\n", shorteningNote[line]], Module];
				];
			];
			text = toText[result];
			If[
				(* respect any format that has been asked for explicitly *)
				textFormQ[result] || $outputSetToTeXForm || shortenText[text] === text,
				Return[text, Module];
			];
			(* let Short pick the parts to omit, and only cut the text if that does not help *)
			short = toText[Short[result, 10]];
			If[
				(* NOTE: OutputForm gives nothing at all for some expressions that it considers to be too big *)
				StringTrim[short] === "" || outputTooLongQ[2 * StringLength[StringDelete[short, WhitespaceCharacter]]],
				short = shortenText[text];
			];
			StringJoin[short, "\n\n", shorteningNote[line]]
		];

	(* generate HTML for the textual form of a result *)
	toOutTextHTML[FullOutput[result_], line_] := Block[{$OutputLineLimit = Infinity}, toOutTextHTML[result, line]];
	toOutTextHTML[result_, line_] := 
		Module[
			{
				(* if the result should be marked as TeX *)
				isTeX
			},
			(* check if the result should be marked as TeX *)
			isTeX = ((Head[result] === TeXForm) || ($outputSetToTeXForm));
			Return[
				StringJoin[

					(* mark this result as preformatted only if it isn't TeX *)
					If[
						!isTeX,
						{
							(* preformatted *)
							"<pre style=\"",
							(* use Courier *)
							StringJoin[{"&#", ToString[#1], ";"} & /@ ToCharacterCode["font-family: \"Courier New\",Courier,monospace;", "Unicode"]], 
							"\">"
						},
						{}
					],

					(* mark the text as TeX, if is TeX *)
					If[isTeX, "&#36;&#36;", ""],

					(* the textual form of the result *)
					({"&#", ToString[#1], ";"} & /@ 
						ToCharacterCode[
							If[
								isTeX,
								(* if the result is TeX, do not allow line breaks *)
								toText[result, Infinity],
								(* otherwise, use the (shortened) textual form *)
								toResultText[result, line]
							],
							"Unicode"
						]),

					(* mark the text as TeX, if is TeX *)
					If[isTeX, "&#36;&#36;", ""],

					(* mark this result as preformatted only if it isn't TeX *)
					If[
						!isTeX,
						{
							(* end the element *)
							"</pre>"
						},
						{}
					]
				]
			];
		];

	(* the resolution, in dots per inch, that results are rasterized with *)
	(* NOTE: this is twice the resolution that images are displayed with, so that they are sharp on any screen *)
	rasterResolution := If[NumericQ[$ImageResolution], $ImageResolution, 144];

	(* the width, in browser pixels, that an image in the PNG format should be displayed with *)
	displayWidth[imageData_] :=
		(* the width in pixels is in bytes 17 to 20 of the format *)
		Max[1, Round[FromDigits[Normal[imageData[[17 ;; 20]]], 256] * 72 / rasterResolution]];

	(* generate a byte array of image data for the rasterized form of a result *)
	toImageData[result_] :=
		Module[
			{
				(* the preprocessed form of a result *)
				preprocessedForm
			},
			(* preprocess the result *)
			If[
				Head[result] === Manipulate,
				preprocessedForm = result;
				,
				preprocessedForm = Rasterize[result, ImageResolution -> rasterResolution];
			];
			(* if the preprocessing failed, return $Failed *)
			If[
				FailureQ[preprocessedForm],
				Return[$Failed];
			];
			(* now return preprocessedForm as a byte array corresponding to the PNG format *)
			Return[
				ExportByteArray[
					preprocessedForm,
					"PNG",
					(* a Manipulate is only rasterized here *)
					If[Head[preprocessedForm] === Manipulate, ImageResolution -> rasterResolution, Sequence @@ {}]
				]
			];
		];

	(* generate HTML for the rasterized form of a result *)
	toOutImageHTML[FullOutput[result_], line_] := Block[{$OutputLineLimit = Infinity}, toOutImageHTML[result, line]];
	toOutImageHTML[result_, line_] := 
		Module[
			{
				(* the rasterization of result *)
				imageData,
				(* the rasterization of result in base 64 *)
				imageDataInBase64
			},

			(* rasterize the result *)
			imageData =
				toImageData[
					$trueFormatType[result]
				];
			If[
				!FailureQ[imageData],
				(* if the rasterization did not fail, convert it to base 64 *)
				imageInBase64 = BaseEncode[imageData];
				,
				(* if the rasterization did fail (e.g., since the result is too large for an image),
					display the textual form of the result, rather than an image of an abbreviated result *)
				Return[toOutTextHTML[result, line]];
			];

			(* return HTML for the rasterized form of result *)
			Return[
				StringJoin[
					(* display a inlined PNG image encoded in base64 *)
					"<img alt=\"Output\" width=\"",
					ToString[displayWidth[imageData]],
					"\" src=\"data:image/png;base64,",
					(* the rasterized form of the result, converted to base64 *)
					imageInBase64,
					(* end the element *)
					"\">"
				]
			]
		];

	(* end the private context for WolframLanguageForJupyter *)
	End[]; (* `Private` *)

(************************************
	Get[] guard
*************************************)

] (* WolframLanguageForJupyter`Private`$GotOutputHandlingUtilities *)
