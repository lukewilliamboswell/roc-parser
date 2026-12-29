import InputCapacity
import MarkupGrammar
import Diagnostic
import Parser
import XmlCore
import XmlNsCore
import MarkupHtmlError

## Shared source, namespace trees and diagnostics for HTML, SVG and MathML.
## Trees use XML expanded names. Source retains the exact original bytes;
## decoded trees are deliberately separate from this lossless representation.
MarkupCore :: [].{

	## After a prefix of real tokens, estimate the remaining tags and text
	## runs once. Quoted brackets can skew the estimate, so bound lookahead
	## and storage. The tokenizer still decides every boundary and limit.
	reserve_tree : List(Node), List(Token), List(U8), U64, U64 -> { nodes : List(Node), tokens : List(Token) }
	reserve_tree = |nodes, tokens, bytes, start, max_nodes| {
		var $pos = start
		var $tags = 0.U64
		var $ends = 0.U64
		var $closing = 0.U64
		var $text = 0.U64
		while $pos - start < 262_144 and $tags < 16_384 and $pos + 16 < bytes.len() {
			block = U8x16.load(bytes, $pos) ?? break
			next = U8x16.load(bytes, $pos + 1) ?? break
			left = U8x16.eq_lanes(block, U8x16.splat('<'))
			right = U8x16.eq_lanes(block, U8x16.splat('>'))
			close = left.bitwise_and(U8x16.eq_lanes(next, U8x16.splat('/')))
			text_start = right.bitwise_and(U8x16.eq_lanes(next, U8x16.splat('<')).bitwise_not())
			$tags = $tags + left.to_bitmask().count_one_bits().to_u64()
			$ends = $ends + right.to_bitmask().count_one_bits().to_u64()
			$closing = $closing + close.to_bitmask().count_one_bits().to_u64()
			$text = $text + text_start.to_bitmask().count_one_bits().to_u64()
			$pos = $pos + 16
		}
		# Include room for the partial block and text at the start of the slice.
		tags = U64.min($tags, $ends)
		runs = U64.min($text, tags) + 8
		remaining = max_nodes - U64.min(max_nodes, nodes.len())
		{
			nodes: nodes.reserve(U64.min(remaining, U64.min($tags - $closing, tags) + runs)),
			tokens: tokens.reserve(U64.min(tags + runs, 2 * U64.min(max_nodes, tags + runs) + 2)),
		}
	}

	## Release any substantial excess from an overestimate before handing
	## the finished direct parse to the caller.
	direct_result : List(U8), List(Token), List(Node), List(U64) -> Parsed
	direct_result = |bytes, tokens, nodes, roots| {
		sized = tokens.len() > 128
		{
			source: Source.from_tokens(bytes, if (sized) InputCapacity.finish(tokens) else tokens),
			tree: { nodes: if (sized) InputCapacity.finish(nodes) else nodes, roots },
			diagnostics: [],
		}
	}

	## Parsing syntax. HTML uses browser naming and void-element conventions.
	Syntax : [XmlSyntax, HtmlSyntax]

	## A half-open UTF-8 byte interval in the original input.
	Span : { start : U64, end : U64 }

	## Lexical source regions, including incomplete markup.
	Token : { kind : [Text, Tag, Comment, CData, Declaration, ProcessingInstruction, Invalid], span : Span }

	## Lossless bytes and a partition into lexical regions.
	Source := { bytes : List(U8), tokens : List(Token) }.{

		## Compare the retained source and lexical ranges.
		is_eq : _

		## Hash the retained source and lexical ranges.
		to_hash : _

		## Retain arbitrary bytes, including malformed UTF-8 and incomplete tags.
		from_bytes : List(U8) -> Source
		from_bytes = |bytes| {
			var $tokens = []
			var $pos = 0
			while $pos < bytes.len() {
				start = $pos
				var $kind = Text
				if bytes.get($pos) == Ok('<') {
					$kind = Tag
					var $quote = 0.U8
					$pos = $pos + 1
					if bytes.get($pos) == Ok('!') {
						$kind = Declaration
					}
					if bytes.get($pos) == Ok('?') {
						$kind = ProcessingInstruction
					}
					comment = bytes_at(bytes, start, "<!--")
					cdata = bytes_at(bytes, start, "<![CDATA[")
					pi = bytes_at(bytes, start, "<?")
					if comment {
						$kind = Comment
					}
					if cdata {
						$kind = CData
					}
					var $done = False
					while $pos < bytes.len() and !$done {
						byte = bytes.get($pos) ?? 0
						if comment {
							$done = byte == '>' and $pos >= start + 6 and bytes.get($pos - 1) == Ok('-') and bytes.get($pos - 2) == Ok('-')
						} else if cdata {
							$done = byte == '>' and $pos >= start + 11 and bytes.get($pos - 1) == Ok(']') and bytes.get($pos - 2) == Ok(']')
						} else if pi {
							$done = byte == '>' and bytes.get($pos - 1) == Ok('?')
						} else if $quote != 0 {
							if byte == $quote {
								$quote = 0
							}
						} else if byte == '"' or byte == '\'' {
							$quote = byte
						} else {
							$done = byte == '>'
						}
						$pos = $pos + 1
					}
					if !$done {
						$kind = Invalid
					}
				} else {
					while $pos < bytes.len() and bytes.get($pos) != Ok('<') {
						$pos = $pos + 1
					}
				}
				$tokens = $tokens.append({ kind: $kind, span: { start, end: $pos } })
			}
			Source.{ bytes, tokens: $tokens }
		}

		## Retain token regions produced by a syntax-specific parser. Regions must
		## partition the supplied bytes; partition_valid checks this invariant.
		from_tokens : List(U8), List(Token) -> Source
		from_tokens = |bytes, tokens| Source.{ bytes, tokens }

		## Whether token ranges cover every byte once, in order, without empty
		## regions. An empty input has an empty token list.
		partition_valid : Source -> Bool
		partition_valid = |source| {
			var $end = 0
			for token in source.tokens {
				if token.span.start != $end or token.span.end <= token.span.start or token.span.end > source.bytes.len() {
					return False
				}
				$end = token.span.end
			}
			$end == source.bytes.len()
		}

		## Retain UTF-8 source without normalization.
		from_str : Str -> Source
		from_str = |source_text| from_bytes(source_text.to_utf8())

		## The exact bytes of a source token.
		slice : Source, Span -> List(U8)
		slice = |source, span| {
			start = if (span.start < source.bytes.len()) span.start else source.bytes.len()
			end = if span.end > start {
				if (span.end < source.bytes.len()) span.end else source.bytes.len()
			} else start
			source.bytes.drop_first(start).take_first(end - start)
		}

		## Locate a byte offset using the common one-based UTF-8 position convention.
		position : Source, U64 -> { line : U64, column : U64 }
		position = |source, offset| position_from(source.bytes, 0, { line: 1, column: 1 }, U64.min(offset, source.bytes.len()))

	}

	## Typed attribute grammars shared by validators and interpolation slots.
	ValueGrammar : MarkupGrammar.ValueGrammar

	## Closed attribute/text language grammars used by validators.
	ValueLanguage : MarkupGrammar.ValueLanguage

	## A structural repair forbidden by exact authored HTML parsing.
	StructureReason : [ImpliedElement(Str), MissingEndTag(Str), UnexpectedEndTag(Str), NonVoidSelfClosing(Str), ReparentedContent, IgnoredMarkup, ReconstructedContent, ChangedAttributes]

	## Required child-content grammar, independent of diagnostic wording.
	ChildGrammar : [AllowedParent(Str), ImageAlternative, ImageInputAttributes, NoNestedAnchor, NoInteractiveContent, OptionContent, SelectButtonDescendant, NoChildren, ElementsOnly, NamedElements(List(Str)), TextOnly, MathElements, SvgElements, ChildCount(U64), BaseAndScriptPairs, ScriptsAndPrescripts, ScriptPairs, ExpressionAndAnnotations, SvgContentModel]

	## Internal consistency and unsupported-entrypoint failures.
	UnsupportedReason : [InvalidTreeIndex, InvalidChildIndex, MissingRoot, HtmlParserRequired, TemplateSourceChanged, InvalidTemplateSlot, InvalidCloneMapping, DeferredProjectionRequired, ProjectedCycle, InvalidProjectedIndex, InvalidSlotParent, MissingXmlStart, MissingScriptEnd]

	## The root actually found where a specific element was required.
	ActualRoot : [Fragment, Text, Element(Name)]

	## The parser or template resource whose budget was exceeded.
	Resource : [Xml(XmlCore.Limit), SourceBytes, ParserWork, Nodes, Diagnostics, TemplateSlots, TemplateWork]

	## Why an interpolation cannot occupy the specified slot.
	InterpolationProblem : [RawTextHole, MissingStaticSegment, TextHoleForbidden(Str), RecoveryRequired, SplitCharacterReference, InvalidHolePosition, MultipleAttributeHoles, MarkupDelimiterHole, IncompleteHoleMarkup, LostAttributeHole, CdataHoleNamespace]

	## Structured reason for rejection. Presentation is separate.
	Problem : [NonCanonicalName({ authored : Str, expected : Str, span : Span }), HtmlStructure({ reason : StructureReason, span : Span }), SyntaxError(XmlCore.Problem), HtmlSyntax(MarkupHtmlError.Code), NamespaceError(XmlNsCore.Problem), WrongRoot({ expected : { namespace : XmlNsCore.Namespace, local : Str }, actual : ActualRoot }), UnknownElement(Str), UnknownAttribute({ element : Str, attribute : Str }), InvalidValue({ attribute : Str, value : Diagnostic.Excerpt, expected : ValueGrammar }), InvalidChildren({ element : Str, expected : ChildGrammar }), Unsupported(UnsupportedReason), LimitExceeded({ resource : Resource, max : U64, observed : Diagnostic.Observed }), Interpolation({ index : U64, reason : InterpolationProblem }), BindingCount({ expected : U64, actual : U64 })]

	## One-based lines and UTF-8 byte columns refer to authored source.
	Error : Diagnostic(Problem)

	## Resolve byte offsets to line and column without changing diagnostic order.
	## For multiple offsets, index the source once and scan at most one block per warning.
	locate_diagnostics : List(U8), List(Error), [WithOffset, LineColumnOnly] -> List(Error)
	locate_diagnostics = |bytes, diagnostics, coordinates| {
		var $count = 0.U64
		var $end = 0.U64
		for diagnostic in diagnostics {
			match diagnostic.location {
				ByteOffset(offset) => {
					$count = $count + 1
					$end = U64.max($end, offset)
				}
				_ => {}
			}
		}
		if $count == 0 {
			return diagnostics
		}
		var $checkpoints = []
		first = { line: 1.U64, column: 1.U64 }
		if $count > 1 {
			var $index = 0.U64
			var $point = first
			while $index + block_bytes <= U64.min($end, bytes.len()) {
				$point = position_from(bytes, $index, $point, $index + block_bytes)
				$checkpoints = $checkpoints.append($point)
				$index = $index + block_bytes
			}
		}
		checkpoints = $checkpoints
		diagnostics.map(
			|diagnostic| match diagnostic.location {
				ByteOffset(offset) => {
					end = U64.min(offset, bytes.len())
					block = U64.min(checkpoints.len(), end // block_bytes)
					point = if (block == 0) first else checkpoints.get(block - 1) ?? first
					at = position_from(bytes, block * block_bytes, point, end)
					location = match coordinates {
						WithOffset => Text({ offset, line: at.line, column: at.column })
						LineColumnOnly => LineColumn(at)
					}
					{ ..diagnostic, location }
				}
				_ => diagnostic
			},
		)
	}

	## Configurable validation and resource limits, strict by default.
	## exact_structure rejects repaired HTML nesting before derived projection.
	## strict_foreign_spelling requires authored SVG/MathML names to match
	## their canonical DOM spelling in HTML syntax, including closing tags.
	## XML work counts deterministic source-byte traversals and reader events;
	## it is a progress ceiling rather than a count of machine instructions.
	Props := { syntax : Syntax ?? XmlSyntax, exact_structure : Bool ?? False, strict_foreign_spelling : Bool ?? False, allow_unknown_elements : Bool ?? False, allow_unknown_attributes : Bool ?? False, check_values : Bool ?? True, max_source_bytes : U64 ?? 16_777_216, max_depth : U64 ?? 1024, max_elements : U64 ?? 4_194_304, max_nodes : U64 ?? 4_194_304, max_slots : U64 ?? 65_536, max_attributes : U64 ?? 1024, recovery : [Strict, Browser] ?? Strict, max_diagnostics : U64 ?? 1024, max_work_per_byte : U64 ?? 256 }

	## Saturating progress budget proportional to source bytes (one for empty input).
	work_budget : Props, U64 -> U64
	work_budget = |props, bytes| {
		units = if (bytes == 0) 1 else bytes
		if props.max_work_per_byte > 18_446_744_073_709_551_615 // units {
			18_446_744_073_709_551_615
		} else {
			props.max_work_per_byte * units
		}
	}

	## Expanded names share the existing namespace-aware XML contract.
	Name : XmlNsCore.Name

	## Attribute spelling/value and its authored byte range. Namespace declarations
	## are represented in the XMLNS namespace, preserving declaration order.
	Attribute : { name : Name, value : Str, span : Span }

	## Authored bytes, an implied insertion point, or a projected copy whose
	## source still identifies the original authored span.
	Origin : [Authored(Span), Implied(U64), Cloned({ source : Span, at : U64 })]

	## A flat tree node. Child indices refer to the containing tree's node list.
	Node : {
		kind : [Element(Name), Text(Str), Comment(Str), Doctype({ name : Str, public_id : Str, system_id : Str }), ProcessingInstruction({ target : Str, data : Str })],
		attributes : List(Attribute),
		children : List(U64),
		origin : Origin,
	}

	## Indexed nodes with document/fragment roots in authored order.
	Tree := { nodes : List(Node), roots : List(U64) }.{

		## Compare root indices and all node data, including origins.
		is_eq : _

		## Hash the roots and nodes using the same fields as equality.
		to_hash : _

		## The only element root, ignoring comments and processing instructions.
		single_root : Tree -> Try(U64, [RootCount(U64)])
		single_root = |tree| {
			roots = tree.roots.keep_if(
				|index| match tree.nodes.get(index) {
					Ok({ kind: Comment(_), .. }) | Ok({ kind: ProcessingInstruction(_), .. }) | Ok({ kind: Doctype(_), .. }) => False
					Ok({ kind: Text(node_text), .. }) => !whitespace(node_text)
					Ok(_) => True
					Err(_) => False
				},
			)
			if roots.len() == 1 {
				index = roots.first() ?? 0
				match tree.nodes.get(index) {
					Ok({ kind: Element(_), .. }) => Ok(index)
					_ => Err(RootCount(1))
				}
			} else {
				Err(RootCount(roots.len()))
			}
		}

		## All descendant character data in document order, without recursive calls.
		text : Tree, U64 -> Str
		text = |tree, root| {
			var $pending = [root]
			var $out = []
			while !$pending.is_empty() {
				index = $pending.last() ?? 0
				$pending = $pending.drop_last(1)
				match tree.nodes.get(index) {
					Ok({ kind: Text(value), .. }) => {
						$out = $out.concat(value.to_utf8())
					}
					Ok(node) => {
						var $i = node.children.len()
						while $i > 0 {
							$i = $i - 1
							$pending = $pending.append(node.children.get($i) ?? 0)
						}
					}
					Err(_) => {}
				}
			}
			Str.from_utf8_lossy($out)
		}

	}

	## Exact input, namespace-aware structure, and accepted recovery diagnostics.
	Parsed : { source : Source, tree : Tree, diagnostics : List(Error) }

	## SVG namespace URI.
	svg_namespace = "http://www.w3.org/2000/svg"

	## MathML namespace URI.
	mathml_namespace = "http://www.w3.org/1998/Math/MathML"

	## HTML namespace URI.
	html_namespace = "http://www.w3.org/1999/xhtml"

	## Parse a complete XML document with source-preserving markup metadata.
	parse_xml : Str, Props -> Try(Parsed, [InvalidMarkup(Error)])
	parse_xml = |source_text, props| parse_xml_source(source_text, "", False, props)

	## Parse multiple XML fragment roots in an implicit default namespace.
	## Explicit xmlns declarations override this context normally. Locations
	## refer to authored bytes, excluding the internal fragment context.
	parse_xml_fragment : Str, Str, Props -> Try(Parsed, [InvalidMarkup(Error)])
	parse_xml_fragment = |source_text, namespace, props| parse_xml_source(source_text, namespace, True, props)

	## Decode one XML character-data region, including references and CDATA.
	decode_xml_text : Str -> Try(Str, [InvalidMarkup(Error)])
	decode_xml_text = |source_text| {
		match XmlCore.parse_str("<_>${source_text}</_>") {
			Ok(document) => Ok(document.root.text())
			Err(InvalidXml(error)) => Err(InvalidMarkup(Diagnostic.{ problem: SyntaxError(error.problem), location: LineColumn({ line: (Diagnostic.line_column(error.location) ?? { line: 1, column: 1 }).line, column: (Diagnostic.line_column(error.location) ?? { line: 1, column: 1 }).column }), path: [] }))
		}
	}

	## MarkupCore whitespace is ASCII, including HTML's form feed, not Unicode spaces.
	whitespace : Str -> Bool
	whitespace = |source_text| {
		bytes = source_text.to_utf8()
		var $index = 0
		while $index < bytes.len() {
			byte = bytes.get($index) ?? 0
			if !space(byte) and byte != 12 {
				return False
			}
			$index = $index + 1
		}
		True
	}

	## Render a structured failure for a compiler quotation diagnostic.
	quoted_error : Str, Error -> [BadQuotedBytes(Str)]
	quoted_error = |format, error| Parser.Quotation.error({ format, line: (Diagnostic.line_column(error.location) ?? { line: 1, column: 1 }).line, column: (Diagnostic.line_column(error.location) ?? { line: 1, column: 1 }).column, message: Str.inspect(error.problem) })
}

block_bytes : U64
block_bytes = 128

position_from : List(U8), U64, { line : U64, column : U64 }, U64 -> { line : U64, column : U64 }
position_from = |bytes, start, point, end| {
	var $index = start
	var $line = point.line
	var $column = point.column
	while $index < end {
		byte = bytes.get($index) ?? 0
		if byte == '\r' or byte == '\n' {
			# A checkpoint can fall between the two bytes of CRLF.
			if byte != '\n' or $index == 0 or bytes.get($index - 1) != Ok('\r') {
				$line = $line + 1
			}
			$column = 1
		} else {
			$column = $column + 1
		}
		$index = $index + 1
	}
	{ line: $line, column: $column }
}

expect {
	text = Str.repeat("${Str.repeat("a", block_bytes - 1)}\r\né\n🦀\r", 3)
	offsets = List.from_iter((0.U64).to(text.count_utf8_bytes())).map(|i| text.count_utf8_bytes() - i)
	problems = offsets.map(|offset| Diagnostic.{ problem: UnknownElement("x"), location: ByteOffset(offset), path: [] })
	located = MarkupCore.locate_diagnostics(text.to_utf8(), problems, WithOffset)
	columns = MarkupCore.locate_diagnostics(text.to_utf8(), problems, LineColumnOnly)
	offsets.all(
		|offset| {
			index = text.count_utf8_bytes() - offset
			at = Parser.Quotation.position(text, offset)
			located.get(index).map_ok(|d| d.location) == Ok(Text({ offset, line: at.line, column: at.column })) and columns.get(index).map_ok(|d| d.location) == Ok(LineColumn(at))
		},
	)
}

expect {
	source = MarkupCore.Source.from_str("<a x='>'><!-- > -->&amp;</a>\r\n<broken")
	Str.from_utf8(source.tokens.fold([], |out, token| out.concat(source.slice(token.span)))) == Ok("<a x='>'><!-- > -->&amp;</a>\r\n<broken")
}
expect MarkupCore.Source.from_bytes([255, '<']).bytes == [255, '<']

bytes_at : List(U8), U64, Str -> Bool
bytes_at = |bytes, start, text| bytes.drop_first(start).take_first(text.count_utf8_bytes()) == text.to_utf8()

space : U8 -> Bool
space = |byte| byte == ' ' or byte == '\t' or byte == '\r' or byte == '\n'

StartInfo : { name : MarkupCore.Name, bindings : List(XmlNsCore.Binding), attributes : List(XmlNsCore.Attribute) }

# Reader validation establishes XML/namespace well-formedness before any
# lexical source attachment. The fragment context is internal and never
# appears in retained source, tree roots, or authored diagnostics.
parse_xml_source : Str, Str, Bool, MarkupCore.Props -> Try(MarkupCore.Parsed, [InvalidMarkup(MarkupCore.Error)])
parse_xml_source = |text, namespace, fragment, props| {
	if props.syntax != XmlSyntax {
		return Err(InvalidMarkup(Diagnostic.{ problem: Unsupported(HtmlParserRequired), location: LineColumn({ line: 1, column: 1 }), path: [] }))
	}
	if text.count_utf8_bytes() > props.max_source_bytes {
		return Err(InvalidMarkup(Diagnostic.{ problem: LimitExceeded({ resource: SourceBytes, max: props.max_source_bytes, observed: AtLeast(props.max_source_bytes + 1) }), location: LineColumn({ line: 1, column: 1 }), path: [] }))
	}
	prefix = if fragment {
		"<_markup_fragment xmlns='${escape_namespace(namespace)}'>"
	} else ""
	input = if fragment {
		"${prefix}${text}</_markup_fragment>"
	} else text
	ceiling = text.count_utf8_bytes() + 1
	depth = (if (props.max_depth < ceiling) props.max_depth else ceiling) + if (fragment) 1 else 0
	elements = (if (props.max_elements < ceiling) props.max_elements else ceiling) + if (fragment) 1 else 0
	# Reader calls and retained lexical work total at most 6n + 3 units.
	# The conservative fast-path threshold leaves custom small budgets on the
	# event-counted reader path, preserving their exact failure positions.
	if props.max_work_per_byte >= 16 {
		maximum_attributes = if props.max_attributes == 0 and fragment {
			1
		} else props.max_attributes
		if depth > 0 and elements > 0 and XmlCore.SourceLex.closes_document(input, maximum_attributes) {
			match parse_xml_direct(text, input, prefix.count_utf8_bytes(), depth, elements, fragment, props) {
				Ok(parsed) => return Ok(parsed)
				Err(Fallback) => {}
			}
		}
		return parse_xml_fold(text, input, prefix.count_utf8_bytes(), depth, elements, fragment, props)
	}
	opened = XmlNsCore.reader(input, { max_depth: depth, max_elements: elements, max_attributes: if (props.max_attributes == 0 and fragment) 1 else props.max_attributes }).map_err(|error| located_xml_error(error, text, prefix.count_utf8_bytes()))?
	budget = MarkupCore.work_budget(props, text.count_utf8_bytes())
	var $work = text.count_utf8_bytes()
	if $work > budget {
		return Err(InvalidMarkup(Diagnostic.{ problem: LimitExceeded({ resource: ParserWork, max: budget, observed: AtLeast(budget + 1) }), location: LineColumn({ line: 1, column: 1 }), path: [] }))
	}
	var $reader = opened
	var $starts = []
	var $done = False
	var $context = fragment
	while !$done {
		if $work >= budget {
			return Err(InvalidMarkup(Diagnostic.{ problem: LimitExceeded({ resource: ParserWork, max: budget, observed: AtLeast(budget + 1) }), location: LineColumn({ line: 1, column: 1 }), path: [] }))
		}
		$work = $work + 1
		match $reader.next() {
			Event(Start(start), rest) => {
				if $context {
					$context = False
				} else {
					$starts = $starts.append(start)
				}
				$reader = rest
			}
			Event(_, rest) => {
				$reader = rest
			}
			Done => {
				$done = True
			}
			Failed(error) => return Err(located_xml_error(error, text, prefix.count_utf8_bytes()))
		}
	}
	construct_xml_tree(MarkupCore.Source.from_str(text), $starts, fragment, props, budget - $work)
}

escape_namespace : Str -> Str
escape_namespace = |namespace| Str.join_with(Str.join_with(namespace.split_on("&"), "&amp;").split_on("'"), "&apos;")

located_xml_error : XmlNsCore.ReadError, Str, U64 -> [InvalidMarkup(MarkupCore.Error)]
located_xml_error = |error, text, prefix| {
	(problem, native_location, path) = match error {
		InvalidXml(native) => (
			match native.problem {
				LimitExceeded(limit) => LimitExceeded({ resource: Xml(limit.resource), max: limit.max, observed: limit.observed })
				reason => SyntaxError(reason)
			},
			native.location,
			native.path,
		)
		InvalidNamespace(native) => (NamespaceError(native.problem), native.location, native.path)
	}
	location = match native_location {
		Text(point) => authored_location(text, prefix, point.offset)
		ByteOffset(offset) => authored_location(text, prefix, offset)
		LineColumn(point) => {
			column = if (point.line == 1 and point.column > prefix) point.column - prefix else point.column
			LineColumn({ line: point.line, column })
		}
		other => other
	}
	InvalidMarkup(Diagnostic.{ problem, location, path })
}

authored_location : Str, U64, U64 -> Diagnostic.Location
authored_location = |text, prefix, offset| {
	relative = if (offset > prefix) offset - prefix else 0
	bounded = if (relative > text.count_utf8_bytes()) text.count_utf8_bytes() else relative
	point = Parser.Quotation.position(text, bounded)
	Text({ offset: bounded, line: point.line, column: point.column })
}

construct_xml_tree : MarkupCore.Source, List(StartInfo), Bool, MarkupCore.Props, U64 -> Try(MarkupCore.Parsed, [InvalidMarkup(MarkupCore.Error)])
construct_xml_tree = |source, starts, fragment, props, budget| {
	var $work = 0
	var $nodes = []
	var $roots = []
	var $stack = []
	var $start_index = 0
	var $token_index = 0
	while $token_index < source.tokens.len() {
		token = source.tokens.get($token_index) ?? { kind: Invalid, span: { start: 0, end: 0 } }
		$token_index = $token_index + 1
		bytes = source.slice(token.span)
		cost = bytes.len() * 2 + 1
		if cost > budget - $work {
			return Err(error_at(source, token.span.start, LimitExceeded({ resource: ParserWork, max: budget, observed: AtLeast(budget + 1) })))
		}
		$work = $work + cost
		var $new_node = Err(Missing)
		match token.kind {
			Tag => {
				if bytes.get(1) == Ok('/') {
					match $stack.last() {
						Ok(index) => {
							$stack = $stack.drop_last(1)
							node = $nodes.get(index) ?? empty_node
							start = match node.origin {
								Authored(span) => span.start
								Implied(at) => at
								Cloned(copy) => copy.source.start
							}
							$nodes = $nodes.set(index, { ..node, origin: Authored({ start, end: token.span.end }) }) ?? []
						}
						Err(_) => {}
					}
				} else {
					match starts.get($start_index) {
						Ok(start) => {
							$start_index = $start_index + 1
							attrs = source_attributes(source, token.span, start)
							if attrs.len() > props.max_attributes {
								return Err(error_at(source, token.span.start, LimitExceeded({ resource: Xml(Attributes), max: props.max_attributes, observed: AtLeast(props.max_attributes + 1) })))
							}
							$new_node = Ok({ kind: Element(start.name), attributes: attrs, children: [], origin: Authored(token.span) })
						}
						Err(_) => return Err(error_at(source, token.span.start, Unsupported(MissingXmlStart)))
					}
				}
			}
			Text | CData => {
				if fragment or !$stack.is_empty() {
					# The reader has already checked this region. Plain character
					# data and CDATA only need line-ending normalization.
					value = if token.kind == CData {
						normalize_lines(Str.from_utf8_lossy(bytes.drop_first(9).drop_last(3)))
					} else if bytes.contains('&') {
						MarkupCore.decode_xml_text(Str.from_utf8_lossy(bytes))?
					} else {
						normalize_lines(Str.from_utf8_lossy(bytes))
					}
					if value != "" {
						$new_node = Ok({ kind: Text(value), attributes: [], children: [], origin: Authored(token.span) })
					}
				}
			}
			Comment => {
				$new_node = Ok({ kind: Comment(normalize_lines(Str.from_utf8_lossy(bytes.drop_first(4).drop_last(3)))), attributes: [], children: [], origin: Authored(token.span) })
			}
			ProcessingInstruction => {
				inside = bytes.drop_first(2).drop_last(2)
				var $split = 0
				while $split < inside.len() and !space(inside.get($split) ?? 0) {
					$split = $split + 1
				}
				target = Str.from_utf8_lossy(inside.take_first($split))
				if target != "xml" {
					var $data = $split
					while $data < inside.len() and space(inside.get($data) ?? 0) {
						$data = $data + 1
					}
					$new_node = Ok({ kind: ProcessingInstruction({ target, data: normalize_lines(Str.from_utf8_lossy(inside.drop_first($data))) }), attributes: [], children: [], origin: Authored(token.span) })
				}
			}
			Declaration | Invalid => {}
		}
		# XML coalesces adjacent character data, including CDATA. Comments and
		# processing instructions remain explicit boundaries in this tree.
		match $new_node {
			Ok({ kind: Text(value), .. }) => {
				last = match $stack.last() {
					Ok(parent) => ($nodes.get(parent) ?? empty_node).children.last()
					Err(_) => $roots.last()
				}
				match last {
					Ok(index) => match $nodes.get(index) {
						Ok({ kind: Text(previous), origin: Authored(span), .. }) => {
							$nodes = $nodes.set(index, empty_node) ?? []
							$nodes = $nodes.set(index, { kind: Text(Str.concat(previous, value)), attributes: [], children: [], origin: Authored({ start: span.start, end: token.span.end }) }) ?? []
							$new_node = Err(Missing)
						}
						_ => {}
					}
					Err(_) => {}
				}
			}
			_ => {}
		}
		match $new_node {
			Ok(new_node) => {
				index = $nodes.len()
				if index >= props.max_nodes {
					return Err(error_at(source, token.span.start, LimitExceeded({ resource: Nodes, max: props.max_nodes, observed: AtLeast(props.max_nodes + 1) })))
				}
				$nodes = $nodes.append(new_node)
				match $stack.last() {
					Ok(parent) => {
						# Move the parent out so appending a child can reuse its list.
						moved = $nodes.replace(parent, empty_node) ?? { list: [], prev: empty_node }
						node = moved.prev
						$nodes = moved.list.set(parent, { ..node, children: node.children.append(index) }) ?? []
					}
					Err(_) => {
						$roots = $roots.append(index)
					}
				}
				if token.kind == Tag and bytes.get(bytes.len() - 2) != Ok('/') {
					$stack = $stack.append(index)
				}
			}
			Err(_) => {}
		}
	}
	Ok({ source, tree: { nodes: $nodes, roots: $roots }, diagnostics: [] })
}

empty_node : MarkupCore.Node
empty_node = { kind: Text(""), attributes: [], children: [], origin: Implied(0) }

error_at : MarkupCore.Source, U64, MarkupCore.Problem -> [InvalidMarkup(MarkupCore.Error)]
error_at = |source, offset, problem| {
	at = (source).position(offset)
	InvalidMarkup(Diagnostic.{ problem: problem, location: Text({ offset, line: at.line, column: at.column }), path: [] })
}

normalize_lines : Str -> Str
normalize_lines = |text| {
	if text.contains("\r") {
		Str.join_with(Str.join_with(text.split_on("\r\n"), "\n").split_on("\r"), "\n")
	} else text
}

# Attribute ranges come from the source, while values and expanded names come
# from the independently validated reader event. This retains declaration order.
source_attributes : MarkupCore.Source, MarkupCore.Span, StartInfo -> List(MarkupCore.Attribute)
source_attributes = |source, span, start| {
	bytes = source.bytes
	var $pos = span.start + 1
	while $pos < span.end and !space(bytes.get($pos) ?? 0) and bytes.get($pos) != Ok('/') and bytes.get($pos) != Ok('>') {
		$pos = $pos + 1
	}
	var $attribute_index = 0
	var $binding_index = 0
	var $attrs = []
	while $pos < span.end {
		while $pos < span.end and space(bytes.get($pos) ?? 0) {
			$pos = $pos + 1
		}
		if bytes.get($pos) == Ok('/') or bytes.get($pos) == Ok('>') {
			break
		}
		begin = $pos
		while $pos < span.end and !space(bytes.get($pos) ?? 0) and bytes.get($pos) != Ok('=') {
			$pos = $pos + 1
		}
		name_end = $pos
		declaration = name_end >= begin + 5 and bytes.get(begin) == Ok('x') and bytes.get(begin + 1) == Ok('m') and bytes.get(begin + 2) == Ok('l') and bytes.get(begin + 3) == Ok('n') and bytes.get(begin + 4) == Ok('s') and (name_end == begin + 5 or bytes.get(begin + 5) == Ok(':'))
		while $pos < span.end and bytes.get($pos) != Ok('=') {
			$pos = $pos + 1
		}
		$pos = $pos + 1
		while $pos < span.end and space(bytes.get($pos) ?? 0) {
			$pos = $pos + 1
		}
		quote = bytes.get($pos) ?? 0
		$pos = $pos + 1
		while $pos < span.end and bytes.get($pos) != Ok(quote) {
			$pos = $pos + 1
		}
		$pos = $pos + 1
		if declaration {
			match start.bindings.get($binding_index) {
				Ok(binding) => {
					$binding_index = $binding_index + 1
					value = match binding.namespace {
						Uri(uri) => uri
						NoNamespace => ""
					}
					(local, prefix) = match binding.prefix {
						Default => ("xmlns", Unprefixed)
						Prefix(p) => (p, Prefix("xmlns"))
					}
					$attrs = $attrs.append({ name: { namespace: Uri("http://www.w3.org/2000/xmlns/"), local, prefix }, value, span: { start: begin, end: $pos } })
				}
				Err(_) => {}
			}
		} else {
			match start.attributes.get($attribute_index) {
				Ok(attribute) => {
					$attribute_index = $attribute_index + 1
					$attrs = $attrs.append({ name: attribute.name, value: attribute.value, span: { start: begin, end: $pos } })
				}
				Err(_) => {}
			}
		}
	}
	$attrs
}

expect {
	parsed = MarkupCore.parse_xml("<?p q?><svg xmlns='http://www.w3.org/2000/svg' x='a&amp;b'><!--hi--><![CDATA[<x>]]><g/></svg>", {})?
	root = (parsed.tree).single_root()?
	node = parsed.tree.nodes.get(root)?
	name_ok = match node.kind {
		Element(name) => name.namespace == Uri(MarkupCore.svg_namespace) and name.local == "svg"
		_ => False
	}
	name_ok and node.attributes.len() == 2 and node.children.len() == 3 and (parsed.tree).text(root) == "<x>" and node.origin == Authored({ start: 7, end: 93 })
}
expect {
	input = "a<g xmlns='urn:x' a='1'/><!--x--><path/>b"
	parsed = MarkupCore.parse_xml_fragment(input, MarkupCore.svg_namespace, {})?
	roots = parsed.tree.roots
	first_element = parsed.tree.nodes.get(roots.get(1)?)?
	last_element = parsed.tree.nodes.get(roots.get(3)?)?
	roots.len() == 5 and first_element.kind == Element({ namespace: Uri("urn:x"), local: "g", prefix: Unprefixed }) and last_element.kind == Element({ namespace: Uri(MarkupCore.svg_namespace), local: "path", prefix: Unprefixed })
}
expect MarkupCore.parse_xml_fragment("", MarkupCore.svg_namespace, {}).map_ok(|parsed| parsed.tree) == Ok({ nodes: [], roots: [] })
expect MarkupCore.parse_xml_fragment("<a><b/></a>", "", { max_depth: 1 }).is_err()
expect MarkupCore.parse_xml_fragment("<a/>", "", { max_depth: 1, max_elements: 1, max_attributes: 0 }).is_ok()
expect MarkupCore.parse_xml_fragment("<a x='1'/>", "", { max_attributes: 0 }).is_err()
expect MarkupCore.parse_xml_fragment("<p:a/>", "", {}) == Err(InvalidMarkup(Diagnostic.{ problem: NamespaceError(UndeclaredPrefix("p")), location: Text({ offset: 0, line: 1, column: 1 }), path: [] }))
expect {
	actual = MarkupCore.parse_xml_fragment("<a>\n<b></a>", "", {}).map_err(|InvalidMarkup(error)| ((Diagnostic.line_column(error.location) ?? { line: 1, column: 1 }).line, (Diagnostic.line_column(error.location) ?? { line: 1, column: 1 }).column))
	actual == Err((2, 4))
}
expect MarkupCore.parse_xml("<a/>", { syntax: HtmlSyntax }).is_err()
expect MarkupCore.parse_xml("<!DOCTYPE a><a/>", {}).is_err()
expect {
	input = "<![CDATA[<a>]]><?p a>b?><!----><a x='>'/>tail"
	source = MarkupCore.Source.from_str(input)
	source.tokens.map(|token| token.kind) == [CData, ProcessingInstruction, Comment, Tag, Text] and Str.from_utf8(source.tokens.fold([], |out, token| out.concat(source.slice(token.span)))) == Ok(input)
}
expect {
	parsed = MarkupCore.parse_xml("<x xmlns:p='urn:p' a='v' p:a='w'/>", {})?
	root = parsed.tree.nodes.get((parsed.tree).single_root()?)?
	root.attributes.map(|a| a.name.local) == ["p", "a", "a"] and root.attributes.map(|a| Str.from_utf8_lossy(parsed.source.slice(a.span))) == ["xmlns:p='urn:p'", "a='v'", "p:a='w'"]
}

expect MarkupCore.parse_xml_fragment("<path/>oops", MarkupCore.svg_namespace, {}).map_ok(|parsed| (parsed.tree).single_root()) == Ok(Err(RootCount(2)))
expect MarkupCore.parse_xml_fragment(" <!--c--><path/><?p q?> ", MarkupCore.svg_namespace, {}).map_ok(|parsed| (parsed.tree).single_root().is_ok()) == Ok(True)

expect MarkupCore.parse_xml("<a><!--c-->text<?p q?></a>", { max_nodes: 3 }).is_err()
expect MarkupCore.parse_xml("<a><!--c-->text<?p q?></a>", { max_nodes: 4 }).is_ok()
expect MarkupCore.parse_xml_fragment("", "", { max_nodes: 0 }).is_ok()
expect MarkupCore.parse_xml_fragment("<!--c-->", "", { max_nodes: 0 }).is_err()
expect MarkupCore.parse_xml_fragment("<a/>", "", { max_depth: 18_446_744_073_709_551_615, max_elements: 18_446_744_073_709_551_615 }).is_ok()

expect {
	parsed = MarkupCore.parse_xml_fragment("<text a=\"x\t y\">a\r\nb<![CDATA[<&]]><!-- comment -->c</text>", MarkupCore.svg_namespace, {})?
	root = parsed.tree.nodes.get((parsed.tree).single_root()?)?
	root.children.map(|index| parsed.tree.nodes.get(index).map_ok(|node| node.kind)) == [Ok(Text("a\nb<&")), Ok(Comment(" comment ")), Ok(Text("c"))]
}

expect {
	input = "<x>é\rα<![CDATA[&amp;\r\nβ]]>&#13;&amp;</x>"
	parsed = MarkupCore.parse_xml(input, {})?
	root = parsed.tree.nodes.get((parsed.tree).single_root()?)?
	child = parsed.tree.nodes.get(root.children.first()?)?
	child.kind == Text("é\nα&amp;\nβ\r&") and child.origin == Authored({ start: 3, end: input.count_utf8_bytes() - 4 })
}

expect MarkupCore.Source.from_str("abc").slice({ start: 9, end: 1 }) == []
expect MarkupCore.Source.from_str("abc").slice({ start: 1, end: 9 }) == ['b', 'c']
expect MarkupCore.parse_xml_fragment("<path/>\u(A0)", MarkupCore.svg_namespace, {}).map_ok(|parsed| (parsed.tree).single_root()) == Ok(Err(RootCount(2)))

expect MarkupCore.parse_xml("<a/>", { max_work_per_byte: 0 }).is_err()
expect MarkupCore.parse_xml_fragment("", "", { max_work_per_byte: 0 }).is_err()
expect MarkupCore.parse_xml_fragment("<a/>", "", { max_work_per_byte: 8 }).is_ok()
expect MarkupCore.parse_xml_fragment("<a/>", "", { max_work_per_byte: 18_446_744_073_709_551_615 }).is_ok()

expect (MarkupCore.Source.from_bytes([255, 13, 10, 65])).position(3) == { line: 2, column: 1 }
expect (MarkupCore.Source.from_bytes([255, 13, 10, 65])).position(999) == { line: 2, column: 2 }

expect MarkupCore.Source.from_tokens([], []).partition_valid()
expect MarkupCore.Source.from_tokens(['a'], [{ kind: Text, span: { start: 0, end: 1 } }]).partition_valid()
expect !MarkupCore.Source.from_tokens(['a'], []).partition_valid()
expect !MarkupCore.Source.from_tokens(['a'], [{ kind: Text, span: { start: 0, end: 0 } }]).partition_valid()
expect !MarkupCore.Source.from_tokens(['a'], [{ kind: Text, span: { start: 1, end: 2 } }]).partition_valid()

expect {
	input = "<é a='A' xmlns:p='urn:p' p:b='B' xmlns='urn:default' c='C' xmlns:q='urn:q' q:d='D'/>"
	parsed = MarkupCore.parse_xml(input, {})?
	attrs = parsed.tree.nodes.first()?.attributes
	attrs.map(|a| (a.name.local, a.value, Str.from_utf8_lossy(parsed.source.slice(a.span)))) == [
		("a", "A", "a='A'"),
		("p", "urn:p", "xmlns:p='urn:p'"),
		("b", "B", "p:b='B'"),
		("xmlns", "urn:default", "xmlns='urn:default'"),
		("c", "C", "c='C'"),
		("q", "urn:q", "xmlns:q='urn:q'"),
		("d", "D", "q:d='D'"),
	]
}
expect {
	parsed = MarkupCore.parse_xml("<x xmlnsfoo='a' xmlns:p='urn:p' p:q='b'/>", {})?
	parsed.tree.nodes.first()?.attributes.map(|a| (a.name.local, a.name.namespace)) == [("xmlnsfoo", NoNamespace), ("p", Uri("http://www.w3.org/2000/xmlns/")), ("q", Uri("urn:p"))]
}

SourceBuild : {
	nodes : List(MarkupCore.Node),
	roots : List(U64),
	stack : List(U64),
	tokens : List(MarkupCore.Token),
	failure : [NoFailure, AttributeFailure(U64), NodeFailure(U64)],
}

parse_xml_fold : Str, Str, U64, U64, U64, Bool, MarkupCore.Props -> Try(MarkupCore.Parsed, [InvalidMarkup(MarkupCore.Error)])
parse_xml_fold = |text, input, prefix, depth, elements, fragment, props| {
	initial = { nodes: [], roots: [], stack: [], tokens: [], failure: NoFailure }
	end = prefix + text.count_utf8_bytes()
	state = XmlNsCore.fold_source(input, { max_depth: depth, max_elements: elements, max_attributes: if (props.max_attributes == 0 and fragment) 1 else props.max_attributes }, initial, |before, event| fold_xml_event(before, event, prefix, end, props)).map_err(|error| located_xml_error(error, text, prefix))?
	source = MarkupCore.Source.from_tokens(text.to_utf8(), state.tokens)
	match state.failure {
		AttributeFailure(offset) => Err(error_at(source, offset, LimitExceeded({ resource: Xml(Attributes), max: props.max_attributes, observed: AtLeast(props.max_attributes + 1) })))
		NodeFailure(offset) => Err(error_at(source, offset, LimitExceeded({ resource: Nodes, max: props.max_nodes, observed: AtLeast(props.max_nodes + 1) })))
		NoFailure => Ok({ source, tree: { nodes: state.nodes, roots: state.roots }, diagnostics: [] })
	}
}

fold_xml_event : SourceBuild, XmlNsCore.SourceEvent, U64, U64, MarkupCore.Props -> SourceBuild
fold_xml_event = |state, event, prefix, source_end, props| {
	(original_span, kind, push) = match event {
		Start(tag) => (tag.span, Tag, !tag.empty)
		End(end_span) => (end_span, Tag, False)
		Text(text) => (text.span, Text, False)
		CData(text) => (text.span, CData, False)
		Comment(comment) => (comment.span, Comment, False)
		ProcessingInstruction(pi) => (pi.span, ProcessingInstruction, False)
		Declaration(span) => (span, ProcessingInstruction, False)
		Gap(span) => (span, Text, False)
	}
	if original_span.start < prefix or original_span.end > source_end {
		return state
	}
	span = { start: original_span.start - prefix, end: original_span.end - prefix }
	var $tokens = state.tokens
	previous = $tokens.last() ?? { kind: Invalid, span: { start: 0, end: 0 } }
	if kind == Text and previous.kind == Text and previous.span.end == span.start {
		$tokens = $tokens.set($tokens.len() - 1, { kind: Text, span: { start: previous.span.start, end: span.end } }) ?? []
	} else {
		$tokens = $tokens.append({ kind, span })
	}
	next = { ..state, tokens: $tokens }
	if next.failure != NoFailure {
		return next
	}
	var $new_node = Err(Missing)
	match event {
		Start(tag) => {
			attrs = shifted_source_attributes(tag.attributes, prefix)
			if attrs.len() > props.max_attributes {
				return { ..next, failure: AttributeFailure(span.start) }
			}
			$new_node = Ok({ kind: Element(tag.name), attributes: attrs, children: [], origin: Authored(span) })
		}
		End(_) => {
			match next.stack.last() {
				Ok(index) => {
					node = next.nodes.get(index) ?? empty_node
					start = match node.origin {
						Authored(origin) => origin.start
						Implied(at) => at
						Cloned(copy) => copy.source.start
					}
					return { ..next, stack: next.stack.drop_last(1), nodes: next.nodes.set(index, { ..node, origin: Authored({ start, end: span.end }) }) ?? [] }
				}
				Err(_) => return next
			}
		}
		Text(text) | CData(text) => {
			if text.value != "" {
				$new_node = Ok({ kind: Text(text.value), attributes: [], children: [], origin: Authored(span) })
			}
		}
		Comment(comment) => {
			$new_node = Ok({ kind: Comment(comment.value), attributes: [], children: [], origin: Authored(span) })
		}
		ProcessingInstruction(pi) => {
			$new_node = Ok({ kind: ProcessingInstruction({ target: pi.target, data: pi.data }), attributes: [], children: [], origin: Authored(span) })
		}
		Declaration(_) | Gap(_) => {}
	}
	match $new_node {
		Ok({ kind: Text(value), .. }) => {
			last = match next.stack.last() {
				Ok(parent) => (next.nodes.get(parent) ?? empty_node).children.last()
				Err(_) => next.roots.last()
			}
			match last {
				Ok(index) => match next.nodes.get(index) {
					Ok({ kind: Text(before), origin: Authored(origin), .. }) => {
						moved = next.nodes.replace(index, empty_node) ?? { list: [], prev: empty_node }
						return { ..next, nodes: moved.list.set(index, { kind: Text(Str.concat(before, value)), attributes: [], children: [], origin: Authored({ start: origin.start, end: span.end }) }) ?? [] }
					}
					_ => {}
				}
				Err(_) => {}
			}
		}
		_ => {}
	}
	match $new_node {
		Err(_) => next
		Ok(node) => {
			index = next.nodes.len()
			if index >= props.max_nodes {
				return { ..next, failure: NodeFailure(span.start) }
			}
			var $nodes = next.nodes.append(node)
			var $roots = next.roots
			match next.stack.last() {
				Ok(parent) => {
					moved = $nodes.replace(parent, empty_node) ?? { list: [], prev: empty_node }
					previous_node = moved.prev
					$nodes = moved.list.set(parent, { ..previous_node, children: previous_node.children.append(index) }) ?? []
				}
				Err(_) => {
					$roots = $roots.append(index)
				}
			}
			stack = if (push) next.stack.append(index) else next.stack
			{ ..next, nodes: $nodes, roots: $roots, stack }
		}
	}
}

expect {
	["<", "</", "</nootg", "</a>", "<a/>", "<!bad>", "<?xml?>", "<a/>tail", "<a/><!--bad", "<a>x<!--bad-- ></a>", "<?xml version='1.0'?><a/>", "\u(FEFF)\r\n<!--p--><a>t<![CDATA[c]]>&amp;</a><?p d?>"].all(
		|input| MarkupCore.parse_xml(input, {}) == MarkupCore.parse_xml(input, { max_work_per_byte: 15 }),
	)
}

expect {
	input = "<a x='1'><p:q/></a>"
	MarkupCore.parse_xml(input, { max_nodes: 0 }) == MarkupCore.parse_xml(input, { max_nodes: 0, max_work_per_byte: 15 }) and MarkupCore.parse_xml_fragment(input, "", { max_attributes: 0 }) == MarkupCore.parse_xml_fragment(input, "", { max_attributes: 0, max_work_per_byte: 15 })
}

expect {
	["", "a", "ab", "&", "<", "</", " ", "\r\n", "é", "<!--c--><x xmlns:p='urn:p' a='1' p:b='2'><![CDATA[&amp;]]></x>"].all(
		|input| MarkupCore.parse_xml_fragment(input, "urn:context", {}) == MarkupCore.parse_xml_fragment(input, "urn:context", { max_work_per_byte: 15 }),
	)
}

shifted_source_attributes : List(XmlNsCore.SourceAttribute), U64 -> List(MarkupCore.Attribute)
shifted_source_attributes = |attributes, prefix| {
	# Keep the fresh indexed output: a same-layout map makes the event
	# callback borrow its entire arena state on the supported compiler.
	var $out = List.with_capacity(attributes.len())
	var $index = 0.U64
	while $index < attributes.len() {
		attribute = attributes.get($index) ?? crash "invalid attribute index"
		$out = $out.append({ name: attribute.name, value: attribute.value, span: { start: attribute.span.start - prefix, end: attribute.span.end - prefix } })
		$index = $index + 1
	}
	$out
}

parse_xml_direct : Str, Str, U64, U64, U64, Bool, MarkupCore.Props -> Try(MarkupCore.Parsed, [Fallback])
parse_xml_direct = |text, input, prefix, maximum_depth, maximum_elements, fragment, props| {
	bytes = input.to_utf8()
	maximum_attributes = if props.max_attributes == 0 and fragment {
		1
	} else props.max_attributes
	source_end = prefix + text.count_utf8_bytes()
	var $pos = 0.U64
	while $pos < bytes.len() and space(bytes.get($pos) ?? 0) {
		$pos = $pos + 1
	}
	root_start = $pos
	if bytes.get(root_start) != Ok('<') or bytes.get(root_start + 1) == Ok('!') or bytes.get(root_start + 1) == Ok('?') or bytes.get(root_start + 1) == Ok('/') or !XmlCore.SourceLex.allows(maximum_depth, maximum_elements, 0, 0) {
		return Err(Fallback)
	}
	root_tag = XmlCore.SourceLex.read_start(input, bytes, root_start, maximum_attributes)?
	root_name_end = root_start + 1 + root_tag.name.count_utf8_bytes()

	# Markers can cause harmless false positives, but make late unsupported
	# scope/comment/PI constructs fall back before allocating a partial arena.
	tail = input.drop_first_bytes(root_tag.pos) ?? ""
	if tail.contains("xmlns") or tail.contains("<!") or tail.contains("<?") {
		return Err(Fallback)
	}
	resolved_root = XmlNsCore.StableSourceScope.begin(root_tag.name, root_tag.attributes, root_tag.attribute_spans)?
	stable_scope = resolved_root.scope
	var $nodes = []
	var $roots = []
	var $stack = []
	var $tokens = []
	if !fragment {
		if root_start > 0 {
			$tokens = $tokens.append({ kind: Text, span: { start: 0, end: root_start } })
		}
		if props.max_nodes == 0 or resolved_root.attributes.len() > props.max_attributes {
			return Err(Fallback)
		}
		root_span = { start: root_start, end: root_tag.pos }
		$tokens = $tokens.append({ kind: Tag, span: root_span })
		$nodes = $nodes.append({ kind: Element(resolved_root.name), attributes: shifted_source_attributes(resolved_root.attributes, 0), children: [], origin: Authored(root_span) })
		$roots = $roots.append(0)
		if !root_tag.empty {
			$stack = $stack.append(0)
		}
	}
	var $open = if root_tag.empty {
		[]
	} else [{ start: root_start + 1, end: root_name_end }]
	var $elements = 1.U64
	$pos = root_tag.pos
	while $pos < bytes.len() {
		start = $pos
		leading = bytes.get(start) ?? 0
		following = bytes.get(start + 1) ?? 0
		var $new_node = Err(Missing)
		var $push = False
		var $kind = Text
		if $open.is_empty() {
			if !space(leading) {
				return Err(Fallback)
			}
			while $pos < bytes.len() and space(bytes.get($pos) ?? 0) {
				$pos = $pos + 1
			}
		} else if leading == '<' and following == '/' {
			closed_tag = XmlCore.SourceLex.read_end(input, bytes, start, $open.last() ?? { start: 0, end: 0 })?
			$pos = closed_tag.pos
			$open = $open.drop_last(1)
			$kind = Tag
			if start >= prefix and $pos <= source_end {
				match $stack.last() {
					Ok(index) => {
						begin = match ($nodes.get(index) ?? empty_node).origin {
							Authored(span) => span.start
							_ => return Err(Fallback)
						}
						end = $pos - prefix
						$nodes = $nodes.update(index, |previous_node| { ..previous_node, origin: Authored({ start: begin, end }) }) ?? []
						$stack = $stack.drop_last(1)
					}
					Err(_) => return Err(Fallback)
				}
			}
		} else if leading == '<' {
			if following == '!' or following == '?' or !XmlCore.SourceLex.allows(maximum_depth, maximum_elements, $open.len(), $elements) {
				return Err(Fallback)
			}
			tag = stable_scope.read_tag(input, bytes, start, maximum_attributes, prefix)?
			name_end = tag.name_end
			resolved = { name: tag.name, attributes: tag.attributes }
			$pos = tag.pos
			$elements = $elements + 1
			if resolved.attributes.len() > props.max_attributes {
				return Err(Fallback)
			}
			if !tag.empty {
				$open = $open.append({ start: start + 1, end: name_end })
				$push = True
			}
			$kind = Tag
			$new_node = Ok({ kind: Element(resolved.name), attributes: resolved.attributes, children: [], origin: Authored({ start: start - prefix, end: $pos - prefix }) })
		} else {
			parsed_text = XmlCore.SourceLex.read_text(input, bytes, start)?
			$pos = parsed_text.pos
			if parsed_text.val != "" {
				$new_node = Ok({ kind: Text(parsed_text.val), attributes: [], children: [], origin: Authored({ start: start - prefix, end: $pos - prefix }) })
			}
		}
		if start >= prefix and $pos <= source_end {
			span = { start: start - prefix, end: $pos - prefix }
			previous = $tokens.last() ?? { kind: Invalid, span: { start: 0, end: 0 } }
			if $kind == Text and previous.kind == Text and previous.span.end == span.start {
				$tokens = $tokens.set($tokens.len() - 1, { kind: Text, span: { start: previous.span.start, end: span.end } }) ?? []
			} else {
				if $tokens.len() == 128 {
					reserved = MarkupCore.reserve_tree($nodes, $tokens, bytes, start, props.max_nodes)
					$nodes = reserved.nodes
					$tokens = reserved.tokens
				}
				$tokens = $tokens.append({ kind: $kind, span })
			}
			match $new_node {
				Err(_) => {}
				Ok(node) => {
					index = $nodes.len()
					if index >= props.max_nodes {
						return Err(Fallback)
					}
					$nodes = $nodes.append(node)
					match $stack.last() {
						Ok(parent) => {
							$nodes = $nodes.update(parent, |previous_node| { ..previous_node, children: previous_node.children.append(index) }) ?? []
						}
						Err(_) => {
							$roots = $roots.append(index)
						}
					}
					if $push {
						$stack = $stack.append(index)
					}
				}
			}
		}
	}
	if !$open.is_empty() {
		return Err(Fallback)
	}
	Ok(MarkupCore.direct_result(text.to_utf8(), $tokens, $nodes, $roots))
}

expect {
	["<r><n/></bad>", "<r><n></bad></r>", "<r><n a='bad></r>", "<r><n>&#0;</n></r>", "<r><n>\u(0001)</n></r>", "<é:r xmlns:é='urn:é'><é:n/></é:r   > \r\n", "<r><r></r>"].all(
		|input| MarkupCore.parse_xml(input, {}) == MarkupCore.parse_xml(input, { max_work_per_byte: 15 }),
	)
}
expect {
	["<n></bad>", "<n a='bad>", "<n>&#0;</n>", "text<n/>tail"].all(
		|input| MarkupCore.parse_xml_fragment(input, "urn:context", {}) == MarkupCore.parse_xml_fragment(input, "urn:context", { max_work_per_byte: 15 }),
	)
}

# Compare with the event reader across the reservation boundary, including
# misleading brackets in attribute values and exact node-limit failures.
expect {
	[41.U64, 43, 97].all(
		|n| {
			input = "<r>${Str.repeat("<n a='>'>x</n>", n)}</r>"
			[2 * n, 2 * n + 1].all(
				|limit| MarkupCore.parse_xml(input, { max_nodes: limit }) == MarkupCore.parse_xml(input, { max_nodes: limit, max_work_per_byte: 15 }),
			)
		},
	)
}
