import DiagnosticOwnership
import Diagnostic as DiagnosticCore
import YamlSource
import YamlScalar
import Parser

## A practical YAML configuration parser.
##
## This module implements a YAML 1.2 subset aimed at configuration files and
## Markdown frontmatter. It supports a single document (optionally between
## `---` and `...` markers), block mappings and sequences (including compact and
## indentless sequences), single-line flow collections, comments, literal and
## folded block scalars, single-line quoted scalars with all YAML escapes, and
## plain scalars resolved with the YAML 1.2 core schema (null, booleans, decimal,
## octal and hexadecimal integers, floats, `.inf` and `.nan`).
##
## Mapping keys are their source text, so `1` and `01` are different keys.
## Nesting is limited to 100 levels. Anchors, aliases, tags, directives,
## complex keys, multi-line flow collections, multi-line quoted or plain
## scalars, and multi-document streams are rejected with a parse error rather
## than misread.
##
## For source-preserving syntax highlighting, [Yaml.tokenize_str] and
## [Yaml.tokenize_bytes] return original byte spans and diagnostics even for
## incomplete snippets. [Yaml.highlight_category] provides theme categories.
##
## There are two ways to read a document:
##
## - [Yaml.decode_str] reads it straight into your own record, list, dict or tuple
##   type, which the compiler infers from how the result is used;
## - [Yaml.parse_str] returns a `Yaml` tree, which [Yaml.get], [Yaml.at],
##   [Yaml.get_path] and the `as_` helpers make easy to explore.
##
## A `Yaml` tree value is one of:
##
## - `Null` for `null`, `~`, an empty value or an empty document;
## - `Bool`, `Int` (an `I64`; larger integers are an error) and `Float` for
##   plain scalars the core schema resolves;
## - `Text` for quoted scalars, block scalars and any other plain scalar;
## - `Sequence` and `Mapping` for collections. Mapping entries keep their source
##   order, and a duplicate key is an error.
Yaml := [
	Null,
	Bool(Bool),
	Int(I64),
	Float(F64),
	Text(Str),
	Sequence(List(Yaml)),
	Mapping(List({ key : Str, value : Yaml })),
].{

	## The value shape required by a type-directed decoder.
	Expected : [StringValue, BooleanValue, TagName, SequenceValue, SequenceLength(U64), MappingKey, MappingValue, IntegerValue, NumberValue]

	## The authored value shape, retaining scalar and key text.
	Actual : [SequenceValue, MappingValue, MappingKey(Str), QuotedScalar(Str), PlainScalar(Str), NullValue]

	## Numeric destination used when an authored value cannot fit.
	NumericType : [U8, I8, U16, I16, U32, I32, U64, I64, U128, I128, F32, F64, Dec]

	## The bounded resource reported by a nesting limit failure.
	Resource : [NestingDepth]

	## The rejected syntax, unsupported feature, limit or typed decoding failure.
	Problem : [TypeMismatch({ expected : Expected, actual : Actual }), ExpectedNull, TagPayloadUnsupported, UnknownTag(Str), UnknownKey(Str), WrongSequenceLength({ expected : U64, actual : U64 }), UndecodableValue, MissingRequiredField(Str), LegacyBoolean(Str), ExpectedValue, TabIndentation, IndentedRoot, TrailingContent, UnexpectedEnd, InvalidCharacter(DiagnosticCore.Excerpt), LimitExceeded({ resource : Resource, max : U64, observed : DiagnosticCore.Observed }), UnexpectedIndentation, DuplicateKey(Str), MultilinePlainScalarUnsupported, UnexpectedSequenceIndentation, InvalidBlockHeader, DuplicateChompingIndicator, DuplicateIndentIndicator, UnsupportedBlockHeader, OverindentedLeadingEmptyLines, BlockScalarPlacement, ReferencesUnsupported, DirectivesUnsupported, ComplexKeysUnsupported, InvalidScalarStart(U8), IndicatorBeforeWhitespace, UnexpectedMappingValue, IntegerOutOfRange({ value : Str, target : NumericType }), NumberOutOfRange({ value : Str, target : NumericType }), ExpectedFlowEntry, EmptyKey, InvalidKeyStart(U8), UnclosedQuote(U8), TrailingQuotedContent(U8), UndoubledQuote, InvalidEscape(Str), UnclosedEscape, InvalidHexEscape(U64), SurrogateEscape(U32), InvalidUnicodeEscape(U32), CollectionOnDocumentStart, MultipleDocumentsUnsupported, EmptyFlowItem, UnexpectedClosingBracket, UnexpectedClosingBrace, UnclosedFlowQuote, UnclosedNestedFlowCollection, UnclosedFlowCollection]

	## One-based location; columns count UTF-8 bytes from the line start.
	Error : DiagnosticCore(Problem)

	## Half-open byte interval in the original source. Offsets count UTF-8 bytes,
	## not characters, and preserve CRLF without normalization.
	Span : { start : U64, end : U64 }

	## Stable lexical kinds; punctuation spelling is available in the source span.
	## Quotes include their delimiters. Block scalar content includes its original
	## indentation and line endings. Whitespace and comments are retained.
	TokenKind : [Whitespace, Comment, PlainScalar, SingleQuotedScalar, DoubleQuotedScalar, MappingValue, SequenceEntry, ExplicitKey, FlowSequenceStart, FlowSequenceEnd, FlowMappingStart, FlowMappingEnd, FlowEntry, BlockScalarHeader, BlockScalarContent, Anchor, Alias, Tag, Directive, DocumentStart, DocumentEnd, Invalid]

	## A lexical mapping-key role, a scalar value, or punctuation/trivia.
	## Roles describe source context, not the validity or decoded type of a node.
	TokenRole : [Key, Value, Other]

	## YAML 1.2 core-schema category of a plain scalar. Quoted and block scalars
	## are `Text`. Numeric classification does not depend on machine integer range.
	ScalarCategory : [Text, Boolean, Null, Number]

	## A nonempty original-source interval. Tokens form a contiguous partition of
	## the entire input: no gaps, overlap, synthetic tokens, or end-of-file token.
	Token : { kind : TokenKind, start : U64, end : U64, role : TokenRole, scalar : ScalarCategory }

	## Lexical problems found while preserving displayable source.
	DiagnosticCode : [UnclosedQuote, InvalidEscape, UnclosedCollection, UnexpectedDelimiter, InvalidIndentation, InvalidBlockHeader, InvalidCharacter, InvalidUtf8, ResourceLimit]

	## A lexical issue located by its original-source byte interval.
	Diagnostic : { code : DiagnosticCode, start : U64, end : U64 }

	## `Complete` means no lexical issue was detected; it does not establish YAML
	## semantic validity. `Recovered` preserves malformed source with diagnostics.
	## `Limited` preserves the input after reaching 256 open flow collections;
	## the remaining bytes become one `Invalid` token with a `ResourceLimit` issue.
	TokenStatus : [Complete, Recovered, Limited]

	## Source retained once, its lossless token partition, and located diagnostics.
	## Tokenization is independent of the semantic parser's supported subset.
	Tokenized : { source : List(U8), tokens : List(Token), diagnostics : List(Diagnostic), status : TokenStatus }

	## Theme-independent categories, usable by HTML, PDF, or terminal renderers.
	HighlightCategory : [Trivia, CommentText, PropertyName, StringText, NumericLiteral, BooleanLiteral, NullLiteral, Symbol, Name, TypeName, InvalidText]

	## Tokenize source text for highlighting, including incomplete YAML snippets.
	## Slicing each token interval from `source` and concatenating them reproduces
	## the input exactly, including comments, whitespace, CRLF, and Unicode.
	## Anchors, aliases, tags, directives and document markers are recognized
	## lexically even when [Yaml.parse_str] rejects the document.
	tokenize_str : Str -> Tokenized
	tokenize_str = YamlSource.tokenize_str

	## Tokenize arbitrary bytes without discarding invalid UTF-8. Diagnostics
	## report malformed encoding; tokens still retain every original byte.
	tokenize_bytes : List(U8) -> Tokenized
	tokenize_bytes = YamlSource.tokenize_bytes

	## Map a token to a theme category without rendering or changing its text.
	## Mapping keys use `PropertyName`; scalar values use their core-schema
	## category. Quoted values and block-scalar scripts remain `StringText`.
	highlight_category : Token -> HighlightCategory
	highlight_category = YamlSource.highlight_category

	## Compare two parsed YAML values structurally.
	is_eq : _

	## Hash a parsed YAML value, so trees can be `Dict` keys or `Set` members.
	to_hash : _

	## Checks for accepted YAML that is commonly mistaken for another value.
	## Set a check to `False` to accept that spelling deliberately.
	Lints := { legacy_booleans : Bool ?? True }

	## Checked tree parsing. Omitted fields use the documented defaults.
	ValidationProps := { source : Str, name : Str ?? "<literal>", lints : Lints ?? {} }

	## Checked type-directed decoding, with the same key conventions as [Yaml.decode_str].
	DecodeValidationProps := {
		source : Str,
		name : Str ?? "<literal>",
		lints : Lints ?? {},
		keys : [SnakeCase, KebabCase, CamelCase] ?? SnakeCase,
		unknown_keys : [Skip, Reject] ?? Skip,
	}

	## Read a quoted YAML tree during compilation, rejecting invalid input and
	## unquoted legacy boolean values such as `yes` and `off`.
	from_quote : Str -> Try(Yaml, [BadQuotedBytes(Str)])
	from_quote = |source| yaml_quote_validate({ source: source })

	## Validate one complete document, reporting its source name and position.
	## Unlike [Yaml.parse_str], this also rejects enabled lint checks. Legacy
	## boolean checks inspect unquoted values, never mapping keys or quoted text.
	validate : ValidationProps -> Try(Yaml, [InvalidYaml(Error)])
	validate = |props| {
		node = validation_tree(props.source, props.name, props.lints)?
		resolve(node).map_err(|InvalidYaml(error)| InvalidYaml(yaml_at_named_source(props.source, props.name, error)))
	}

	## Validate then decode without rendering domain failures as compiler text.
	validate_as : DecodeValidationProps -> Try(a, [InvalidYaml(Error), ..errs])
		where [a.Parseable([InvalidYaml(Error), ..errs])]
	validate_as = |props| {
		node = validation_tree(props.source, props.name, props.lints)?
		A : a
		parse_value = A.parser_for(YamlFormat.{ keys: props.keys, unknown_keys: props.unknown_keys })
		decode_node(parse_value, node).map_err(
			|failure| match failure {
				InvalidYaml(error) => InvalidYaml(yaml_at_named_source(props.source, props.name, error))
				other => other
			},
		)
	}

	## A typed YAML quotation. Access the decoded application value with `.value`.
	Decoded(a) : YamlDecoded(a)

	## Choose syntax alone or additional lint checks. Defaults to syntax alone.
	Props := { validation : [SyntaxOnly, Checked(Lints)] ?? SyntaxOnly }

	## Parse one YAML configuration document from a string.
	##
	## Empty input produces `Null`. Invalid input returns `InvalidYaml` with a
	## one-based line and column. See the module description for the supported subset.
	##
	## ```roc
	## expect Yaml.parse_str("draft: false", {}) == Ok(Mapping([{ key: "draft", value: Bool(False) }]))
	## ```
	parse_str : Str, Props -> Try(Yaml, [InvalidYaml(Error)])
	parse_str = |input, props| {
		node = match props.validation {
			SyntaxOnly => parse_tree(input.to_utf8())
			Checked(lints) => validation_tree(input, "<input>", lints)
		}.map_err(|InvalidYaml(error)| InvalidYaml(yaml_at_source(input, error)))?
		resolve(node).map_err(|InvalidYaml(error)| InvalidYaml(yaml_at_source(input, error)))
	}

	## A [Parser] that reads the rest of its input as one YAML document, for
	## composing YAML with other parsers.
	##
	## It always consumes all input. `ParseError` carries the native YAML problem
	## and the shared location/path envelope; text runners provide original text coordinates.
	##
	## ```roc
	## expect (Yaml.parser({})).parse_str("a: 1") == Ok(Mapping([{ key: "a", value: Int(1) }]))
	## ```
	parser : Props -> Parser(Parser.Utf8.Bytes, Yaml, Problem)
	parser = |props| Parser.custom(
		|bytes| {
			parsed = match parse_tree(bytes) {
				Ok(node) => {
					checks = match props.validation {
						SyntaxOnly => Ok({})
						Checked(lints) => if (lints.legacy_booleans) check_legacy_booleans(node, "<input>") else Ok({})
					}
					match checks {
						Ok(_) => resolve(node)
						Err(failure) => Err(failure)
					}
				}
				Err(problem) => Err(problem)
			}

			match parsed {
				Ok(value) => Ok({ value, rest: [] })
				Err(InvalidYaml(problem)) => {
					location = match problem.location {
						LineColumn(position) => InputOffset(offset_of(bytes, position.line, position.column))
						Text(position) => InputOffset(position.offset)
						other => other
					}
					Err(ParseError({ problem: own_yaml_problem(problem.problem), location, path: DiagnosticOwnership.own_path(problem.path) }))
				}
			}
		},
	)

	## The value stored under `key` in a mapping. Anything else, or a mapping
	## without that key, is `Err(Missing)`.
	##
	## ```roc
	## expect Yaml.parse_str("title: Post", {}).map_ok(|doc| doc.get("title")) == Ok(Ok(Text("Post")))
	## ```
	get : Yaml, Str -> Try(Yaml, [Missing])
	get = |value, key| {
		match value {
			Mapping(entries) => {
				var $found = Err(Missing)
				for entry in entries {
					if entry.key == key {
						$found = Ok(entry.value)
					}
				}
				$found
			}

			_ => Err(Missing)
		}
	}

	## The item at a zero-based `index` of a sequence. Anything else, or an
	## index past the end, is `Err(Missing)`.
	##
	## ```roc
	## expect Yaml.parse_str("[a, b]", {}).map_ok(|doc| doc.at(1)) == Ok(Ok(Text("b")))
	## ```
	at : Yaml, U64 -> Try(Yaml, [Missing])
	at = |value, index| {
		match value {
			Sequence(items) => items.get(index).map_err(|_| Missing)
			_ => Err(Missing)
		}
	}

	## Follow a path of mapping keys and sequence indexes. A segment applied
	## to a sequence must be a decimal index such as `"0"`.
	##
	## ```roc
	## expect {
	##     doc = Yaml.parse_str("jobs:\n  build:\n    steps: [checkout, test]\n", {})?
	##     doc.get_path(["jobs", "build", "steps", "1"]) == Ok(Text("test"))
	## }
	## ```
	get_path : Yaml, List(Str) -> Try(Yaml, [Missing])
	get_path = |value, path| {
		var $current = Ok(value)
		for segment in path {
			$current =
				match $current {
					Ok(Sequence(items)) =>
						match U64.from_str(segment) {
							Ok(index) => items.get(index).map_err(|_| Missing)
							Err(_) => Err(Missing)
						}

					Ok(node) => node.get(segment)
					Err(_) => Err(Missing)
				}
		}
		$current
	}

	## The text of a `Text` value. Other values, including numbers and
	## booleans, are `Err(WrongType)`; use [Yaml.decode_str] to read a plain
	## scalar such as `1.10` as text.
	as_str : Yaml -> Try(Str, [WrongType])
	as_str = |value| {
		match value {
			Text(text) => Ok(text)
			_ => Err(WrongType)
		}
	}

	## The integer of an `Int` value, or `Err(WrongType)`.
	as_i64 : Yaml -> Try(I64, [WrongType])
	as_i64 = |value| {
		match value {
			Int(integer) => Ok(integer)
			_ => Err(WrongType)
		}
	}

	## The boolean of a `Bool` value, or `Err(WrongType)`.
	as_bool : Yaml -> Try(Bool, [WrongType])
	as_bool = |value| {
		match value {
			Bool(boolean) => Ok(boolean)
			_ => Err(WrongType)
		}
	}

	## The items of a `Sequence` value, or `Err(WrongType)`.
	##
	## ```roc
	## expect Yaml.parse_str("[1, 2]", {}).map_ok(|doc| doc.as_list()) == Ok(Ok([Int(1), Int(2)]))
	## ```
	as_list : Yaml -> Try(List(Yaml), [WrongType])
	as_list = |value| {
		match value {
			Sequence(items) => Ok(items)
			_ => Err(WrongType)
		}
	}

	## Render a parsed YAML value in Roc source-like notation for inspection.
	##
	## The output is meant for debugging and test messages, not for writing
	## YAML. Control characters in text and keys are escaped, so the output is
	## always printable on one line.
	##
	## ```roc
	## expect Yaml.to_inspect(Sequence([Int(1), Text("a")])) == "Sequence([Int(1), Text(\"a\")])"
	## ```
	to_inspect : Yaml -> Str
	to_inspect = |value| inspect_yaml(value)

	## Decode one YAML document straight into a Roc type, chosen by type
	## inference.
	##
	## - A mapping decodes into a record (by field name), or a `Dict` with
	##   `Str` or integer keys. Unknown keys are skipped; use [Yaml.decode_str]
	##   with `unknown_keys: Reject` to make them an error.
	## - A sequence decodes into a `List` or, when it has exactly the right
	##   number of items, a tuple.
	## - A scalar is resolved for the type that asks for it, using the YAML 1.2
	##   core schema: `Str` takes any quoted or block scalar and any plain
	##   scalar except a null, so `version: 1.10` stays `"1.10"`; `Bool`, the
	##   integer types, `F32`, `F64` and `Dec` take the matching core-schema
	##   forms; a tag union without payloads takes the tag's name.
	## - A null (`null`, `~` or an empty value) decodes as an empty list,
	##   dict or record, and fills a `Try(_, [Null])` field with `Err(Null)`.
	## - A `Try(_, [Missing])` field is `Err(Missing)` when its key is absent.
	##   Any other absent field fails with `InvalidYaml`, whose problem is
	##   `MissingRequiredField(name)` and whose path identifies that key.
	##
	## Invalid YAML and values that do not fit the type both fail with
	## `InvalidYaml`, at the line and column of the offending value.
	##
	## ```roc
	## Config : { name : Str, version : Str, port : U16, debug : Try(Bool, [Missing]) }
	##
	## expect {
	##     config : Try(Config, [InvalidYaml(Yaml.Error)])
	##     config = Yaml.decode_str("name: app\nversion: 1.10\nport: 8080\n", {})
	##     config == Ok({ name: "app", version: "1.10", port: 8080, debug: Err(Missing) })
	## }
	## ```
	## Decode a complete source using explicit defaulted key conventions.
	decode_str : Str, DecodeProps -> Try(a, [InvalidYaml(Error), ..errs])
		where [a.Parseable([InvalidYaml(Error), ..errs])]
	decode_str = |input, props| {
		A : a
		parse_value = A.parser_for(YamlFormat.{ keys: props.keys, unknown_keys: props.unknown_keys })
		decode_with(parse_value, input)
	}

	## Build a reusable typed parser; its receiver runners consume source input.
	value_parser : DecodeProps -> Parser(Parser.Utf8.Bytes, a, [InvalidYaml(Error), ..errs])
		where [a.Parseable([InvalidYaml(Error), ..errs])]
	value_parser = |props| {
		A : a
		parse_value = A.parser_for(YamlFormat.{ keys: props.keys, unknown_keys: props.unknown_keys })
		Parser.custom(
			|bytes| {
				parsed = match parse_tree(bytes) {
					Ok(node) => decode_node(parse_value, node)
					Err(error) => Err(error)
				}
				match parsed {
					Ok(value) => Ok({ value, rest: [] })
					Err(unowned_failure) => {
						failure = match unowned_failure {
							InvalidYaml(error) => InvalidYaml(own_yaml_error(error))
							other => other
						}
						location = match failure {
							InvalidYaml(error) => match error.location {
								LineColumn(position) => InputOffset(offset_of(bytes, position.line, position.column))
								other => other
							}
							_ => Unavailable(NotRetained)
						}
						path = match failure {
							InvalidYaml(error) => error.path
							_ => []
						}
						Err(ParseError({ problem: failure, location, path }))
					}
				}
			},
		)
	}

	## Choose field naming and handling of unknown keys. Defaults to snake case and skipping unknown keys.
	DecodeProps := { keys : [SnakeCase, KebabCase, CamelCase] ?? SnakeCase, unknown_keys : [Skip, Reject] ?? Skip }

	## Names the requirement that a type can be decoded from YAML, so a
	## generic function can say "YAML-decodable" without naming the format and
	## cursor types:
	##
	## ```roc
	## load : Str -> Try(a, [InvalidYaml(Yaml.Error), ..errs]) where [a.Yaml.Parseable([InvalidYaml(Yaml.Error), ..errs])]
	## load = |text| Yaml.decode_str(text, {})
	## ```
	a.Parseable(errs) :
		where [
			a.parser_for : YamlFormat(errs) -> (Yaml.Cursor -> Try({ value : a, rest : Yaml.Cursor }, errs)),
		]

	## The complete-error-row protocol supplied to custom `parser_for` implementations.
	## Its receiver hooks read builtin values while preserving native and domain failures.
	Format(errors) : YamlFormat(errors)

	## Opaque read position threaded through custom `parser_for` callbacks.
	Cursor :: { events : List(Event), pos : U64 }
}

YamlFormat(errors) :: { keys : [SnakeCase, KebabCase, CamelCase], unknown_keys : [Skip, Reject] }.{

	## Spell a Roc field name as a YAML key, following the decoder's `keys` option.
	rename_field : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Str -> Str
	rename_field = |format, name| {
		match format.keys {
			SnakeCase => name
			KebabCase => Str.join_with(Str.split_on(name, "_"), "-")
			CamelCase => camel_case(name)
		}
	}

	## Read a string: any quoted or block scalar, or a plain scalar other than null.
	parse_str : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : Str, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_str = |_, cursor| {
		widened = {
			scalar = take_scalar(cursor, StringValue)?
			if scalar.plain and is_null_text(scalar.text) {
				fail(scalar.line, scalar.column, TypeMismatch({ expected: StringValue, actual: NullValue }))
			} else {
				Ok({ value: scalar.text, rest: advance_cursor(cursor, 1) })
			}
		}?
		Ok(widened)
	}

	## Read a core-schema boolean such as `true` or `FALSE`.
	parse_bool : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : Bool, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_bool = |_, cursor| {
		widened = {
			scalar = take_scalar(cursor, BooleanValue)?
			value =
				if !scalar.plain {
					return scalar_mismatch(scalar, BooleanValue)
				} else if is_true_text(scalar.text) {
					True
				} else if is_false_text(scalar.text) {
					False
				} else {
					return scalar_mismatch(scalar, BooleanValue)
				}
			Ok({ value, rest: advance_cursor(cursor, 1) })
		}?
		Ok(widened)
	}

	## Read a core-schema integer (decimal, `0o` octal or `0x` hexadecimal) that fits the type.
	parse_u8 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : U8, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_u8 = |_, cursor| {
		widened = {
			decode_integer(cursor, U8, U8.from_str, U128.to_u8_try)
		}?
		Ok(widened)
	}

	## Read a core-schema integer (decimal, `0o` octal or `0x` hexadecimal) that fits the type.
	parse_i8 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : I8, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_i8 = |_, cursor| {
		widened = {
			decode_integer(cursor, I8, I8.from_str, U128.to_i8_try)
		}?
		Ok(widened)
	}

	## Read a core-schema integer (decimal, `0o` octal or `0x` hexadecimal) that fits the type.
	parse_u16 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : U16, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_u16 = |_, cursor| {
		widened = {
			decode_integer(cursor, U16, U16.from_str, U128.to_u16_try)
		}?
		Ok(widened)
	}

	## Read a core-schema integer (decimal, `0o` octal or `0x` hexadecimal) that fits the type.
	parse_i16 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : I16, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_i16 = |_, cursor| {
		widened = {
			decode_integer(cursor, I16, I16.from_str, U128.to_i16_try)
		}?
		Ok(widened)
	}

	## Read a core-schema integer (decimal, `0o` octal or `0x` hexadecimal) that fits the type.
	parse_u32 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : U32, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_u32 = |_, cursor| {
		widened = {
			decode_integer(cursor, U32, U32.from_str, U128.to_u32_try)
		}?
		Ok(widened)
	}

	## Read a core-schema integer (decimal, `0o` octal or `0x` hexadecimal) that fits the type.
	parse_i32 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : I32, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_i32 = |_, cursor| {
		widened = {
			decode_integer(cursor, I32, I32.from_str, U128.to_i32_try)
		}?
		Ok(widened)
	}

	## Read a core-schema integer (decimal, `0o` octal or `0x` hexadecimal) that fits the type.
	parse_u64 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : U64, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_u64 = |_, cursor| {
		widened = {
			decode_integer(cursor, U64, U64.from_str, U128.to_u64_try)
		}?
		Ok(widened)
	}

	## Read a core-schema integer (decimal, `0o` octal or `0x` hexadecimal) that fits the type.
	parse_i64 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : I64, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_i64 = |_, cursor| {
		widened = {
			decode_integer(cursor, I64, I64.from_str, U128.to_i64_try)
		}?
		Ok(widened)
	}

	## Read a core-schema integer (decimal, `0o` octal or `0x` hexadecimal) that fits the type.
	parse_u128 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : U128, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_u128 = |_, cursor| {
		widened = {
			decode_integer(cursor, U128, U128.from_str, |n| Ok(n))
		}?
		Ok(widened)
	}

	## Read a core-schema integer (decimal, `0o` octal or `0x` hexadecimal) that fits the type.
	parse_i128 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : I128, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_i128 = |_, cursor| {
		widened = {
			decode_integer(cursor, I128, I128.from_str, U128.to_i128_try)
		}?
		Ok(widened)
	}

	## Read a core-schema integer or float; `.inf` and `.nan` only where the type has them.
	parse_dec : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : Dec, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_dec = |_, cursor| {
		widened = {
			decode_float(cursor, Dec, Dec.from_str, |_| Err(NotFinite))
		}?
		Ok(widened)
	}

	## Read a core-schema integer or float; `.inf` and `.nan` only where the type has them.
	parse_f32 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : F32, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_f32 = |_, cursor| {
		widened = {
			decode_float(cursor, F32, F32.from_str, special_f32)
		}?
		Ok(widened)
	}

	## Read a core-schema integer or float; `.inf` and `.nan` only where the type has them.
	parse_f64 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : F64, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_f64 = |_, cursor| {
		widened = {
			decode_float(cursor, F64, F64.from_str, special_f64)
		}?
		Ok(widened)
	}

	## Succeeds only on a null, so a `Try(_, [Null])` field falls back to
	## its value parser otherwise.
	parse_null : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try(Yaml.Cursor, [InvalidYaml(Yaml.Error), ..errors])
	parse_null = |_, cursor| {
		widened = {
			event = current_event(cursor)?
			match event.kind {
				Plain(text) if is_null_text(text) => Ok(advance_cursor(cursor, 1))
				_ => fail(event.line, event.column, ExpectedNull)
			}
		}?
		Ok(widened)
	}

	## Report a required field absent from the input.
	missing_field : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Str -> [InvalidYaml(Yaml.Error), ..errors]
	missing_field = |_, name| InvalidYaml({ problem: MissingRequiredField(name), location: Unavailable(NotRetained), path: [Key(name)] })

	## Read a tag without payloads from a scalar holding its name.
	parse_tag_union : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Encoding.ParseTagUnionSpec(a, YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor, [InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : a, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_tag_union = |format, spec, cursor| {
		scalar = take_scalar(cursor, TagName)?
		Encoding.ParseTagUnionSpec.parse(
			spec,
			{
				tag: scalar.text,
				encoding: format,
				state: advance_cursor(cursor, 1),
				start_payloads: |state, count|
					if count == 0 {
						Ok(state)
					} else {
						fail(scalar.line, scalar.column, TagPayloadUnsupported)
					},
				next_payload: |state, _, _| Ok(state),
				finish_payloads: |state, _| Ok(state),
				missing: InvalidYaml({ problem: UnknownTag(scalar.text), location: LineColumn({ line: scalar.line, column: scalar.column }), path: [] }),
			},
		)
	}

	## Start a list at a sequence (or a null, as an empty list); sequences are always counted.
	parse_list_start : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try([Counted({ len : U64, rest : Yaml.Cursor }), Uncounted(Yaml.Cursor)], [InvalidYaml(Yaml.Error), ..errors])
	parse_list_start = |_, cursor| {
		widened = {
			event = current_event(cursor)?
			match event.kind {
				SeqStart({ len, size: _ }) => Ok(Counted({ len, rest: advance_cursor(cursor, 1) }))
				Plain(text) if is_null_text(text) => Ok(Counted({ len: 0, rest: advance_cursor(cursor, 1) }))
				_ => mismatch(event, SequenceValue)
			}
		}?
		Ok(widened)
	}

	## Sequences are always counted, so the driver never asks for the next item.
	parse_list_next : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try([Item(Yaml.Cursor), Done(Yaml.Cursor)], [InvalidYaml(Yaml.Error), ..errors])
	parse_list_next = |_, cursor| {
		widened = {
			Ok(Done(cursor))
		}?
		Ok(widened)
	}

	## Protocol step that counted YAML collections never need; it does nothing.
	parse_list_after_item : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try([Continue(Yaml.Cursor), Done(Yaml.Cursor)], [InvalidYaml(Yaml.Error), ..errors])
	parse_list_after_item = |_, cursor| {
		widened = {
			Ok(Done(cursor))
		}?
		Ok(widened)
	}

	## Tuple protocol step; a tuple needs a sequence of exactly its length.
	parse_tuple_start : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor, U64 -> Try(Yaml.Cursor, [InvalidYaml(Yaml.Error), ..errors])
	parse_tuple_start = |_, cursor, expected| {
		widened = {
			event = current_event(cursor)?
			match event.kind {
				SeqStart({ len, size: _ }) if len == expected => Ok(advance_cursor(cursor, 1))
				SeqStart({ len, size: _ }) => fail(event.line, event.column, WrongSequenceLength({ expected, actual: len }))
				_ => mismatch(event, SequenceLength(expected))
			}
		}?
		Ok(widened)
	}

	## Tuple protocol step; a tuple needs a sequence of exactly its length.
	parse_tuple_next : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor, U64, U64 -> Try(Yaml.Cursor, [InvalidYaml(Yaml.Error), ..errors])
	parse_tuple_next = |_, cursor, _, _| {
		widened = {
			Ok(cursor)
		}?
		Ok(widened)
	}

	## Tuple protocol step; a tuple needs a sequence of exactly its length.
	parse_tuple_end : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor, U64 -> Try(Yaml.Cursor, [InvalidYaml(Yaml.Error), ..errors])
	parse_tuple_end = |_, cursor, _| {
		widened = {
			Ok(cursor)
		}?
		Ok(widened)
	}

	## Start a record or dict at a mapping (or a null, as an empty one); mappings are always counted.
	parse_record_start : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try([Counted({ len : U64, rest : Yaml.Cursor }), Uncounted(Yaml.Cursor)], [InvalidYaml(Yaml.Error), ..errors])
	parse_record_start = |_, cursor| {
		widened = {
			mapping_start(cursor)
		}?
		Ok(widened)
	}

	## Read the next mapping key for the generated record parser to match.
	parse_record_field : YamlFormat([InvalidYaml(Yaml.Error), ..errors]),
	Encoding.FieldName.FieldNames(_shape),
	Yaml.Cursor -> Try(
		[
			Field({ field : Encoding.FieldName(_shape), rest : Yaml.Cursor }),
			TryField({ name : Str, rest : Yaml.Cursor }),
			TryFieldCaseless({ name : Str, rest : Yaml.Cursor }),
			Continue(Yaml.Cursor),
			Done(Yaml.Cursor),
		],
		[InvalidYaml(Yaml.Error), ..errors],
	)
	parse_record_field = |_, _, cursor| {
		widened = {
			event = current_event(cursor)?
			match event.kind {
				Key(name) => Ok(TryField({ name, rest: advance_cursor(cursor, 1) }))
				_ => mismatch(event, MappingKey)
			}
		}?
		Ok(widened)
	}

	## Mappings are always counted, so the driver never asks whether another
	## field follows.
	parse_record_after_field : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try([Continue(Yaml.Cursor), Done(Yaml.Cursor)], [InvalidYaml(Yaml.Error), ..errors])
	parse_record_after_field = |_, cursor| {
		widened = {
			Ok(Done(cursor))
		}?
		Ok(widened)
	}

	## Skip the value of a key the record lacks, or reject it when `unknown_keys` is `Reject`.
	skip_record_field : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try(Yaml.Cursor, [InvalidYaml(Yaml.Error), ..errors])
	skip_record_field = |format, cursor| {
		widened = {
			match format.unknown_keys {
				Skip => Ok(skip_value(cursor))
				Reject => {
					previous = if (cursor.pos == 0) Err(NoPrevious) else cursor.events.get(cursor.pos - 1).map_err(|_| NoPrevious)
					match previous {
						Ok(key) => match key.kind {
							Key(name) => fail(key.line, key.column, UnknownKey(name))
							_ => mismatch(key, MappingKey)
						}
						Err(_) => Err(InvalidYaml({ problem: UnexpectedEnd, location: Unavailable(NotRetained), path: [] }))
					}
				}
			}
		}?
		Ok(widened)
	}

	## Start a record or dict at a mapping (or a null, as an empty one); mappings are always counted.
	parse_dict_start : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try([Counted({ len : U64, rest : Yaml.Cursor }), Uncounted(Yaml.Cursor)], [InvalidYaml(Yaml.Error), ..errors])
	parse_dict_start = |_, cursor| {
		widened = {
			mapping_start(cursor)
		}?
		Ok(widened)
	}

	## Protocol step that counted YAML collections never need; it does nothing.
	parse_dict_next : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try([Entry(Yaml.Cursor), Done(Yaml.Cursor)], [InvalidYaml(Yaml.Error), ..errors])
	parse_dict_next = |_, cursor| {
		widened = {
			Ok(Done(cursor))
		}?
		Ok(widened)
	}

	## Protocol step that counted YAML collections never need; it does nothing.
	parse_dict_after_key : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try(Yaml.Cursor, [InvalidYaml(Yaml.Error), ..errors])
	parse_dict_after_key = |_, cursor| {
		widened = {
			Ok(cursor)
		}?
		Ok(widened)
	}

	## Protocol step that counted YAML collections never need; it does nothing.
	parse_dict_after_entry : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try([Continue(Yaml.Cursor), Done(Yaml.Cursor)], [InvalidYaml(Yaml.Error), ..errors])
	parse_dict_after_entry = |_, cursor| {
		widened = {
			Ok(Done(cursor))
		}?
		Ok(widened)
	}

	## The error for a value the generated parser cannot use.
	invalid_value : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> [InvalidYaml(Yaml.Error), ..errors]
	invalid_value = |_, cursor| {
		location = match cursor.events.get(cursor.pos) {
			Ok(event) => LineColumn({ line: event.line, column: event.column })
			Err(_) => Unavailable(NotRetained)
		}
		InvalidYaml({ problem: UndecodableValue, location, path: [] })
	}

	## Read a mapping key as a `Dict` key.
	parse_key_str : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : Str, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_key_str = |_, cursor| {
		widened = {
			key = take_key(cursor)?
			Ok({ value: key.text, rest: advance_cursor(cursor, 1) })
		}?
		Ok(widened)
	}

	## Read a mapping key as a `Dict` key.
	parse_key_u8 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : U8, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_key_u8 = |_, cursor| {
		widened = {
			decode_integer(cursor, U8, U8.from_str, U128.to_u8_try)
		}?
		Ok(widened)
	}

	## Read a mapping key as a `Dict` key.
	parse_key_i8 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : I8, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_key_i8 = |_, cursor| {
		widened = {
			decode_integer(cursor, I8, I8.from_str, U128.to_i8_try)
		}?
		Ok(widened)
	}

	## Read a mapping key as a `Dict` key.
	parse_key_u16 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : U16, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_key_u16 = |_, cursor| {
		widened = {
			decode_integer(cursor, U16, U16.from_str, U128.to_u16_try)
		}?
		Ok(widened)
	}

	## Read a mapping key as a `Dict` key.
	parse_key_i16 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : I16, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_key_i16 = |_, cursor| {
		widened = {
			decode_integer(cursor, I16, I16.from_str, U128.to_i16_try)
		}?
		Ok(widened)
	}

	## Read a mapping key as a `Dict` key.
	parse_key_u32 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : U32, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_key_u32 = |_, cursor| {
		widened = {
			decode_integer(cursor, U32, U32.from_str, U128.to_u32_try)
		}?
		Ok(widened)
	}

	## Read a mapping key as a `Dict` key.
	parse_key_i32 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : I32, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_key_i32 = |_, cursor| {
		widened = {
			decode_integer(cursor, I32, I32.from_str, U128.to_i32_try)
		}?
		Ok(widened)
	}

	## Read a mapping key as a `Dict` key.
	parse_key_u64 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : U64, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_key_u64 = |_, cursor| {
		widened = {
			decode_integer(cursor, U64, U64.from_str, U128.to_u64_try)
		}?
		Ok(widened)
	}

	## Read a mapping key as a `Dict` key.
	parse_key_i64 : YamlFormat([InvalidYaml(Yaml.Error), ..errors]), Yaml.Cursor -> Try({ value : I64, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errors])
	parse_key_i64 = |_, cursor| {
		widened = {
			decode_integer(cursor, I64, I64.from_str, U128.to_i64_try)
		}?
		Ok(widened)
	}

}

YamlDecoded(a) := { value : a }.{

	## Decode quoted source with the defaults of [Yaml.validate_as].
	from_quote : Str -> Try(Yaml.Decoded(a), [BadQuotedBytes(Str)])
		where [a.Yaml.Parseable([InvalidYaml(Yaml.Error), ..errs])]
	from_quote = |source| yaml_quote_validate_as({ source: source }).map_ok(|value| Yaml.Decoded.{ value })
}

## One step of a flattened document. A collection start records its item
## count and how many events its contents span, so skipping it is O(1).
Event : { line : U64, column : U64, kind : [Plain(Str), Quoted(Str), Key(Str), SeqStart({ len : U64, size : U64 }), MapStart({ len : U64, size : U64 })] }

## A parsed document before plain scalars are resolved. Keeping them as text
## lets [Yaml.decode_str] resolve each one for the type that reads it.
Node := { line : U64, column : U64, kind : [Plain(Str), Quoted(Str), Seq(List(Node)), Map(List(NodeEntry))] }

NodeEntry : { key : Str, line : U64, column : U64, value : Node }

null_node : U64, U64 -> Node
null_node = |line, column| Node.{ line, column, kind: Plain("") }

## Parse a document into a tree of unresolved nodes.
parse_tree : Parser.Utf8.Bytes -> Try(Node, [InvalidYaml(Yaml.Error)])
parse_tree = |input| {
	bytes = check_printable(drop_byte_order_mark(input))?
	{ raw_lines, clean } = split_lines(bytes)
	lines = prepare_lines(clean)?
	start = { lines, at: 0, head: Err(NoHead) }

	match peek(start) {
		Err(_) => Ok(null_node(1, 1))

		Ok(first) if first.tab =>
			fail(first.number, first.indent + 1, TabIndentation)

		Ok(first) if first.indent != 0 =>
			fail(first.number, 1, IndentedRoot)

		Ok(first) => {
			parsed = parse_node(start, first.indent, 0, raw_lines)?

			match peek(parsed.input) {
				Err(_) => Ok(parsed.node)

				Ok(leftover) =>
					fail(leftover.number, leftover.indent + 1, TrailingContent)
			}
		}
	}
}

## Resolve every plain scalar with the YAML 1.2 core schema.
resolve : Node -> Try(Yaml, [InvalidYaml(Yaml.Error)])
resolve = |node| {
	match node.kind {
		Plain(text) => resolve_plain(text, node.line, node.column)
		Quoted(text) => Ok(Text(text))

		Seq(items) => {
			var $values = List.with_capacity(items.len())
			for item in items {
				$values = $values.append(resolve(item)?)
			}
			Ok(Sequence($values))
		}

		Map(entries) => {
			var $resolved = List.with_capacity(entries.len())
			for entry in entries {
				$resolved = $resolved.append({ key: entry.key, value: resolve(entry.value)? })
			}
			Ok(Mapping($resolved))
		}
	}
}

## Flatten a tree into decoding events, in document order.
flatten : Node, List(Event) -> List(Event)
flatten = |node, events| {
	match node.kind {
		Plain(text) => events.append({ line: node.line, column: node.column, kind: Plain(text) })
		Quoted(text) => events.append({ line: node.line, column: node.column, kind: Quoted(text) })

		Seq(items) => {
			start = events.len()
			var $events = events.append({ line: node.line, column: node.column, kind: SeqStart({ len: items.len(), size: 0 }) })
			for item in items {
				$events = flatten(item, $events)
			}
			size = $events.len() - start - 1
			$events.set(start, { line: node.line, column: node.column, kind: SeqStart({ len: items.len(), size }) }) ?? $events
		}

		Map(entries) => {
			start = events.len()
			var $events = events.append({ line: node.line, column: node.column, kind: MapStart({ len: entries.len(), size: 0 }) })
			for entry in entries {
				$events = flatten(entry.value, $events.append({ line: entry.line, column: entry.column, kind: Key(entry.key) }))
			}
			size = $events.len() - start - 1
			$events.set(start, { line: node.line, column: node.column, kind: MapStart({ len: entries.len(), size }) }) ?? $events
		}
	}
}

decode_with : (Yaml.Cursor -> Try({ value : a, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errs])), Str -> Try(a, [InvalidYaml(Yaml.Error), ..errs])
decode_with = |parse_value, input| {
	parsed = match parse_tree(input.to_utf8()) {
		Ok(node) => decode_node(parse_value, node)
		Err(error) => Err(error)
	}
	parsed.map_err(
		|failure| match failure {
			InvalidYaml(error) => InvalidYaml(yaml_at_source(input, error))
			other => other
		},
	)
}

decode_node : (Yaml.Cursor -> Try({ value : a, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), ..errs])), Node -> Try(a, [InvalidYaml(Yaml.Error), ..errs])
decode_node = |parse_value, node| {
	events = flatten(node, [])
	parsed = parse_value(Yaml.Cursor.{ events, pos: 0 })?
	Ok(parsed.value)
}

checked_error : Str, Yaml.Error -> [BadQuotedBytes(Str)]
checked_error = |name, problem| match DiagnosticCore.line_column(problem.location) {
	Ok(position) => Parser.Quotation.error({ name, format: "YAML", message: Str.inspect(problem.problem), line: position.line, column: position.column })
	Err(NoTextPosition) => Parser.Quotation.error({ name, format: "YAML", message: Str.inspect(problem.problem) })
}

validation_tree : Str, Str, Yaml.Lints -> Try(Node, [InvalidYaml(Yaml.Error)])
validation_tree = |source, name, lints| {
	node = parse_tree(source.to_utf8()).map_err(|InvalidYaml(error)| InvalidYaml(yaml_at_named_source(source, name, error)))?
	if lints.legacy_booleans {
		check_legacy_booleans(node, name).map_err(|InvalidYaml(error)| InvalidYaml(yaml_at_named_source(source, name, error)))?
	}
	Ok(node)
}

check_legacy_booleans : Node, Str -> Try({}, [InvalidYaml(Yaml.Error)])
check_legacy_booleans = |node, name| {
	match node.kind {
		Plain(text) => {
			lower = text.with_ascii_lowercased()
			if lower == "yes" or lower == "no" or lower == "on" or lower == "off" {
				return Err(InvalidYaml({ problem: LegacyBoolean(text), location: LineColumn({ line: node.line, column: node.column }), path: [Source(name)] }))
			}
		}
		Quoted(_) => {}
		Seq(items) => {
			for item in items {
				check_legacy_booleans(item, name)?
			}
		}
		Map(entries) => {
			for entry in entries {
				check_legacy_booleans(entry.value, name)?
			}
		}
	}
	Ok({})
}

advance_cursor : Yaml.Cursor, U64 -> Yaml.Cursor
advance_cursor = |cursor, count| Yaml.Cursor.{ events: cursor.events, pos: cursor.pos + count }

current_event : Yaml.Cursor -> Try(Event, [InvalidYaml(Yaml.Error)])
current_event = |cursor| {
	match cursor.events.get(cursor.pos) {
		Ok(event) => Ok(event)
		Err(_) => Err(InvalidYaml(DiagnosticCore.{ problem: UnexpectedEnd, location: Unavailable(NotRetained), path: [] }))
	}
}

## Skip the value at the cursor, including everything inside a collection.
skip_value : Yaml.Cursor -> Yaml.Cursor
skip_value = |cursor| {
	match cursor.events.get(cursor.pos) {
		Ok({ kind: SeqStart({ len: _, size }), .. }) | Ok({ kind: MapStart({ len: _, size }), .. }) => advance_cursor(cursor, size + 1)
		_ => advance_cursor(cursor, 1)
	}
}

mapping_start : Yaml.Cursor -> Try([Counted({ len : U64, rest : Yaml.Cursor }), Uncounted(Yaml.Cursor)], [InvalidYaml(Yaml.Error)])
mapping_start = |cursor| {
	event = current_event(cursor)?
	match event.kind {
		MapStart({ len, size: _ }) => Ok(Counted({ len, rest: advance_cursor(cursor, 1) }))
		Plain(text) if is_null_text(text) => Ok(Counted({ len: 0, rest: advance_cursor(cursor, 1) }))
		_ => mismatch(event, MappingValue)
	}
}

Scalar : { text : Str, plain : Bool, line : U64, column : U64 }

take_scalar : Yaml.Cursor, Yaml.Expected -> Try(Scalar, [InvalidYaml(Yaml.Error)])
take_scalar = |cursor, expected| {
	event = current_event(cursor)?
	match event.kind {
		Plain(text) => Ok({ text, plain: True, line: event.line, column: event.column })
		Quoted(text) => Ok({ text, plain: False, line: event.line, column: event.column })
		_ => mismatch(event, expected)
	}
}

## A mapping key, which resolves like a plain scalar for integer dict keys.
take_key : Yaml.Cursor -> Try(Scalar, [InvalidYaml(Yaml.Error)])
take_key = |cursor| {
	event = current_event(cursor)?
	match event.kind {
		Key(text) => Ok({ text, plain: True, line: event.line, column: event.column })
		_ => mismatch(event, MappingKey)
	}
}

mismatch : Event, Yaml.Expected -> Try(_, [InvalidYaml(Yaml.Error)])
mismatch = |event, expected| {
	actual = match event.kind {
		SeqStart(_) => SequenceValue
		MapStart(_) => MappingValue
		Key(text) => MappingKey(text)
		Quoted(text) => QuotedScalar(text)
		Plain(text) if is_null_text(text) => NullValue
		Plain(text) => PlainScalar(text)
	}
	fail(event.line, event.column, TypeMismatch({ expected, actual }))
}

scalar_mismatch : Scalar, Yaml.Expected -> Try(_, [InvalidYaml(Yaml.Error)])
scalar_mismatch = |scalar, expected| {
	kind = if (scalar.plain) Plain(scalar.text) else Quoted(scalar.text)
	mismatch({ line: scalar.line, column: scalar.column, kind }, expected)
}

is_null_text : Str -> Bool
is_null_text = YamlScalar.is_null_text

# Literal matches instead of `[...].contains(text)`, which builds the list of
# strings on every call.
is_true_text : Str -> Bool
is_true_text = YamlScalar.is_true_text

is_false_text : Str -> Bool
is_false_text = YamlScalar.is_false_text

is_infinity_text : Str -> Bool
is_infinity_text = YamlScalar.is_infinity_text

is_negative_infinity_text : Str -> Bool
is_negative_infinity_text = YamlScalar.is_negative_infinity_text

is_nan_text : Str -> Bool
is_nan_text = YamlScalar.is_nan_text

## Read an integer scalar (or integer mapping key) with the core schema's
## decimal, `0o` octal and `0x` hexadecimal forms.
decode_integer : Yaml.Cursor, Yaml.NumericType, (Str -> Try(n, _from_str_err)), (U128 -> Try(n, _range_err)) -> Try({ value : n, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error)])
decode_integer = |cursor, type_name, from_str, from_u128| {
	event = current_event(cursor)?
	scalar =
		match event.kind {
			Key(text) | Plain(text) => { text, plain: True, line: event.line, column: event.column }
			Quoted(text) => { text, plain: False, line: event.line, column: event.column }
			_ => return mismatch(event, IntegerValue)
		}
	bytes = scalar.text.to_utf8()
	parsed =
		if !scalar.plain {
			Err(NotInteger)
		} else if is_decimal_integer(bytes) {
			unsigned = match bytes {
				['+', .. as rest] => bytes_to_str(rest)
				_ => scalar.text
			}
			from_str(unsigned).map_err(|_| OutOfRange)
		} else {
			match bytes {
				['0', 'o', .. as digits] if !digits.is_empty() and digits.all(|b| b >= '0' and b <= '7') =>
					match radix_u128(digits, 8) {
						Ok(n) => from_u128(n).map_err(|_| OutOfRange)
						Err(_) => Err(OutOfRange)
					}

				['0', 'x', .. as digits] if !digits.is_empty() and digits.all(is_hex_digit) =>
					match radix_u128(digits, 16) {
						Ok(n) => from_u128(n).map_err(|_| OutOfRange)
						Err(_) => Err(OutOfRange)
					}

				_ => Err(NotInteger)
			}
		}

	match parsed {
		Ok(value) => Ok({ value, rest: advance_cursor(cursor, 1) })
		Err(OutOfRange) => fail(scalar.line, scalar.column, IntegerOutOfRange({ value: scalar.text, target: type_name }))
		Err(NotInteger) => scalar_mismatch(scalar, IntegerValue)
	}
}

radix_u128 : Parser.Utf8.Bytes, U128 -> Try(U128, [OutOfRange])
radix_u128 = |digits, radix| {
	var $total = 0
	for byte in digits {
		digit =
			if is_digit(byte) {
				U8.to_u128(byte - '0')
			} else if byte >= 'a' {
				U8.to_u128(byte - 'a' + 10)
			} else {
				U8.to_u128(byte - 'A' + 10)
			}
		if $total > (U128.highest - digit) // radix {
			return Err(OutOfRange)
		}
		$total = $total * radix + digit
	}
	Ok($total)
}

## Read a float scalar: any core-schema integer or float, plus `.inf` and
## `.nan` where the target type has them.
decode_float : Yaml.Cursor, Yaml.NumericType, (Str -> Try(n, _from_str_err)), ([Infinity, NegativeInfinity, NaN] -> Try(n, _special_err)) -> Try({ value : n, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error)])
decode_float = |cursor, type_name, from_str, special| {
	scalar = take_scalar(cursor, NumberValue)?
	bytes = scalar.text.to_utf8()
	text = scalar.text
	parsed =
		if !scalar.plain {
			Err(NotNumber)
		} else if is_infinity_text(text) {
			special(Infinity).map_err(|_| OutOfRange)
		} else if is_negative_infinity_text(text) {
			special(NegativeInfinity).map_err(|_| OutOfRange)
		} else if is_nan_text(text) {
			special(NaN).map_err(|_| OutOfRange)
		} else if is_decimal_integer(bytes) {
			from_str(Str.drop_prefix(text, "+")).map_err(|_| OutOfRange)
		} else {
			match core_float_text(bytes) {
				Ok(canonical) => from_str(canonical).map_err(|_| OutOfRange)
				Err(_) => Err(NotNumber)
			}
		}

	match parsed {
		Ok(value) => Ok({ value, rest: advance_cursor(cursor, 1) })
		Err(OutOfRange) => fail(scalar.line, scalar.column, NumberOutOfRange({ value: text, target: type_name }))
		Err(NotNumber) => scalar_mismatch(scalar, NumberValue)
	}
}

special_f64 : [Infinity, NegativeInfinity, NaN] -> Try(F64, [NotFinite])
special_f64 = |special| {
	match special {
		Infinity => Ok(F64.infinity)
		NegativeInfinity => Ok(-F64.infinity)
		NaN => Ok(F64.nan)
	}
}

special_f32 : [Infinity, NegativeInfinity, NaN] -> Try(F32, [NotFinite])
special_f32 = |special| {
	match special {
		Infinity => Ok(F32.infinity)
		NegativeInfinity => Ok(-F32.infinity)
		NaN => Ok(F32.nan)
	}
}

camel_case : Str -> Str
camel_case = |name| {
	var $out = []
	var $upper = False
	for byte in name.to_utf8() {
		if byte == '_' {
			$upper = !$out.is_empty()
		} else if $upper and byte >= 'a' and byte <= 'z' {
			$out = $out.append(byte - 32)
			$upper = False
		} else {
			$out = $out.append(byte)
			$upper = False
		}
	}
	bytes_to_str($out)
}

## The byte offset of a one-based line and (byte) column in `bytes`. A byte
## order mark comes before the first line.
offset_of : Parser.Utf8.Bytes, U64, U64 -> U64
offset_of = |bytes, line, column| {
	var $index =
		match bytes {
			[0xEF, 0xBB, 0xBF, ..] => 3
			_ => 0
		}
	var $line = 1

	while $index < bytes.len() and $line < line {
		byte = bytes.get($index) ?? 0
		next = bytes.get($index + 1) ?? 0

		if byte == '\n' or (byte == '\r' and next != '\n') {
			$line = $line + 1
		}

		$index = $index + 1
	}

	offset = $index + column - 1
	if (offset > bytes.len()) bytes.len() else offset
}

drop_byte_order_mark : Parser.Utf8.Bytes -> Parser.Utf8.Bytes
drop_byte_order_mark = |bytes| {
	match bytes {
		[0xEF, 0xBB, 0xBF, .. as rest] => rest
		_ => bytes
	}
}

## Bytes that may start an unprintable character: C0 controls other than
## tab and line breaks, DEL, and the lead bytes of C1 controls and U+FFFE/F.
maybe_unprintable : Parser.Utf8.ByteClass
maybe_unprintable = Parser.Utf8.ByteClass.from_predicate(|b| (b < 0x20 and b != '\t' and b != '\n' and b != '\r') or b == 0x7F or b == 0xC2 or b == 0xEF)

is_unprintable_at : Parser.Utf8.Bytes, U64 -> Bool
is_unprintable_at = |bytes, index| {
	byte = bytes.get(index) ?? 0
	next = bytes.get(index + 1) ?? 0
	after = bytes.get(index + 2) ?? 0
	control = (byte < 0x20 and byte != '\t' and byte != '\n' and byte != '\r') or byte == 0x7F
	c1 = byte == 0xC2 and next >= 0x80 and next <= 0x9F and next != 0x85
	non_character = byte == 0xEF and next == 0xBF and (after == 0xBE or after == 0xBF)
	control or c1 or non_character
}

## Reject characters outside YAML 1.2's printable set (5.1): C0 controls other
## than tab and line breaks, DEL, C1 controls other than NEL, and U+FFFE/U+FFFF.
check_printable : Parser.Utf8.Bytes -> Try(Parser.Utf8.Bytes, [InvalidYaml(Yaml.Error)])
check_printable = |bytes| {
	# Skip to the bytes that can start a problem; the line and column are
	# only counted when there is one.
	len = bytes.len()
	var $at = Parser.Utf8.find_any(bytes, 0, maybe_unprintable)
	while $at < len and !is_unprintable_at(bytes, $at) {
		$at = Parser.Utf8.find_any(bytes, $at + 1, maybe_unprintable)
	}
	if $at >= len {
		return Ok(bytes)
	}

	var $line = 1
	var $column = 1
	var $index = 0
	var $problem = Err(NoProblem)

	while $index < bytes.len() and $problem == Err(NoProblem) {
		byte = bytes.get($index) ?? 0
		next = bytes.get($index + 1) ?? 0
		after = bytes.get($index + 2) ?? 0
		control = (byte < 0x20 and byte != '\t' and byte != '\n' and byte != '\r') or byte == 0x7F
		c1 = byte == 0xC2 and next >= 0x80 and next <= 0x9F and next != 0x85
		non_character = byte == 0xEF and next == 0xBF and (after == 0xBE or after == 0xBF)

		if control or c1 or non_character {
			$problem = Ok({ line: $line, column: $column, bytes: bytes.sublist({ start: $index, len: if (c1) 2 else if (non_character) 3 else 1 }) })
		} else if byte == '\n' or (byte == '\r' and next != '\n') {
			$line = $line + 1
			$column = 1
		} else {
			# Columns count bytes, like every other error location.
			$column = $column + 1
		}

		$index = $index + 1
	}

	match $problem {
		Ok(location) => fail(location.line, location.column, InvalidCharacter(DiagnosticCore.excerpt(location.bytes)))
		Err(_) => Ok(bytes)
	}
}

## `terminated` is false only for a final line without a line break. `tab`
## marks a tab right after the indentation, which is an error only where the
## line is block structure rather than block scalar content.
Line : { content : Parser.Utf8.Bytes, indent : U64, number : U64, terminated : Bool, tab : Bool }

## The structural lines still to parse: an index into the prepared lines,
## plus an optional `head` line that stands in front of them. A compact
## collection after "- " becomes such a head, so no list is ever copied or
## rescanned and parsing stays linear in the number of lines.
Input : { lines : List(Line), at : U64, head : Try(Line, [NoHead]) }

NodeResult : { node : Node, input : Input }

peek : Input -> Try(Line, [End])
peek = |input| {
	match input.head {
		Ok(line) => Ok(line)
		Err(_) => input.lines.get(input.at).map_err(|_| End)
	}
}

advance : Input -> Input
advance = |input| {
	match input.head {
		Ok(_) => { lines: input.lines, at: input.at, head: Err(NoHead) }
		Err(_) => { lines: input.lines, at: input.at + 1, head: Err(NoHead) }
	}
}

## Replace the current line with `line`.
replace_head : Input, Line -> Input
replace_head = |input, line| {
	rest = advance(input)
	{ lines: rest.lines, at: rest.at, head: Ok(line) }
}

Quote : [NoQuote, SingleQuote, DoubleQuote]

BlockStyle : [LiteralBlock, FoldedBlock]

BlockChomp : [ClipChomp, StripChomp, KeepChomp]

BlockIndent : [AutoIndent, ExplicitIndent(U64)]

ContentIndent : [PendingIndent, FixedIndent(U64)]

BlockHeader : { style : BlockStyle, chomp : BlockChomp, indent : BlockIndent }

nesting_problem : Yaml.Problem
nesting_problem = LimitExceeded({ resource: NestingDepth, max: 100, observed: AtLeast(101) })

tab_problem : Yaml.Problem
tab_problem = TabIndentation

parse_node : Input, U64, U64, List(Line) -> Try(NodeResult, [InvalidYaml(Yaml.Error)])
parse_node = |input, indent, depth, raw_lines| {
	match peek(input) {
		Err(_) if depth >= 100 => fail(1, 1, nesting_problem)
		Ok(line) if depth >= 100 => fail(line.number, line.indent + 1, nesting_problem)
		Err(_) => fail(1, 1, ExpectedValue)
		Ok(first) if first.tab => fail(first.number, first.indent + 1, tab_problem)
		Ok(first) if first.indent != indent => fail(first.number, first.indent + 1, UnexpectedIndentation)
		Ok(first) if is_sequence_line(first.content) => parse_sequence(input, indent, depth, raw_lines)

		Ok(first) => {
			match split_mapping_entry(first.content) {
				Ok(_) => parse_mapping(input, indent, depth, raw_lines)
				Err(_) => {
					if starts_block_scalar(first.content) {
						# At the document root (indentation -1) content may start in column 0.
						min_indent = if (depth == 0 and first.indent == 0) 0 else first.indent + 1
						parse_block_scalar(advance(input), raw_lines, first.content, first.number, first.indent + 1, min_indent)
					} else {
						node = parse_inline_value(first.content, first.number, first.indent + 1, depth + 1)?
						Ok({ node, input: advance(input) })
					}
				}
			}
		}
	}
}

parse_mapping : Input, U64, U64, List(Line) -> Try(NodeResult, [InvalidYaml(Yaml.Error)])
parse_mapping = |start, indent, depth, raw_lines| {
	location = node_location(start)
	var $input = start
	var $entries = []
	var $seen = Set.empty()
	var $done = False

	while !$done {
		match mapping_line($input, indent)? {
			Stop => {
				$done = True
			}

			Entry({ line, parts }) => {
				key_column = line.indent + 1
				key = parse_key(parts.key, line.number, key_column)?

				duplicate =
					if $entries.len() <= small_mapping_size {
						$entries.any(|entry| entry.key == key)
					} else {
						$seen.contains(key)
					}
				if duplicate {
					return fail(line.number, key_column, DuplicateKey(key))
				}

				rest = advance($input)
				value_column = line.indent + parts.value_column
				parsed =
					if parts.value.is_empty() {
						match peek(rest) {
							Ok(next) if next.indent > indent => parse_node(rest, next.indent, depth + 1, raw_lines)?

							# A sequence may sit at its key's indentation (YAML 1.2 8.2.1).
							Ok(next) if next.indent == indent and is_sequence_line(next.content) => parse_sequence(rest, indent, depth + 1, raw_lines)?

							_ => { node: null_node(line.number, value_column), input: rest }
						}
					} else if starts_block_scalar(parts.value) {
						parse_block_scalar(rest, raw_lines, parts.value, line.number, value_column, line.indent + 1)?
					} else {
						node = parse_inline_value(parts.value, line.number, value_column, depth + 1)?
						{ node, input: rest }
					}

				$entries = $entries.append({ key, line: line.number, column: key_column, value: parsed.node })
				if $entries.len() > small_mapping_size {
					$seen =
						if $seen.is_empty() {
							Set.from_list($entries.map(|entry| entry.key))
						} else {
							$seen.insert(key)
						}
				}
				$input = parsed.input
			}
		}
	}

	Ok({ node: Node.{ line: location.line, column: location.column, kind: Map($entries) }, input: $input })
}

## Up to this many entries, duplicate keys are found by scanning the entries
## rather than hashing every key; a set takes over for larger mappings so the
## check stays linear.
small_mapping_size : U64
small_mapping_size = 16

MappingParts : { key : Parser.Utf8.Bytes, value : Parser.Utf8.Bytes, value_column : U64 }

## The next entry of a block mapping at `indent`, or `Stop` where the mapping ends.
mapping_line : Input, U64 -> Try([Stop, Entry({ line : Line, parts : MappingParts })], [InvalidYaml(Yaml.Error)])
mapping_line = |input, indent| {
	match peek(input) {
		Err(_) => Ok(Stop)
		Ok(line) if line.tab => fail(line.number, line.indent + 1, tab_problem)
		Ok(line) if line.indent < indent => Ok(Stop)
		Ok(line) if line.indent > indent =>
			fail(line.number, line.indent + 1, MultilinePlainScalarUnsupported)

		Ok(line) if is_sequence_line(line.content) => Ok(Stop)
		Ok(line) =>
			match split_mapping_entry(line.content) {
				Ok(parts) => Ok(Entry({ line, parts }))
				Err(_) => Ok(Stop)
			}
	}
}

node_location : Input -> { line : U64, column : U64 }
node_location = |input| {
	match peek(input) {
		Ok(first) => { line: first.number, column: first.indent + 1 }
		Err(_) => { line: 1, column: 1 }
	}
}

parse_sequence : Input, U64, U64, List(Line) -> Try(NodeResult, [InvalidYaml(Yaml.Error)])
parse_sequence = |start, indent, depth, raw_lines| {
	location = node_location(start)
	var $input = start
	var $items = []
	var $done = False

	while !$done {
		match sequence_line($input, indent)? {
			Stop => {
				$done = True
			}

			Entry(line) => {
				rest = advance($input)
				payload = sequence_payload(line.content)
				# The entry's content starts after "-" and its separating spaces.
				payload_indent = line.indent + Parser.Utf8.skip_class(line.content, 1, indent_space)
				compact = !payload.is_empty() and (is_sequence_line(payload) or split_mapping_entry(payload).is_ok())

				# A tab before a compact collection would be part of its indentation.
				if compact and line.content.drop_first(1).take_first(payload_indent - line.indent).contains('\t') {
					return fail(line.number, line.indent + 2, tab_problem)
				}

				parsed =
					if payload.is_empty() {
						match peek(rest) {
							Ok(next) if next.indent > indent => parse_node(rest, next.indent, depth + 1, raw_lines)?
							_ => { node: null_node(line.number, line.indent + 2), input: rest }
						}
					} else if compact {
						virtual = { content: payload, indent: payload_indent, number: line.number, terminated: line.terminated, tab: False }
						parse_node(replace_head($input, virtual), payload_indent, depth + 1, raw_lines)?
					} else if starts_block_scalar(payload) {
						parse_block_scalar(rest, raw_lines, payload, line.number, payload_indent + 1, line.indent + 1)?
					} else {
						node = parse_inline_value(payload, line.number, payload_indent + 1, depth + 1)?
						{ node, input: rest }
					}

				$items = $items.append(parsed.node)
				$input = parsed.input
			}
		}
	}

	Ok({ node: Node.{ line: location.line, column: location.column, kind: Seq($items) }, input: $input })
}

## The next entry of a block sequence at `indent`, or `Stop` where the sequence ends.
sequence_line : Input, U64 -> Try([Stop, Entry(Line)], [InvalidYaml(Yaml.Error)])
sequence_line = |input, indent| {
	match peek(input) {
		Err(_) => Ok(Stop)
		Ok(line) if line.tab => fail(line.number, line.indent + 1, tab_problem)
		Ok(line) if line.indent < indent => Ok(Stop)
		Ok(line) if line.indent > indent => fail(line.number, line.indent + 1, UnexpectedSequenceIndentation)
		Ok(line) if !is_sequence_line(line.content) => Ok(Stop)
		Ok(line) => Ok(Entry(line))
	}
}

starts_block_scalar : Parser.Utf8.Bytes -> Bool
starts_block_scalar = |bytes| {
	match trim_spaces(bytes) {
		['|', ..] | ['>', ..] => True
		_ => False
	}
}

## Parse a block scalar whose header is on line `line`. Its content comes
## from the raw lines, which are numbered from one, so the line after the
## header is at index `line`.
parse_block_scalar : Input, List(Line), Parser.Utf8.Bytes, U64, U64, U64 -> Try(NodeResult, [InvalidYaml(Yaml.Error)])
parse_block_scalar = |rest, raw_lines, header_bytes, line, column, min_indent| {
	header = parse_block_header(header_bytes, line, column)?
	collected = collect_block_lines(raw_lines, line, min_indent, header.indent, line)?
	body = render_block_scalar(collected.lines, collected.terminated, header.style, header.chomp)

	var $input = rest
	while peek($input).map_ok(|next| next.number <= collected.consumed_through) == Ok(True) {
		$input = advance($input)
	}

	Ok({ node: Node.{ line, column, kind: Quoted(bytes_to_str(body)) }, input: $input })
}

parse_block_header : Parser.Utf8.Bytes, U64, U64 -> Try(BlockHeader, [InvalidYaml(Yaml.Error)])
parse_block_header = |raw, line, column| {
	bytes = trim_spaces(raw)

	match bytes {
		['|', .. as rest] =>
			parse_block_header_options(rest, { style: LiteralBlock, chomp: ClipChomp, indent: AutoIndent }, line, column)

		['>', .. as rest] =>
			parse_block_header_options(rest, { style: FoldedBlock, chomp: ClipChomp, indent: AutoIndent }, line, column)

		_ => fail(line, column, InvalidBlockHeader)
	}
}

parse_block_header_options : Parser.Utf8.Bytes, BlockHeader, U64, U64 -> Try(BlockHeader, [InvalidYaml(Yaml.Error)])
parse_block_header_options = |bytes, header, line, column| {
	match bytes {
		[] => Ok(header)

		['-', .. as rest] => {
			match header.chomp {
				ClipChomp =>
					parse_block_header_options(
						rest,
						{ style: header.style, chomp: StripChomp, indent: header.indent },
						line,
						column,
					)

				_ => fail(line, column, DuplicateChompingIndicator)
			}
		}

		['+', .. as rest] => {
			match header.chomp {
				ClipChomp =>
					parse_block_header_options(
						rest,
						{ style: header.style, chomp: KeepChomp, indent: header.indent },
						line,
						column,
					)

				_ => fail(line, column, DuplicateChompingIndicator)
			}
		}

		[digit, .. as rest] if digit >= '1' and digit <= '9' => {
			match header.indent {
				AutoIndent => {
					indent = block_indent_from_digit(digit)
					parse_block_header_options(rest, { style: header.style, chomp: header.chomp, indent: ExplicitIndent(indent) }, line, column)
				}

				ExplicitIndent(_) => fail(line, column, DuplicateIndentIndicator)
			}
		}

		_ => fail(line, column, UnsupportedBlockHeader)
	}
}

block_indent_from_digit : U8 -> U64
block_indent_from_digit = |digit| {
	match digit {
		'1' => 1
		'2' => 2
		'3' => 3
		'4' => 4
		'5' => 5
		'6' => 6
		'7' => 7
		'8' => 8
		'9' => 9
		_ => 1
	}
}

## Collect a block scalar's lines without their content indentation (YAML 1.2
## 8.1.1), following the yaml-test-suite reference behaviour. Lines of spaces
## are empty (`[]`), keeping any spaces beyond the content indentation as
## text. Content must be indented at least `min_indent` spaces: one more than
## the parent node, or zero for a scalar at the document root. Lines are read
## from index `start` of `raw_lines` on. `terminated`
## says whether the last content line ended with a line break.
collect_block_lines : List(Line), U64, U64, BlockIndent, U64 -> Try({ lines : List(Parser.Utf8.Bytes), consumed_through : U64, terminated : Bool }, [InvalidYaml(Yaml.Error)])
collect_block_lines = |raw_lines, start, min_indent, block_indent, header_line| {
	var $content_indent =
		match block_indent {
			# Like libyaml and ruamel, a root indicator counts from column 0.
			ExplicitIndent(offset) => FixedIndent((if (min_indent == 0) 1 else min_indent) + offset - 1)
			AutoIndent => PendingIndent
		}
	var $lines = []
	var $consumed_through = header_line
	var $terminated = True
	var $leading_spaces = 0
	var $leading_line = header_line
	var $done = False
	var $index = start

	while !$done {
		match raw_lines.get($index) {
			Err(_) => {
				$done = True
			}

			Ok(line) => {
				spaces = line.indent
				after_spaces = line.content.drop_first(spaces)
				white_only = trim_spaces(after_spaces).is_empty()

				if after_spaces.is_empty() {
					# An empty line, even a final one without a line break.
					text =
						match $content_indent {
							FixedIndent(width) if spaces > width => line.content.drop_first(width)
							_ => []
						}

					# Before the indentation is detected, remember the deepest empty line.
					if $content_indent == PendingIndent and spaces > $leading_spaces {
						$leading_spaces = spaces
						$leading_line = line.number
					}

					$lines = $lines.append(text)
					$consumed_through = line.number
					$terminated = True
					$index = $index + 1
				} else if spaces < min_indent or is_document_marker(line.content) {
					if white_only {
						# Only a tab can follow; it would be indentation.
						return fail(line.number, spaces + 1, TabIndentation)
					}

					$done = True
				} else {
					required =
						match $content_indent {
							FixedIndent(width) => width
							PendingIndent => spaces
						}

					if spaces < required and white_only {
						$lines = $lines.append([])
						$consumed_through = line.number
						$terminated = True
						$index = $index + 1
					} else if spaces < required {
						$done = True
					} else {
						$content_indent = FixedIndent(required)
						$lines = $lines.append(line.content.drop_first(required))
						$consumed_through = line.number
						# Trailing white space at the end of input still ends its line.
						$terminated = line.terminated or white_only
						$index = $index + 1
					}
				}
			}
		}
	}

	match $content_indent {
		FixedIndent(width) if $leading_spaces > width and block_indent == AutoIndent =>
			fail($leading_line, width + 1, OverindentedLeadingEmptyLines)

		_ => Ok({ lines: $lines, consumed_through: $consumed_through, terminated: $terminated })
	}
}

## "---" or "..." at the start of a line, alone or followed by white space.
is_document_marker : Parser.Utf8.Bytes -> Bool
is_document_marker = |bytes| {
	match bytes {
		['-', '-', '-'] | ['.', '.', '.'] => True
		['-', '-', '-', ' ', ..] | ['-', '-', '-', '\t', ..] | ['.', '.', '.', ' ', ..] | ['.', '.', '.', '\t', ..] => True
		_ => False
	}
}

horizontal_space : Parser.Utf8.ByteClass
horizontal_space = Parser.Utf8.ByteClass.from_predicate(is_space_or_tab)

indent_space : Parser.Utf8.ByteClass
indent_space = Parser.Utf8.ByteClass.from_predicate(|byte| byte == ' ')

## Apply the block style and chomping indicator (YAML 1.2 8.1.1.2). Content
## runs through the last non-empty line; later empty lines are trailing.
render_block_scalar : List(Parser.Utf8.Bytes), Bool, BlockStyle, BlockChomp -> Parser.Utf8.Bytes
render_block_scalar = |lines, terminated, style, chomp| {
	content_len = last_content_index(lines, 0, 0)
	content = lines.sublist({ start: 0, len: content_len })
	trailing = lines.len() - content_len

	if content_len == 0 {
		match chomp {
			KeepChomp => List.repeat('\n', trailing)
			_ => []
		}
	} else {
		body =
			match style {
				LiteralBlock => join_block_lines(content)
				FoldedBlock => fold_block_lines(content)
			}

		# The last content line has a break unless it ended the input.
		final_break = trailing > 0 or terminated

		match chomp {
			StripChomp => body
			ClipChomp => if (final_break) body.append('\n') else body
			KeepChomp => append_bytes(if (final_break) body.append('\n') else body, List.repeat('\n', trailing))
		}
	}
}

last_content_index : List(Parser.Utf8.Bytes), U64, U64 -> U64
last_content_index = |lines, index, last| {
	match lines.get(index) {
		Err(_) => last
		Ok(line) if line.is_empty() => last_content_index(lines, index + 1, last)
		Ok(_) => last_content_index(lines, index + 1, index + 1)
	}
}

join_block_lines : List(Parser.Utf8.Bytes) -> Parser.Utf8.Bytes
join_block_lines = |lines| {
	match lines {
		[] => []
		[first, .. as rest] => join_block_lines_help(rest, first)
	}
}

join_block_lines_help : List(Parser.Utf8.Bytes), Parser.Utf8.Bytes -> Parser.Utf8.Bytes
join_block_lines_help = |lines, out| {
	match lines {
		[] => out
		[line, .. as rest] => join_block_lines_help(rest, append_bytes(out.append('\n'), line))
	}
}

## Fold lines (YAML 1.2 8.1.3, 6.5): a break between two text lines that do not
## start with white space becomes a space, or is dropped when empty lines
## follow it; breaks next to more-indented lines are kept.
fold_block_lines : List(Parser.Utf8.Bytes) -> Parser.Utf8.Bytes
fold_block_lines = |lines| {
	var $out = []
	var $previous = Err(NoLine)
	var $empties = 0

	var $index = 0

	while $index < lines.len() {
		line = lines.get($index) ?? []
		$index = $index + 1

		if line.is_empty() {
			$empties = $empties + 1
		} else {
			separator =
				match $previous {
					Err(_) => List.repeat('\n', $empties)
					Ok(before) if !starts_with_space(before) and !starts_with_space(line) =>
						if ($empties == 0) [' '] else List.repeat('\n', $empties)

					Ok(_) => List.repeat('\n', $empties + 1)
				}

			$out = append_bytes(append_bytes($out, separator), line)
			$previous = Ok(line)
			$empties = 0
		}
	}

	$out
}

parse_inline_value : Parser.Utf8.Bytes, U64, U64, U64 -> Try(Node, [InvalidYaml(Yaml.Error)])
parse_inline_value = |raw, line, column, depth| {
	bytes = trim_spaces(raw)

	match bytes {
		[] => Ok(null_node(line, column))

		['[', ..] | ['{', ..] if depth >= 100 => fail(line, column, nesting_problem)

		['[', ..] => parse_flow_sequence(bytes, line, column, depth)

		['{', ..] => parse_flow_mapping(bytes, line, column, depth)

		['|', ..] | ['>', ..] =>
			fail(line, column, BlockScalarPlacement)

		['&', ..] | ['*', ..] | ['!', ..] =>
			fail(line, column, ReferencesUnsupported)

		['%', ..] =>
			fail(line, column, DirectivesUnsupported)

		['?'] | ['?', ' ', ..] | ['?', '\t', ..] =>
			fail(line, column, ComplexKeysUnsupported)

		[first, ..] if first == ']' or first == '}' or first == ',' or first == '@' or first == '`' =>
			fail(line, column, InvalidScalarStart(first))

		['-'] | ['-', ' ', ..] | ['-', '\t', ..] | [':'] | [':', ' ', ..] | [':', '\t', ..] =>
			fail(line, column, IndicatorBeforeWhitespace)

		['"', ..] =>
			parse_double_quoted(bytes, line, column).map_ok(|text| Node.{ line, column, kind: Quoted(text) })

		['\'', ..] =>
			parse_single_quoted(bytes, line, column).map_ok(|text| Node.{ line, column, kind: Quoted(text) })

		_ if contains_mapping_indicator(bytes) =>
			fail(line, column, UnexpectedMappingValue)

		_ => Ok(Node.{ line, column, kind: Plain(bytes_to_str(bytes)) })
	}
}

## ": " or a final ":" inside a plain scalar would start a mapping value.
contains_mapping_indicator : Parser.Utf8.Bytes -> Bool
contains_mapping_indicator = |bytes| {
	len = bytes.len()
	var $index = Parser.Utf8.find_any(bytes, 0, colon)
	var $found = False
	while !$found and $index < len {
		next = bytes.get($index + 1) ?? ' '
		if next == ' ' or next == '\t' {
			$found = True
		} else {
			$index = Parser.Utf8.find_any(bytes, $index + 1, colon)
		}
	}
	$found
}

colon : Parser.Utf8.ByteClass
colon = Parser.Utf8.ByteClass.from_bytes([':'])

## Resolve a plain scalar with the YAML 1.2 core schema (10.3.2). Anything
## that matches none of its forms is a string.
resolve_plain : Str, U64, U64 -> Try(Yaml, [InvalidYaml(Yaml.Error)])
resolve_plain = |text, line, column| {
	bytes = text.to_utf8()

	if !may_be_typed(bytes.first() ?? '~') {
		# Most scalars are words: no core-schema form starts with their first byte.
		Ok(Text(text))
	} else if is_null_text(text) {
		Ok(Null)
	} else if is_true_text(text) {
		Ok(Bool(True))
	} else if is_false_text(text) {
		Ok(Bool(False))
	} else if is_decimal_integer(bytes) {
		match I64.from_str(text) {
			Ok(value) => Ok(Int(value))
			Err(_) => fail(line, column, IntegerOutOfRange({ value: text, target: I64 }))
		}
	} else {
		match bytes {
			['0', 'o', .. as digits] if !digits.is_empty() and digits.all(|b| b >= '0' and b <= '7') =>
				radix_integer(digits, 8, text, line, column)

			['0', 'x', .. as digits] if !digits.is_empty() and digits.all(is_hex_digit) =>
				radix_integer(digits, 16, text, line, column)

			_ =>
				match special_float(text) {
					Ok(value) => Ok(Float(value))
					Err(_) =>
						match core_float_text(bytes) {
							Ok(canonical) => Ok(Float(F64.from_str(canonical) ?? (if (bytes.first() == Ok('-')) -F64.infinity else F64.infinity)))
							Err(_) => Ok(Text(text))
						}
				}
		}
	}
}

## Whether a plain scalar starting with this byte may be a null, boolean,
## integer or float rather than a string.
may_be_typed : U8 -> Bool
may_be_typed = YamlScalar.may_be_typed

special_float : Str -> Try(F64, [NotSpecial])
special_float = |text| {
	if is_infinity_text(text) {
		Ok(F64.infinity)
	} else if is_negative_infinity_text(text) {
		Ok(-F64.infinity)
	} else if is_nan_text(text) {
		Ok(F64.nan)
	} else {
		Err(NotSpecial)
	}
}

is_hex_digit : U8 -> Bool
is_hex_digit = |byte| is_digit(byte) or (byte >= 'a' and byte <= 'f') or (byte >= 'A' and byte <= 'F')

radix_integer : Parser.Utf8.Bytes, U64, Str, U64, U64 -> Try(Yaml, [InvalidYaml(Yaml.Error)])
radix_integer = |digits, radix, text, line, column| {
	value = digits.fold(
		Ok(0),
		|acc, byte| {
			digit =
				if is_digit(byte) {
					U8.to_u64(byte - '0')
				} else if byte >= 'a' {
					U8.to_u64(byte - 'a' + 10)
				} else {
					U8.to_u64(byte - 'A' + 10)
				}

			match acc {
				Ok(total) if total <= (9223372036854775807 - digit) // radix => Ok(total * radix + digit)
				_ => Err(Overflow)
			}
		},
	)

	match value {
		Ok(total) => Ok(Int(U64.to_i64_wrap(total)))
		Err(_) => fail(line, column, IntegerOutOfRange({ value: text, target: I64 }))
	}
}

## Match the core schema float form [-+]? ( \. [0-9]+ | [0-9]+ ( \. [0-9]* )? ) ( [eE] [-+]? [0-9]+ )?
## and spell it as sign, digits, ".", digits, exponent for F64.from_str.
core_float_text : Parser.Utf8.Bytes -> Try(Str, [NotFloat])
core_float_text = YamlScalar.core_float_text

parse_flow_sequence : Parser.Utf8.Bytes, U64, U64, U64 -> Try(Node, [InvalidYaml(Yaml.Error)])
parse_flow_sequence = |bytes, line, column, depth| {
	inner = unwrap_flow(bytes, '[', ']', line, column)?
	parts = if (trim_spaces(inner).is_empty()) [] else split_flow_items(inner, line, column)?
	var $items = List.with_capacity(parts.len())

	for part in parts {
		$items = $items.append(parse_inline_value(part, line, column, depth + 1)?)
	}

	Ok(Node.{ line, column, kind: Seq($items) })
}

parse_flow_mapping : Parser.Utf8.Bytes, U64, U64, U64 -> Try(Node, [InvalidYaml(Yaml.Error)])
parse_flow_mapping = |bytes, line, column, depth| {
	inner = unwrap_flow(bytes, '{', '}', line, column)?
	parts = if (trim_spaces(inner).is_empty()) [] else split_flow_items(inner, line, column)?
	var $entries = List.with_capacity(parts.len())
	var $seen = Set.empty()

	for part in parts {
		split =
			match split_mapping_entry(trim_spaces(part)) {
				Ok(found) => found
				Err(_) => return fail(line, column, ExpectedFlowEntry)
			}
		key = parse_key(split.key, line, column)?

		duplicate =
			if $entries.len() <= small_mapping_size {
				$entries.any(|entry| entry.key == key)
			} else {
				$seen.contains(key)
			}
		if duplicate {
			return fail(line, column, DuplicateKey(key))
		}

		value = parse_inline_value(split.value, line, column, depth + 1)?
		$entries = $entries.append({ key, line, column, value })
		if $entries.len() > small_mapping_size {
			$seen =
				if $seen.is_empty() {
					Set.from_list($entries.map(|entry| entry.key))
				} else {
					$seen.insert(key)
				}
		}
	}

	Ok(Node.{ line, column, kind: Map($entries) })
}

parse_key : Parser.Utf8.Bytes, U64, U64 -> Try(Str, [InvalidYaml(Yaml.Error)])
parse_key = |raw, line, column| {
	bytes = trim_spaces(raw)

	match bytes {
		[] => fail(line, column, EmptyKey)
		['"', ..] => parse_double_quoted(bytes, line, column)
		['\'', ..] => parse_single_quoted(bytes, line, column)
		['[', ..] | ['{', ..] | ['?'] | ['?', ' ', ..] | ['?', '\t', ..] => fail(line, column, ComplexKeysUnsupported)
		['&', ..] | ['*', ..] | ['!', ..] => fail(line, column, ReferencesUnsupported)
		# Like a value, and like a first line before any `---`, `%` reads as a directive.
		['%', ..] => fail(line, column, DirectivesUnsupported)
		[first, ..] if first == '|' or first == '>' or first == '@' or first == '`' or first == ']' or first == '}' or first == ',' =>
			fail(line, column, InvalidKeyStart(first))
		_ => Ok(bytes_to_str(bytes))
	}
}

single_quote : Parser.Utf8.ByteClass
single_quote = Parser.Utf8.ByteClass.from_predicate(|b| b == '\'')

backslash : Parser.Utf8.ByteClass
backslash = Parser.Utf8.ByteClass.from_predicate(|b| b == '\\')

parse_single_quoted : Parser.Utf8.Bytes, U64, U64 -> Try(Str, [InvalidYaml(Yaml.Error)])
parse_single_quoted = |bytes, line, column| {
	inner = quoted_inner(bytes, '\'', line, column)?
	# Without a quote inside there is nothing to unescape: keep the slice.
	if Parser.Utf8.find_any(inner, 0, single_quote) >= inner.len() {
		Ok(bytes_to_str(inner))
	} else {
		unescape_single(inner, [], line, column).map_ok(bytes_to_str)
	}
}

## The text between a scalar's opening quote and its real closing quote, which
## must end the scalar. In single quotes '' is an escaped quote; in double
## quotes a backslash escapes the next byte.
quoted_inner : Parser.Utf8.Bytes, U8, U64, U64 -> Try(Parser.Utf8.Bytes, [InvalidYaml(Yaml.Error)])
quoted_inner = |bytes, quote, line, column| {
	var $index = 1
	var $close = Err(Unterminated)

	while $index < bytes.len() and $close == Err(Unterminated) {
		byte = bytes.get($index) ?? 0
		next = bytes.get($index + 1) ?? 0

		if quote == '"' and byte == '\\' {
			$index = $index + 2
		} else if quote == '\'' and byte == '\'' and next == '\'' {
			$index = $index + 2
		} else if byte == quote {
			$close = Ok($index)
		} else {
			$index = $index + 1
		}
	}

	match $close {
		Err(_) => fail(line, column, UnclosedQuote(quote))
		Ok(close) if close + 1 != bytes.len() => fail(line, column, TrailingQuotedContent(quote))
		Ok(close) => Ok(bytes.sublist({ start: 1, len: close - 1 }))
	}
}

unescape_single : Parser.Utf8.Bytes, Parser.Utf8.Bytes, U64, U64 -> Try(Parser.Utf8.Bytes, [InvalidYaml(Yaml.Error)])
unescape_single = |bytes, out, line, column| {
	match bytes {
		[] => Ok(out)
		['\'', '\'', .. as rest] => unescape_single(rest, out.append('\''), line, column)
		['\'', ..] => fail(line, column, UndoubledQuote)
		[first, .. as rest] => unescape_single(rest, out.append(first), line, column)
	}
}

parse_double_quoted : Parser.Utf8.Bytes, U64, U64 -> Try(Str, [InvalidYaml(Yaml.Error)])
parse_double_quoted = |bytes, line, column| {
	inner = quoted_inner(bytes, '"', line, column)?
	# Without a backslash there is nothing to unescape: keep the slice.
	if Parser.Utf8.find_any(inner, 0, backslash) >= inner.len() {
		Ok(bytes_to_str(inner))
	} else {
		unescape_double(inner, [], line, column).map_ok(bytes_to_str)
	}
}

unescape_double : Parser.Utf8.Bytes, Parser.Utf8.Bytes, U64, U64 -> Try(Parser.Utf8.Bytes, [InvalidYaml(Yaml.Error)])
unescape_double = |bytes, out, line, column| {
	match bytes {
		[] => Ok(out)
		['\\', escaped, .. as rest] => {
			match simple_escape(escaped) {
				Ok(decoded) => unescape_double(rest, append_bytes(out, decoded), line, column)
				Err(_) => {
					digits =
						match escaped {
							'x' => 2
							'u' => 4
							'U' => 8
							_ => 0
						}

					if digits == 0 {
						fail(line, column, InvalidEscape(escaped_character(bytes.drop_first(1))))
					} else {
						encoded = encode_code_point(rest.sublist({ start: 0, len: digits }), digits, line, column)?
						unescape_double(rest.drop_first(digits), append_bytes(out, encoded), line, column)
					}
				}
			}
		}

		['\\'] => fail(line, column, UnclosedEscape)
		[first, .. as rest] => unescape_double(rest, out.append(first), line, column)
	}
}

## YAML 1.2 single-character escapes (5.7), as UTF-8.
simple_escape : U8 -> Try(Parser.Utf8.Bytes, [NotSimple])
simple_escape = |escaped| {
	match escaped {
		'0' => Ok([0])
		'a' => Ok([7])
		'b' => Ok([8])
		't' | '\t' => Ok(['\t'])
		'n' => Ok(['\n'])
		'v' => Ok([11])
		'f' => Ok([12])
		'r' => Ok(['\r'])
		'e' => Ok([27])
		' ' => Ok([' '])
		'"' => Ok(['"'])
		'/' => Ok(['/'])
		'\\' => Ok(['\\'])
		'N' => Ok([0xC2, 0x85])
		'_' => Ok([0xC2, 0xA0])
		'L' => Ok([0xE2, 0x80, 0xA8])
		'P' => Ok([0xE2, 0x80, 0xA9])
		_ => Err(NotSimple)
	}
}

## The whole (possibly multi-byte) character at the start of `bytes`.
escaped_character : Parser.Utf8.Bytes -> Str
escaped_character = |bytes| {
	width =
		match bytes {
			[first, ..] if first >= 0xF0 => 4
			[first, ..] if first >= 0xE0 => 3
			[first, ..] if first >= 0xC0 => 2
			_ => 1
		}

	Str.from_utf8(bytes.sublist({ start: 0, len: width })) ?? "?"
}

encode_code_point : Parser.Utf8.Bytes, U64, U64, U64 -> Try(Parser.Utf8.Bytes, [InvalidYaml(Yaml.Error)])
encode_code_point = |hex, digits, line, column| {
	if hex.len() != digits {
		fail(line, column, InvalidHexEscape(digits))
	} else {
		match parse_hex(hex, 0) {
			Err(_) => fail(line, column, InvalidHexEscape(digits))
			Ok(code) if code >= 0xD800 and code <= 0xDFFF => fail(line, column, SurrogateEscape(code))
			Ok(code) if code > 0x10FFFF => fail(line, column, InvalidUnicodeEscape(code))
			Ok(code) => Ok(utf8_encode(code))
		}
	}
}

parse_hex : Parser.Utf8.Bytes, U32 -> Try(U32, [InvalidHex])
parse_hex = |bytes, value| {
	match bytes {
		[] => Ok(value)
		[first, .. as rest] => {
			digit =
				if first >= '0' and first <= '9' {
					Ok(first - '0')
				} else if first >= 'a' and first <= 'f' {
					Ok(first - 'a' + 10)
				} else if first >= 'A' and first <= 'F' {
					Ok(first - 'A' + 10)
				} else {
					Err(InvalidHex)
				}

			parse_hex(rest, value * 16 + U8.to_u32(digit?))
		}
	}
}

utf8_encode : U32 -> Parser.Utf8.Bytes
utf8_encode = |code| {
	if code < 0x80 {
		[U32.to_u8_wrap(code)]
	} else if code < 0x800 {
		[U32.to_u8_wrap(0xC0 + code // 64), U32.to_u8_wrap(0x80 + code % 64)]
	} else if code < 0x10000 {
		[U32.to_u8_wrap(0xE0 + code // 4096), U32.to_u8_wrap(0x80 + (code // 64) % 64), U32.to_u8_wrap(0x80 + code % 64)]
	} else {
		[U32.to_u8_wrap(0xF0 + code // 262144), U32.to_u8_wrap(0x80 + (code // 4096) % 64), U32.to_u8_wrap(0x80 + (code // 64) % 64), U32.to_u8_wrap(0x80 + code % 64)]
	}
}

prepare_lines : List(Line) -> Try(List(Line), [InvalidYaml(Yaml.Error)])
prepare_lines = |clean| {
	without_start =
		match clean {
			[first, ..] if first.indent == 0 and first.content.first() == Ok('%') =>
				return fail(first.number, 1, DirectivesUnsupported)

			[first, .. as rest] if first.indent == 0 and first.content == "---".to_utf8() => rest
			[first, .. as rest] if first.indent == 0 and is_document_marker(first.content) and Str.starts_with(bytes_to_str(first.content), "---") => {
				# "--- node": the root node starts on the marker line (YAML 1.2 9.1.4).
				node = trim_spaces(first.content.drop_first(3))
				column = first.content.len() - node.len() + 1
				if is_sequence_line(node) or split_mapping_entry(node).is_ok() {
					return fail(first.number, column, CollectionOnDocumentStart)
				}
				List.prepend(rest, { content: node, indent: 0, number: first.number, terminated: first.terminated, tab: False })
			}

			_ => clean
		}

	# A "%" line right after "---" cannot be content either; report it the
	# same way, before any later document markers.
	match without_start {
		[first, ..] if first.indent == 0 and first.content.first() == Ok('%') =>
			return fail(first.number, 1, DirectivesUnsupported)

		_ => {}
	}

	remove_document_end(without_start)
}

remove_document_end : List(Line) -> Try(List(Line), [InvalidYaml(Yaml.Error)])
remove_document_end = |lines| {
	var $ended = False
	for line in lines {
		if $ended {
			return fail(line.number, line.indent + 1, MultipleDocumentsUnsupported)
		}
		if line.indent == 0 {
			if line.content == "---".to_utf8() {
				return fail(line.number, 1, MultipleDocumentsUnsupported)
			}
			$ended = line.content == "...".to_utf8()
		}
	}
	Ok(if ($ended) lines.drop_last(1) else lines)
}

# A CRLF pair terminates one line. A final break does not start another.
line_bounds : Parser.Utf8.Bytes, U64 -> { end : U64, next : U64 }
line_bounds = |input, start| {
	end = Parser.Utf8.find_line_end(input, start)
	next = if (input.get(end) == Ok('\r') and input.get(end + 1) == Ok('\n')) end + 2 else end + 1
	{ end, next }
}

## Retain physical lines for block scalar content. Only reserve structural
## slots for lines with content after skipping whitespace and comments.
split_lines : Parser.Utf8.Bytes -> { raw_lines : List(Line), clean : List(Line) }
split_lines = |input| {
	var $count = 0
	var $structural = 0
	var $at = 0
	while $at < input.len() {
		{ end, next } = line_bounds(input, $at)
		$count = $count + 1
		if is_space_or_tab(input.get($at) ?? 0) {
			$at = Parser.Utf8.skip_class(input, $at + 1, horizontal_space)
		}
		if $at < end and input.get($at) != Ok('#') {
			$structural = $structural + 1
		}
		$at = next
	}

	var $raw = List.with_capacity($count)
	var $clean = List.with_capacity($structural)
	var $start = 0
	while $start < input.len() {
		{ end, next } = line_bounds(input, $start)
		bytes = input.sublist({ start: $start, len: end - $start })
		number = $raw.len() + 1
		terminated = end < input.len()
		indent = if (bytes.first() == Ok(' ')) Parser.Utf8.skip_class(bytes, 1, indent_space) else 0
		after_indent = bytes.drop_first(indent)
		tab = after_indent.first() == Ok('\t')
		$raw = $raw.append({ content: bytes, indent, number, terminated, tab })
		content = trim_end_spaces(strip_comment(after_indent))
		if !content.is_empty() {
			$clean = $clean.append({ content, indent, number, terminated, tab })
		}
		$start = next
	}
	{ raw_lines: $raw, clean: $clean }
}

## `bytes` up to the comment that ends it, if any, as a slice of `bytes`.
## Quotes and flow brackets are tracked so a `#` inside them is kept, and a
## `#` only starts a comment at the start or after white space.
strip_comment : Parser.Utf8.Bytes -> Parser.Utf8.Bytes
strip_comment = |bytes| {
	var $quote = NoQuote
	var $escaped = False
	var $separated = True
	var $depth = 0
	var $index = 0
	var $end = bytes.len()
	while $index < $end {
		first = bytes.get($index) ?? 0
		was_escaped = $escaped
		was_separated = $separated
		$escaped = False
		$separated = False
		if first == '#' and $quote == NoQuote and was_separated {
			$end = $index
		} else if first == '\\' and $quote == DoubleQuote and !was_escaped {
			$escaped = True
			$index = $index + 1
		} else if first == '"' and $quote == NoQuote and scalar_can_start(bytes.sublist({ start: 0, len: $index }), $depth > 0) {
			$quote = DoubleQuote
			$index = $index + 1
		} else if first == '"' and $quote == DoubleQuote and !was_escaped {
			$quote = NoQuote
			$index = $index + 1
		} else if first == '\'' and $quote == NoQuote and scalar_can_start(bytes.sublist({ start: 0, len: $index }), $depth > 0) {
			$quote = SingleQuote
			$index = $index + 1
		} else if first == '\'' and $quote == SingleQuote and bytes.get($index + 1) == Ok('\'') {
			$index = $index + 2
		} else if first == '\'' and $quote == SingleQuote {
			$quote = NoQuote
			$index = $index + 1
		} else if (first == '[' or first == '{') and $quote == NoQuote and ($depth > 0 or scalar_can_start(bytes.sublist({ start: 0, len: $index }), False)) {
			$depth = $depth + 1
			$index = $index + 1
		} else if (first == ']' or first == '}') and $quote == NoQuote and $depth > 0 {
			$depth = $depth - 1
			$index = $index + 1
		} else {
			$separated = first == ' ' or first == '\t'
			$index = $index + 1
		}
	}
	bytes.sublist({ start: 0, len: $end })
}

## Whether a scalar or flow collection may start after `prefix`: only white
## space and standalone "-" or "?" indicators may separate it from the start of
## the line, a ": " value indicator, or (in a flow collection) "[", "{" or ",".
## Anywhere else, quotes and brackets are ordinary plain scalar text.
scalar_can_start : Parser.Utf8.Bytes, Bool -> Bool
scalar_can_start = |prefix, in_flow| {
	var $index = prefix.len()
	var $answer = Err(Undecided)

	while $answer == Err(Undecided) {
		end = $index
		while $index > 0 and is_white(prefix.get($index - 1) ?? 'x') {
			$index = $index - 1
		}
		separated = $index < end

		if $index == 0 {
			$answer = Ok(True)
		} else {
			previous = prefix.get($index - 1) ?? 'x'
			standalone = $index == 1 or is_white(prefix.get($index - 2) ?? 'x')

			if in_flow and (previous == '[' or previous == '{' or previous == ',') {
				$answer = Ok(True)
			} else if previous == ':' and separated {
				$answer = Ok(True)
			} else if (previous == '-' or previous == '?') and separated and standalone {
				$index = $index - 1
			} else {
				$answer = Ok(False)
			}
		}
	}

	$answer ?? False
}

## Text from bytes of the input. The input is a `Str`, so its bytes are valid
## UTF-8 and `Str.from_utf8` shares them without copying, where
## `Str.from_utf8_lossy` decodes twice and allocates.
bytes_to_str : Parser.Utf8.Bytes -> Str
bytes_to_str = |bytes| Str.from_utf8(bytes) ?? Str.from_utf8_lossy(bytes)

is_white : U8 -> Bool
is_white = |byte| byte == ' ' or byte == '\t'

split_mapping_entry : Parser.Utf8.Bytes -> Try({ key : Parser.Utf8.Bytes, value : Parser.Utf8.Bytes, value_column : U64 }, [NotFound])
split_mapping_entry = |bytes| {
	# One pass over the line by index: quotes and flow brackets are tracked so
	# a ": " inside them is not the mapping colon.
	var $quote = NoQuote
	var $escaped = False
	var $square_depth = 0
	var $curly_depth = 0
	var $index = 0
	var $found = Err(NotFound)
	while $found == Err(NotFound) and $index < bytes.len() {
		byte = bytes.get($index) ?? 0
		in_flow = $square_depth > 0 or $curly_depth > 0
		was_escaped = $escaped
		$escaped = False
		if byte == ':' and $quote == NoQuote and !in_flow and ($index + 1 == bytes.len() or starts_with_space(bytes.drop_first($index + 1))) {
			rest = bytes.drop_first($index + 1)
			value = trim_start_spaces(rest)
			$found = Ok({ key: bytes.sublist({ start: 0, len: $index }), value, value_column: $index + 2 + rest.len() - value.len() })
		} else if byte == '\\' and $quote == DoubleQuote and !was_escaped {
			$escaped = True
			$index = $index + 1
		} else if byte == '"' and $quote == NoQuote and scalar_can_start(bytes.sublist({ start: 0, len: $index }), in_flow) {
			$quote = DoubleQuote
			$index = $index + 1
		} else if byte == '"' and $quote == DoubleQuote and !was_escaped {
			$quote = NoQuote
			$index = $index + 1
		} else if byte == '\'' and $quote == NoQuote and scalar_can_start(bytes.sublist({ start: 0, len: $index }), in_flow) {
			$quote = SingleQuote
			$index = $index + 1
		} else if byte == '\'' and $quote == SingleQuote and bytes.get($index + 1) == Ok('\'') {
			$index = $index + 2
		} else if byte == '\'' and $quote == SingleQuote {
			$quote = NoQuote
			$index = $index + 1
		} else if byte == '[' and $quote == NoQuote and (in_flow or scalar_can_start(bytes.sublist({ start: 0, len: $index }), in_flow)) {
			$square_depth = $square_depth + 1
			$index = $index + 1
		} else if byte == ']' and $quote == NoQuote and $square_depth > 0 {
			$square_depth = $square_depth - 1
			$index = $index + 1
		} else if byte == '{' and $quote == NoQuote and (in_flow or scalar_can_start(bytes.sublist({ start: 0, len: $index }), in_flow)) {
			$curly_depth = $curly_depth + 1
			$index = $index + 1
		} else if byte == '}' and $quote == NoQuote and $curly_depth > 0 {
			$curly_depth = $curly_depth - 1
			$index = $index + 1
		} else {
			$index = $index + 1
		}
	}
	$found
}

## The items of a flow collection's inside, split at top-level commas, each
## trimmed and as a slice of `bytes`.
split_flow_items : Parser.Utf8.Bytes, U64, U64 -> Try(List(Parser.Utf8.Bytes), [InvalidYaml(Yaml.Error)])
split_flow_items = |bytes, line, column| {
	var $items = []
	var $start = 0
	var $quote = NoQuote
	var $escaped = False
	var $square_depth = 0
	var $curly_depth = 0
	var $index = 0
	while $index < bytes.len() {
		byte = bytes.get($index) ?? 0
		was_escaped = $escaped
		$escaped = False
		if byte == ',' and $quote == NoQuote and $square_depth == 0 and $curly_depth == 0 {
			item = trim_spaces(bytes.sublist({ start: $start, len: $index - $start }))
			if item.is_empty() {
				return fail(line, column, EmptyFlowItem)
			}
			$items = $items.append(item)
			$index = $index + 1
			$start = $index
		} else if byte == '\\' and $quote == DoubleQuote and !was_escaped {
			$escaped = True
			$index = $index + 1
		} else if byte == '"' and $quote == NoQuote and scalar_can_start(bytes.sublist({ start: $start, len: $index - $start }), True) {
			$quote = DoubleQuote
			$index = $index + 1
		} else if byte == '"' and $quote == DoubleQuote and !was_escaped {
			$quote = NoQuote
			$index = $index + 1
		} else if byte == '\'' and $quote == NoQuote and scalar_can_start(bytes.sublist({ start: $start, len: $index - $start }), True) {
			$quote = SingleQuote
			$index = $index + 1
		} else if byte == '\'' and $quote == SingleQuote and bytes.get($index + 1) == Ok('\'') {
			$index = $index + 2
		} else if byte == '\'' and $quote == SingleQuote {
			$quote = NoQuote
			$index = $index + 1
		} else if byte == '[' and $quote == NoQuote {
			$square_depth = $square_depth + 1
			$index = $index + 1
		} else if byte == ']' and $quote == NoQuote and $square_depth == 0 {
			return fail(line, column, UnexpectedClosingBracket)
		} else if byte == ']' and $quote == NoQuote {
			$square_depth = $square_depth - 1
			$index = $index + 1
		} else if byte == '{' and $quote == NoQuote {
			$curly_depth = $curly_depth + 1
			$index = $index + 1
		} else if byte == '}' and $quote == NoQuote and $curly_depth == 0 {
			return fail(line, column, UnexpectedClosingBrace)
		} else if byte == '}' and $quote == NoQuote {
			$curly_depth = $curly_depth - 1
			$index = $index + 1
		} else {
			$index = $index + 1
		}
	}
	last = trim_spaces(bytes.sublist({ start: $start, len: bytes.len() - $start }))
	if $quote != NoQuote {
		fail(line, column, UnclosedFlowQuote)
	} else if $square_depth != 0 or $curly_depth != 0 {
		fail(line, column, UnclosedNestedFlowCollection)
	} else if last.is_empty() {
		fail(line, column, EmptyFlowItem)
	} else {
		Ok($items.append(last))
	}
}

unwrap_flow : Parser.Utf8.Bytes, U8, U8, U64, U64 -> Try(Parser.Utf8.Bytes, [InvalidYaml(Yaml.Error)])
unwrap_flow = |bytes, open, close, line, column| {
	if bytes.len() < 2 or bytes.get(0) != Ok(open) or bytes.get(bytes.len() - 1) != Ok(close) {
		fail(line, column, UnclosedFlowCollection)
	} else {
		Ok(bytes.sublist({ start: 1, len: bytes.len() - 2 }))
	}
}

is_sequence_line : Parser.Utf8.Bytes -> Bool
is_sequence_line = |bytes| {
	match bytes {
		['-'] => True
		['-', ' ', ..] | ['-', '\t', ..] => True
		_ => False
	}
}

sequence_payload : Parser.Utf8.Bytes -> Parser.Utf8.Bytes
sequence_payload = |bytes| {
	match bytes {
		['-'] => []
		['-', ' ', .. as rest] | ['-', '\t', .. as rest] => trim_spaces(rest)
		_ => bytes
	}
}

is_decimal_integer : Parser.Utf8.Bytes -> Bool
is_decimal_integer = YamlScalar.is_decimal_integer

is_digit : U8 -> Bool
is_digit = |byte| byte >= '0' and byte <= '9'

starts_with_space : Parser.Utf8.Bytes -> Bool
starts_with_space = |bytes| {
	match bytes {
		[' ', ..] | ['\t', ..] => True
		_ => False
	}
}

trim_spaces : Parser.Utf8.Bytes -> Parser.Utf8.Bytes
trim_spaces = |bytes| trim_end_spaces(trim_start_spaces(bytes))

trim_start_spaces : Parser.Utf8.Bytes -> Parser.Utf8.Bytes
trim_start_spaces = |bytes| {
	len = bytes.len()
	var $start = 0
	while $start < len and is_space_or_tab(bytes.get($start) ?? 0) {
		$start = $start + 1
	}
	if ($start == 0) bytes else bytes.sublist({ start: $start, len: len - $start })
}

is_space_or_tab : U8 -> Bool
is_space_or_tab = |b| b == ' ' or b == '\t'

trim_end_spaces : Parser.Utf8.Bytes -> Parser.Utf8.Bytes
trim_end_spaces = |bytes| {
	var $len = bytes.len()
	while $len > 0 and is_white(bytes.get($len - 1) ?? 'x') {
		$len = $len - 1
	}
	bytes.take_first($len)
}

append_bytes : Parser.Utf8.Bytes, Parser.Utf8.Bytes -> Parser.Utf8.Bytes
append_bytes = |left, right| left.concat(right)

fail : U64, U64, Yaml.Problem -> Try(_, [InvalidYaml(Yaml.Error)])
fail = |line, column, problem| Err(InvalidYaml({ problem: problem, location: LineColumn({ line: line, column: column }), path: [] }))

when_error : Try(Yaml, [InvalidYaml(Yaml.Error)]) -> Try(Yaml.Problem, [NoError])
when_error = |result| {
	match result {
		Ok(_) => Err(NoError)
		Err(InvalidYaml(error)) => Ok(error.problem)
	}
}

inspect_yaml : Yaml -> Str
inspect_yaml = |value| {
	match value {
		Null => "Null"
		Bool(boolean) => if (boolean) "Bool(True)" else "Bool(False)"
		Int(integer) => "Int(${integer.to_str()})"
		Float(float) => "Float(${float.to_str()})"
		Text(text) => "Text(${inspect_text(text)})"
		Sequence(values) => "Sequence([${Str.join_with(values.map(inspect_yaml), ", ")}])"
		Mapping(entries) => "Mapping([${Str.join_with(entries.map(inspect_entry), ", ")}])"
	}
}

inspect_entry : { key : Str, value : Yaml } -> Str
inspect_entry = |entry| "{ key: ${inspect_text(entry.key)}, value: ${inspect_yaml(entry.value)} }"

## A Roc string literal for `text`, escaping quotes, backslashes, `$` and
## every C0, DEL and C1 control character, so the result is one printable line.
inspect_text : Str -> Str
inspect_text = |text| {
	bytes = text.to_utf8()
	var $out = List.with_capacity(bytes.len() + 2).append('"')
	var $index = 0

	while $index < bytes.len() {
		byte = bytes.get($index) ?? 0
		next = bytes.get($index + 1) ?? 0

		if byte == 0xC2 and next >= 0x80 and next <= 0x9F {
			$out = $out.concat(code_point_escape(U8.to_u32(next)))
			$index = $index + 2
		} else {
			escaped =
				match byte {
					'"' => ['\\', '"']
					'\\' => ['\\', '\\']
					'$' => ['\\', '$']
					'\n' => ['\\', 'n']
					'\r' => ['\\', 'r']
					'\t' => ['\\', 't']
					_ if byte < 0x20 or byte == 0x7F => code_point_escape(U8.to_u32(byte))
					_ => [byte]
				}
			$out = $out.concat(escaped)
			$index = $index + 1
		}
	}

	bytes_to_str($out.append('"'))
}

code_point_escape : U32 -> Parser.Utf8.Bytes
code_point_escape = |code| {
	hex = |digit| if (digit < 10) U32.to_u8_wrap(digit) + '0' else U32.to_u8_wrap(digit) - 10 + 'a'
	['\\', 'u', '(', hex(code // 16), hex(code % 16), ')']
}

# Empty documents parse as null.
expect Yaml.parse_str("", {}) == Ok(Null)

# Common frontmatter scalars resolve to useful values.
expect {
	actual =
		Yaml.parse_str(
			\\title: A small article
			\\draft: false
			\\count: 3
			\\rating: 4.5
			\\description: null
			,
			{},
		)?

	actual
		== Mapping([
			{ key: "title", value: Text("A small article") },
			{ key: "draft", value: Bool(False) },
			{ key: "count", value: Int(3) },
			{ key: "rating", value: Float(4.5) },
			{ key: "description", value: Null },
		])
}

# Nested mappings and sequences parse by indentation.
expect {
	actual =
		Yaml.parse_str(
			\\site:
			\\  title: Roc
			\\  tags:
			\\    - parser
			\\    - yaml
			,
			{},
		)?

	actual
		== Mapping([
			{
				key: "site",
				value: Mapping([
					{ key: "title", value: Text("Roc") },
					{ key: "tags", value: Sequence([Text("parser"), Text("yaml")]) },
				]),
			},
		])
}

# Sequence items may be compact mappings.
expect {
	actual =
		Yaml.parse_str(
			\\people:
			\\  - name: Ada
			\\    active: true
			\\  - name: Grace
			,
			{},
		)?

	actual
		== Mapping([
			{
				key: "people",
				value: Sequence([
					Mapping([{ key: "name", value: Text("Ada") }, { key: "active", value: Bool(True) }]),
					Mapping([{ key: "name", value: Text("Grace") }]),
				]),
			},
		])
}

# Flow collections support concise config values.
expect {
	actual = Yaml.parse_str("ports: [80, 443]\nlabels: { tier: web, public: true }", {})?

	actual
		== Mapping([
			{ key: "ports", value: Sequence([Int(80), Int(443)]) },
			{ key: "labels", value: Mapping([{ key: "tier", value: Text("web") }, { key: "public", value: Bool(True) }]) },
		])
}

# Quotes preserve scalar strings and comment markers.
expect {
	actual = Yaml.parse_str("enabled: \"true\"\nmessage: 'it''s # text' # comment", {})?
	actual == Mapping([{ key: "enabled", value: Text("true") }, { key: "message", value: Text("it's # text") }])
}

# Optional document markers work for Markdown frontmatter bodies.
expect {
	actual = Yaml.parse_str("---\ntitle: Post\n...", {})?
	actual == Mapping([{ key: "title", value: Text("Post") }])
}

# Blank and comment-only lines are skipped for structure but still count for
# diagnostics, including after an explicit document end.
expect {
	["\r", "\n", "\r\n"].all(
		|br| {
			source = Str.join_with(["---", "a: |-", "  # content", "  last", "...", "", "  # ignored", ""], br)
			location = Text({ line: 8, column: 3, offset: source.count_utf8_bytes() + 2 })
			Yaml.parse_str(source, {}) == Ok(Mapping([{ key: "a", value: Text("# content\nlast") }])) and Yaml.parse_str("${source}  b: c", {}) == Err(InvalidYaml({ location, path: [], problem: MultipleDocumentsUnsupported }))
		},
	)
}

# Duplicate mapping keys fail.
expect Yaml.parse_str("name: first\nname: second", {}).is_err()

# Tabs used for indentation fail.
expect Yaml.parse_str("root:\n\tchild: value", {}).is_err()

# Advanced YAML features fail explicitly.
expect Yaml.parse_str("value: &anchor text", {}).is_err()

# Multiple documents are outside the supported subset.
expect Yaml.parse_str("one: 1\n---\ntwo: 2", {}).is_err()

# Plain strings containing dots or the letter e are not mistaken for floats.
expect {
	actual = Yaml.parse_str("file: .git\nname: release", {})?
	actual == Mapping([{ key: "file", value: Text(".git") }, { key: "name", value: Text("release") }])
}

# Plain scalars resolve with the YAML 1.2 core schema; everything else is a string.
expect {
	actual = Yaml.parse_str("[1.2.3, 1e, nUlL, tRUE, 0x1F, 0o17, 1., .5, -1.5e2, .inf, -.Inf, 1_000, 0X1]", {})?
	actual
		== Sequence([
			Text("1.2.3"),
			Text("1e"),
			Text("nUlL"),
			Text("tRUE"),
			Int(31),
			Int(15),
			Float(1.0),
			Float(0.5),
			Float(-150.0),
			Float(F64.infinity),
			Float(-F64.infinity),
			Text("1_000"),
			Text("0X1"),
		])
}

# Not-a-number resolves to a float.
expect {
	match Yaml.parse_str(".nan", {}) {
		Ok(Float(value)) => F64.is_nan(value)
		_ => False
	}
}

# Sequence entries may be compact nested sequences.
expect {
	actual = Yaml.parse_str("- - a\n  - b\n- - - c\n", {})?
	actual == Sequence([Sequence([Text("a"), Text("b")]), Sequence([Sequence([Text("c")])])])
}

# Mapping values may be sequences at the key's own indentation.
expect {
	actual = Yaml.parse_str("steps:\n- run: a\n  name: x\n- b\nnext: 1\n", {})?
	actual
		== Mapping([
			{ key: "steps", value: Sequence([Mapping([{ key: "run", value: Text("a") }, { key: "name", value: Text("x") }]), Text("b")]) },
			{ key: "next", value: Int(1) },
		])
}

# A byte order mark is not content; control characters are rejected.
expect {
	actual = Yaml.parse_str("\u(FEFF)value: one\n", {})?
	actual == Mapping([{ key: "value", value: Text("one") }]) and Yaml.parse_str("value: a\u(0)b", {}).is_err() and Yaml.parse_str("v: \u(85)", {}).is_ok()
}

# The root node may start on the document start line, but not a block collection.
expect {
	actual = Yaml.parse_str("--- |1-\n x\n", {})?
	plain = Yaml.parse_str("---\tscalar\n", {})?
	actual == Text("x") and plain == Text("scalar") and Yaml.parse_str("--- a: b\n", {}).is_err()
}

# Indicators cannot start plain scalars, and plain scalars cannot hold ": ".
expect {
	invalid = ["value: ]", "[-]", "[-, -]", "- [ : empty key ]", "a: b: c: d", "&a: key", "a: -"]
	valid = Yaml.parse_str("a: ?x\n?y: -z\n", {})?
	invalid.all(|text| Yaml.parse_str(text, {}).is_err()) and valid == Mapping([{ key: "a", value: Text("?x") }, { key: "?y", value: Text("-z") }])
}

# A tab may separate a sequence dash from a scalar, but not from a nested collection.
expect {
	actual = Yaml.parse_str("-\t-1\n", {})?
	actual == Sequence([Int(-1)]) and Yaml.parse_str("-\t-\n", {}).is_err() and Yaml.parse_str("- \t-\n", {}).is_err()
}

# Flow collections count toward the nesting limit.
expect {
	deep = Str.concat(Str.repeat("[", 150), Str.repeat("]", 150))
	shallow = Str.concat(Str.repeat("[", 50), Str.repeat("]", 50))
	Yaml.parse_str(deep, {}).is_err() and Yaml.parse_str(shallow, {}).is_ok() and Yaml.parse_str(Str.concat("a:\n  b: ", deep), {}).is_err()
}

# A quoted scalar ends at its real closing quote; anything after it is an error.
expect {
	stray = Yaml.parse_str("v: \"a\\\\\"\"", {})
	trailing = Yaml.parse_str("v: \"a\" x", {})
	single = Yaml.parse_str("v: 'it''s'", {})?
	message = |result| when_error(result)
	stray.is_err() and message(trailing) == Ok(TrailingQuotedContent('"')) and single == Mapping([{ key: "v", value: Text("it's") }])
}

# Errors name the unsupported feature rather than a symptom.
expect {
	directive = when_error(Yaml.parse_str("%YAML 1.2\n---\na: 1\n", {}))
	continued = when_error(Yaml.parse_str("a: one\n  two\n", {}))
	directive == Ok(DirectivesUnsupported) and continued == Ok(MultilinePlainScalarUnsupported)
}

# Syntax errors report their source location.
expect {
	match Yaml.parse_str("root:\n\tchild: value", {}) {
		Err(InvalidYaml(problem)) => yaml_position(problem).line == 2 and yaml_position(problem).column == 1
		Ok(_) => False
	}
}

# Root sequences and empty entries are supported.
expect {
	actual = Yaml.parse_str("- first\n-\n- third", {})?
	actual == Sequence([Text("first"), Null, Text("third")])
}

# CRLF input and comment-only lines are ignored correctly.
expect {
	actual = Yaml.parse_str("# config\r\nname: roc-parser\r\n", {})?
	actual == Mapping([{ key: "name", value: Text("roc-parser") }])
}

# Nested flow collections keep quoted commas inside strings.
expect {
	actual = Yaml.parse_str("value: [{ name: 'one,two' }, [1, 2]]", {})?
	actual == Mapping([{ key: "value", value: Sequence([Mapping([{ key: "name", value: Text("one,two") }]), Sequence([Int(1), Int(2)])]) }])
}

# Double-quoted strings support common escapes.
expect {
	actual = Yaml.parse_str("message: \"first\\nsecond\"", {})?
	actual == Mapping([{ key: "message", value: Text("first\nsecond") }])
}

# Double-quoted strings support every YAML 1.2 escape, including Unicode.
expect {
	actual = Yaml.parse_str("v: \"\\x41\\u00e9\\U0001F600\\/\\_\\0\"", {})?
	actual == Mapping([{ key: "v", value: Text("Aé😀/\u(a0)\u(0)") }])
}

# Unsupported escapes before a multi-byte character fail instead of crashing.
expect {
	match Yaml.parse_str("v: \"\\é\"", {}) {
		Err(InvalidYaml({ problem, .. })) => problem == InvalidEscape("é")
		_ => False
	}
}

# Surrogate and short Unicode escapes are rejected.
expect Yaml.parse_str("v: \"\\uD800\"", {}).is_err() and Yaml.parse_str("v: \"\\u12\"", {}).is_err()

# Block scalars parse as multiline strings, including folded style.
expect {
	actual =
		Yaml.parse_str(
			\\description: |
			\\  first line
			\\  second line
			\\summary: >
			\\  one
			\\  two
			,
			{},
		)?

	actual
		== Mapping([
			{ key: "description", value: Text("first line\nsecond line\n") },
			{ key: "summary", value: Text("one two") },
		])
}

# A block scalar's final line without a line break gets no newline, even when kept.
expect {
	clip = Yaml.parse_str("a: |\n  x", {})?
	keep = Yaml.parse_str("a: |+\n  x", {})?
	clip == Mapping([{ key: "a", value: Text("x") }]) and keep == clip
}

# Keep chomping at the end of input keeps exactly the trailing line breaks.
expect {
	actual = Yaml.parse_str("a: |+\n  x\n\n", {})?
	actual == Mapping([{ key: "a", value: Text("x\n\n") }])
}

# Block scalars without content lines are empty unless kept.
expect {
	clip = Yaml.parse_str("a: |\n\n", {})?
	keep = Yaml.parse_str("a: |+\n\n\n", {})?
	clip == Mapping([{ key: "a", value: Text("") }]) and keep == Mapping([{ key: "a", value: Text("\n\n") }])
}

# Tabs after the indentation are block scalar content, not indentation.
expect {
	actual = Yaml.parse_str("a: |\n  x\n  \ty\n", {})?
	actual == Mapping([{ key: "a", value: Text("x\n\ty\n") }])
}

# Whitespace beyond the content indentation on an otherwise empty line is content.
expect {
	actual = Yaml.parse_str("a: |\n  x\n   \t\n  y\n", {})?
	actual == Mapping([{ key: "a", value: Text("x\n \t\ny\n") }])
}

# Folding drops the line break before empty lines between text lines.
expect {
	actual = Yaml.parse_str("a: >\n  a\n\n\n  b\n", {})?
	actual == Mapping([{ key: "a", value: Text("a\n\nb\n") }])
}

# Final whitespace without a line break still ends its line (yaml-test-suite JEF9, L24T).
expect {
	keep = Yaml.parse_str("- |+\n   ", {})?
	clip = Yaml.parse_str("foo: |\n  x\n   ", {})?
	keep == Sequence([Text("\n")]) and clip == Mapping([{ key: "foo", value: Text("x\n \n") }])
}

# Spaces and a tab form a content line that sets the indentation (R4YG, Y79Y).
expect {
	actual = Yaml.parse_str("foo: |\n \t\nbar: 1\n", {})?
	actual == Mapping([{ key: "foo", value: Text("\t\n") }, { key: "bar", value: Int(1) }])
}

# A tab-only line cannot end a block scalar (Y79Y).
expect Yaml.parse_str("foo: |\n\t\nbar: 1\n", {}).is_err()

# Block scalars at the document root may start in column 0, until a document marker.
expect {
	actual = Yaml.parse_str("|\na\n...\n", {})?
	actual == Text("a\n")
}

# Lone carriage returns are line breaks.
expect {
	actual = Yaml.parse_str("value: |\r  one\r  two\r", {})?
	actual == Mapping([{ key: "value", value: Text("one\ntwo\n") }])
}

# Compact mappings in sequence entries are indented by the spaces after "-"
# (YAML 1.2 8.2.1: here the mapping, and so the indicator, is relative to column 4).
expect {
	actual = Yaml.parse_str("-   value: |2\n      a\n    next: done\n", {})?
	actual == Sequence([Mapping([{ key: "value", value: Text("a\n") }, { key: "next", value: Text("done") }])])
}

# Quotes and brackets inside plain scalars are ordinary text.
expect {
	actual = Yaml.parse_str("k: it's # comment\nit's: \"q\" # c\na[b: x]{\nlist: [a, 'b''c', \"d, e\"]\n", {})?
	actual
		== Mapping([
			{ key: "k", value: Text("it's") },
			{ key: "it's", value: Text("q") },
			{ key: "a[b", value: Text("x]{") },
			{ key: "list", value: Sequence([Text("a"), Text("b'c"), Text("d, e")]) },
		])
}

# Indicator-like text inside a plain scalar does not start a quoted scalar.
expect {
	actual = Yaml.parse_str("{_? -  ': 1, b: 2}", {})?
	actual == Mapping([{ key: "_? -  '", value: Int(1) }, { key: "b", value: Int(2) }])
}

# A dash inside plain text is not an indicator that can start a quoted scalar.
expect {
	actual = Yaml.parse_str("b- \"q: x\n", {})?
	actual == Mapping([{ key: "b- \"q", value: Text("x") }])
}

# A tab before a document marker is not a document marker.
expect Yaml.parse_str("\t---\na: 1", {}).is_err()

# Leading empty lines may not be indented more than detected block content.
expect Yaml.parse_str("a: |\n    \n  x\n", {}).is_err()

# Chomping indicators are supported for block scalars.
expect {
	actual = Yaml.parse_str("note: |-\n  hello", {})?
	actual == Mapping([{ key: "note", value: Text("hello") }])
}

# Block scalar content keeps blank lines and # characters literally.
expect {
	actual = Yaml.parse_str("text: |\n  # not a comment\n\n  after\n", {})?
	actual == Mapping([{ key: "text", value: Text("# not a comment\n\nafter\n") }])
}

# Explicit block indentation indicators are supported.
expect {
	actual = Yaml.parse_str("script: |2-\n  echo one\n  echo two\nnext: done", {})?

	actual
		== Mapping([
			{ key: "script", value: Text("echo one\necho two") },
			{ key: "next", value: Text("done") },
		])
}

# Folded blocks preserve line breaks around indented continuation lines.
expect {
	actual = Yaml.parse_str("text: >\n  intro\n    code\n  outro\n", {})?
	actual == Mapping([{ key: "text", value: Text("intro\n  code\noutro\n") }])
}

# Malformed flow collections still fail.
expect Yaml.parse_str("values: [one, two", {}).is_err()

# Doc examples.
expect Yaml.parse_str("draft: false", {}) == Ok(Mapping([{ key: "draft", value: Bool(False) }]))
expect Yaml.to_inspect(Sequence([Int(1), Text("a")])) == "Sequence([Int(1), Text(\"a\")])"

# Null spellings and an empty value all parse as Null.
expect Yaml.parse_str("a: null\nb: ~\nc:\n", {}) == Ok(Mapping([{ key: "a", value: Null }, { key: "b", value: Null }, { key: "c", value: Null }]))

# Doc examples for the tree helpers and the parser.
expect Yaml.parse_str("title: Post", {}).map_ok(|doc| doc.get("title")) == Ok(Ok(Text("Post")))
expect Yaml.parse_str("[a, b]", {}).map_ok(|doc| doc.at(1)) == Ok(Ok(Text("b")))
expect Yaml.parse_str("[1, 2]", {}).map_ok(|doc| doc.as_list()) == Ok(Ok([Int(1), Int(2)]))
expect (Yaml.parser({})).parse_str("a: 1") == Ok(Mapping([{ key: "a", value: Int(1) }]))

expect {
	doc = Yaml.parse_str("jobs:\n  build:\n    steps: [checkout, test]\n", {})?
	doc.get_path(["jobs", "build", "steps", "1"]) == Ok(Text("test"))
}

# Helpers report a missing key, index or path segment, and a wrong type.
expect {
	doc = Yaml.parse_str("a: 1\nb: [true]\nc: text\n", {})?
	checks = [
		doc.get("z") == Err(Missing),
		doc.at(0) == Err(Missing),
		doc.get_path(["b", "x"]) == Err(Missing),
		doc.get_path(["b", "1"]) == Err(Missing),
		doc.get_path([]) == Ok(doc),
		doc.get("a").map_ok(|v| v.as_i64()) == Ok(Ok(1)),
		doc.get("a").map_ok(|v| v.as_str()) == Ok(Err(WrongType)),
		doc.get_path(["b", "0"]).map_ok(|v| v.as_bool()) == Ok(Ok(True)),
		doc.get("c").map_ok(|v| v.as_list()) == Ok(Err(WrongType)),
	]
	checks.all(|ok| ok)
}

# Parser failures carry the byte offset of the reported location.
expect {
	match (Yaml.parser({})).parse_str("a: 1\nb: [x\n") {
		Err(ParseError(error)) => DiagnosticCore.byte_offset(error.location) == Ok(8)
		Ok(_) => False
	}
}

expect {
	match (Yaml.parser({})).parse_str("\u(FEFF)é: [x\n") {
		Err(ParseError(error)) => DiagnosticCore.byte_offset(error.location) == Ok(7)
		Ok(_) => False
	}
}

# Inspection escapes control characters, quotes and interpolation.
expect Yaml.to_inspect(Text("a\u(0)\n\u(1b)\"\\\u(85)é")) == "Text(\"a\\u(00)\\n\\u(1b)\\\"\\\\\\u(85)é\")"
expect Yaml.to_inspect(Mapping([{ key: "k\t", value: Bool(True) }])) == "Mapping([{ key: \"k\\t\", value: Bool(True) }])"

# Trees can be hashed.
expect {
	doc = Yaml.parse_str("a: [1, x]", {})?
	set = Set.empty().insert(doc).insert(doc)
	set.len() == 1
}

# Decoding: the doc example.
DocConfig : { name : Str, version : Str, port : U16, debug : Try(Bool, [Missing]) }

expect {
	config : Try(DocConfig, [InvalidYaml(Yaml.Error)])
	config = Yaml.decode_str("name: app\nversion: 1.10\nport: 8080\n", {})
	config == Ok({ name: "app", version: "1.10", port: 8080, debug: Err(Missing) })
}

expect {
	result : Try({ user_id : U64 }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("user-id: 7\n", { keys: KebabCase, unknown_keys: Reject })
	result == Ok({ user_id: 7 })
}

# Decoding nested records, lists, tuples, dicts and optional fields.
Service : {
	image : Str,
	ports : List(U16),
	env : Dict(Str, Str),
	limits : { cpu : F64, memory : Str },
	pair : (Str, I64),
	replicas : Try(U8, [Missing]),
	command : Try(Str, [Null]),
}

expect {
	text = "image: \"nginx:1.25\"\nports: [80, 0x1BB]\nenv:\n  MODE: production\n  LEVEL: 3\nlimits: { cpu: .5, memory: 512Mi }\npair:\n  - x\n  - -4\ncommand: ~\nextra: ignored\n"
	result : Try(Service, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str(text, {})
	expected_env = Dict.empty().insert("MODE", "production").insert("LEVEL", "3")
	result == Ok({ image: "nginx:1.25", ports: [80, 443], env: expected_env, limits: { cpu: 0.5, memory: "512Mi" }, pair: ("x", -4), replicas: Err(Missing), command: Err(Null) })
}

# Plain scalars resolve per target: text keeps its spelling, numbers and booleans follow the core schema.
expect {
	result : Try({ a : Str, b : Str, c : F64, d : Bool, e : I8, f : Dec, g : U128 }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("a: 1.10\nb: true\nc: 7\nd: FALSE\ne: +12\nf: 1.25\ng: 99999999999999999999\n", {})
	result == Ok({ a: "1.10", b: "true", c: 7.0, d: False, e: 12, f: 1.25, g: 99999999999999999999 })
}

expect {
	result : Try({ e : I8 }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("e: -0o0\n", {})
	result == Err(InvalidYaml({ problem: TypeMismatch({ expected: IntegerValue, actual: PlainScalar("-0o0") }), location: Text({ offset: 3, line: 1, column: 4 }), path: [] }))
}

# Type mismatches report the value's location.
expect {
	result : Try({ port : U16 }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("port: \"80\"\n", {})
	result == Err(InvalidYaml({ problem: TypeMismatch({ expected: IntegerValue, actual: QuotedScalar("80") }), location: Text({ offset: 6, line: 1, column: 7 }), path: [] }))
}

expect {
	result : Try({ port : U8 }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("port: 300\n", {})
	result == Err(InvalidYaml({ problem: IntegerOutOfRange({ value: "300", target: U8 }), location: Text({ offset: 6, line: 1, column: 7 }), path: [] }))
}

expect {
	result : Try({ name : Str }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("name:\n", {})
	result == Err(InvalidYaml({ problem: TypeMismatch({ expected: StringValue, actual: NullValue }), location: Text({ offset: 5, line: 1, column: 6 }), path: [] }))
}

expect {
	result : Try({ tags : List(Str) }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("tags:\n  a: b\n", {})
	result == Err(InvalidYaml({ problem: TypeMismatch({ expected: SequenceValue, actual: MappingValue }), location: Text({ offset: 8, line: 2, column: 3 }), path: [] }))
}

# A missing required field comes from the compiler-generated parser.
expect {
	result : Try({ name : Str, port : U16 }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("name: app\n", {})
	result == Err(InvalidYaml({ problem: MissingRequiredField("port"), location: Unavailable(NotRetained), path: [Key("port")] }))
}

# Null decodes as an empty collection, and an empty document as an empty record.
expect {
	result : Try({ tags : List(Str), labels : Dict(Str, Str), extra : Try(Str, [Missing]) }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("tags:\nlabels: ~\n", {})
	empty : Try({ extra : Try(Str, [Missing]) }, [InvalidYaml(Yaml.Error)])
	empty = Yaml.decode_str("", {})
	result == Ok({ tags: [], labels: Dict.empty(), extra: Err(Missing) }) and empty == Ok({ extra: Err(Missing) })
}

# Unknown keys are skipped, including whole nested collections, unless rejected.
expect {
	result : Try({ b : Str }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("a:\n  x: [1, {y: 2}]\n  z:\n    - 3\nb: kept\n", {})
	strict : Try({ b : Str }, [InvalidYaml(Yaml.Error)])
	strict = Yaml.decode_str("b: kept\nc: 1\n", { keys: SnakeCase, unknown_keys: Reject })
	result == Ok({ b: "kept" }) and strict == Err(InvalidYaml({ problem: UnknownKey("c"), location: Text({ offset: 8, line: 2, column: 1 }), path: [] }))
}

# Keys may be camelCase.
expect {
	result : Try({ user_id : U64, display_name : Str }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("userId: 1\ndisplayName: Ada\n", { keys: CamelCase, unknown_keys: Skip })
	result == Ok({ user_id: 1, display_name: "Ada" })
}

# Tuples need exactly their length; tags decode from their names; dicts may have integer keys.
expect {
	short : Try({ p : (I64, I64) }, [InvalidYaml(Yaml.Error)])
	short = Yaml.decode_str("p: [1]\n", {})
	level : Try({ level : [Debug, Info] }, [InvalidYaml(Yaml.Error)])
	level = Yaml.decode_str("level: Info\n", {})
	bad : Try({ level : [Debug, Info] }, [InvalidYaml(Yaml.Error)])
	bad = Yaml.decode_str("level: Loud\n", {})
	codes : Try(Dict(U16, Str), [InvalidYaml(Yaml.Error)])
	codes = Yaml.decode_str("200: ok\n404: missing\n", {})
	checks = [
		short == Err(InvalidYaml({ problem: WrongSequenceLength({ expected: 2, actual: 1 }), location: Text({ offset: 3, line: 1, column: 4 }), path: [] })),
		level == Ok({ level: Info }),
		bad == Err(InvalidYaml({ problem: UnknownTag("Loud"), location: Text({ offset: 7, line: 1, column: 8 }), path: [] })),
		codes == Ok(Dict.empty().insert(200, "ok").insert(404, "missing")),
	]
	checks.all(|ok| ok)
}

# Lists of records decode from block sequences of compact mappings.
expect {
	result : Try(List({ name : Str, tags : List(Str) }), [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("- name: a\n  tags: [x]\n- name: b\n  tags: []\n", {})
	result == Ok([{ name: "a", tags: ["x"] }, { name: "b", tags: [] }])
}

# Invalid YAML fails the same way when decoding.
expect {
	result : Try({ a : Str }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("a: [x\n", {})
	result.is_err()
}

# Floats accept the special values where the type has them.
expect {
	result : Try({ a : F64, b : F32 }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("a: -.inf\nb: 1e3\n", {})
	dec : Try({ a : Dec }, [InvalidYaml(Yaml.Error)])
	dec = Yaml.decode_str("a: .inf\n", {})
	(result == Ok({ a: -F64.infinity, b: 1000.0 })) and (dec == Err(InvalidYaml({ problem: NumberOutOfRange({ value: ".inf", target: Dec }), location: Text({ offset: 3, line: 1, column: 4 }), path: [] })))
}

# A key starting with % is reported as a directive, with or without a leading --- (fuzz: yaml-raw).
expect when_error(Yaml.parse_str("%:", {})) == when_error(Yaml.parse_str("---\n%:", {}))
expect when_error(Yaml.parse_str("%-- x\n...\nx", {})) == when_error(Yaml.parse_str("---\n%-- x\n...\nx", {}))

# Source highlighting acceptance tests. The independent suites live beside
# the API so package-wide tests execute them without a testing-only export.

source_test_slice : Yaml.Tokenized, Yaml.Token -> Str
source_test_slice = |result, token| Str.from_utf8_lossy(result.source.sublist({ start: token.start, len: token.end - token.start }))

source_test_lossless : Yaml.Tokenized, List(U8) -> Bool
source_test_lossless = |result, original| {
	var $cursor = 0
	var $valid = result.source == original
	var $rebuilt = []
	for token in result.tokens {
		if token.start != $cursor or token.end <= token.start or token.end > original.len() {
			$valid = False
		} else {
			$rebuilt = $rebuilt.concat(result.source.sublist({ start: token.start, len: token.end - token.start }))
		}
		$cursor = token.end
	}
	for diagnostic in result.diagnostics {
		if diagnostic.start > diagnostic.end or diagnostic.end > original.len() {
			$valid = False
		}
	}
	$valid and $cursor == original.len() and $rebuilt == original
}

source_test_has_token : Yaml.Tokenized, Str, Yaml.TokenKind -> Bool
source_test_has_token = |result, spelling, kind| result.tokens.any(|token| token.kind == kind and source_test_slice(result, token) == spelling)

source_test_classified : Yaml.Tokenized, Str, [Key, Value, Other], [Text, Boolean, Null, Number] -> Bool
source_test_classified = |result, spelling, role, scalar| result.tokens.any(|token| source_test_slice(result, token) == spelling and token.role == role and token.scalar == scalar)

source_test_category : Yaml.Tokenized, Str, [Trivia, CommentText, PropertyName, StringText, NumericLiteral, BooleanLiteral, NullLiteral, Symbol, Name, TypeName, InvalidText] -> Bool
source_test_category = |result, spelling, expected| result.tokens.any(|token| source_test_slice(result, token) == spelling and Yaml.highlight_category(token) == expected)

expect {
	result = Yaml.tokenize_str("")
	source_test_lossless(result, []) and result.tokens.is_empty() and result.diagnostics.is_empty() and result.status == Complete
}

expect {
	source = "# café\r\non:\r\n  push: true\r\n  名称: '日本語'\r\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Complete and result.diagnostics.is_empty() and source_test_has_token(result, "# café", Comment) and source_test_classified(result, "名称", Key, Text) and source_test_has_token(result, "'日本語'", SingleQuotedScalar)
}

expect {
	result = Yaml.tokenize_str("on: off\nyes: no\nOn: ON\ntrue: false\nnull: ~\n")
	source_test_classified(result, "on", Key, Text) and source_test_classified(result, "off", Value, Text) and source_test_classified(result, "yes", Key, Text) and source_test_classified(result, "no", Value, Text) and source_test_classified(result, "On", Key, Text) and source_test_classified(result, "ON", Value, Text) and source_test_category(result, "on", PropertyName) and source_test_category(result, "false", BooleanLiteral) and source_test_category(result, "~", NullLiteral)
}

expect {
	source = "a: \"# quoted\" # comment\nb: 'it''s # text'\nc: https://example.com/manual#setup\nd: abc#def\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.tokens.keep_if(|token| token.kind == Comment).len() == 1 and source_test_has_token(result, "# comment", Comment) and source_test_has_token(result, "\"# quoted\"", DoubleQuotedScalar) and source_test_has_token(result, "'it''s # text'", SingleQuotedScalar) and source_test_has_token(result, "https://example.com/manual#setup", PlainScalar) and source_test_has_token(result, "abc#def", PlainScalar)
}

expect {
	source = "{\"on\":true, 'count': 42, nested: [null, false, {k: v}]}\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Complete and result.diagnostics.is_empty() and source_test_classified(result, "\"on\"", Key, Text) and source_test_classified(result, "true", Value, Boolean) and source_test_classified(result, "42", Value, Number) and source_test_classified(result, "nested", Key, Text) and source_test_has_token(result, "{", FlowMappingStart) and source_test_has_token(result, "}", FlowMappingEnd) and source_test_has_token(result, "[", FlowSequenceStart) and source_test_has_token(result, "]", FlowSequenceEnd) and source_test_has_token(result, ",", FlowEntry) and source_test_has_token(result, ":", MappingValue)
}

expect {
	source = "- value\n- - nested\n- key: other\nnegative: -42\ntext: -word\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.tokens.keep_if(|token| token.kind == SequenceEntry).len() == 4 and source_test_classified(result, "key", Key, Text) and source_test_classified(result, "-42", Value, Number) and source_test_has_token(result, "-word", PlainScalar)
}

expect {
	source = "? explicit\n: value\n? [a, b]\n: complex\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and source_test_has_token(result, "?", ExplicitKey) and source_test_classified(result, "explicit", Key, Text) and source_test_has_token(result, ":", MappingValue)
}

expect {
	source = "%YAML 1.2\n%TAG !e! tag:example.com,2026:\n---\nfirst: &shared !e!thing value\nsecond: *shared\n...\n---\n!!str plain\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Complete and source_test_has_token(result, "%YAML 1.2", Directive) and source_test_has_token(result, "%TAG !e! tag:example.com,2026:", Directive) and source_test_has_token(result, "---", DocumentStart) and source_test_has_token(result, "...", DocumentEnd) and source_test_has_token(result, "&shared", Anchor) and source_test_has_token(result, "*shared", Alias) and source_test_has_token(result, "!e!thing", Tag) and source_test_has_token(result, "!!str", Tag) and source_test_category(result, "&shared", Name) and source_test_category(result, "!e!thing", TypeName)
}

expect {
	source = "run: |-\n  # shell, not YAML\n  echo \"hello # world\"\nnext: >+\n  folded line\n  another line\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Complete and source_test_has_token(result, "|-", BlockScalarHeader) and source_test_has_token(result, ">+", BlockScalarHeader) and result.tokens.keep_if(|token| token.kind == Comment).is_empty() and result.tokens.any(|token| token.kind == BlockScalarContent and source_test_slice(result, token).contains("# shell, not YAML")) and source_test_classified(result, "next", Key, Text)
}

expect {
	source = "script: |2- # header comment\n  # scalar comment\n  echo ok\n\nnext: done\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and source_test_has_token(result, "|2-", BlockScalarHeader) and source_test_has_token(result, "# header comment", Comment) and result.tokens.keep_if(|token| token.kind == Comment).len() == 1 and source_test_classified(result, "next", Key, Text)
}

expect {
	source = "quoted: \"first\n  second # still quoted\"\nsingle: 'one\n  two'\nplain: first\n  second\nnext: value\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Complete and result.tokens.keep_if(|token| token.kind == Comment).is_empty() and source_test_has_token(result, "\"first\n  second # still quoted\"", DoubleQuotedScalar) and source_test_has_token(result, "'one\n  two'", SingleQuotedScalar) and source_test_classified(result, "next", Key, Text)
}

expect {
	values = ["0", "-42", "+12", "0o777", "0xABC", "1234567890123456789012345678901234567890", "1.25", "1e10000", ".inf", "-.Inf", ".NaN", ".5", "1."]
	values.all(
		|value| {
			source = Str.join_with(["value: ", value], "")
			result = Yaml.tokenize_str(source)
			source_test_lossless(result, source.to_utf8()) and source_test_classified(result, value, Value, Number) and source_test_category(result, value, NumericLiteral)
		},
	)
}

expect {
	values = ["yes", "no", "on", "off", "TRUEish", "nullish", "1_000", "0xZZ", "1e", "12:34", "0b101"]
	values.all(
		|value| {
			result = Yaml.tokenize_str(Str.join_with(["value: ", value], ""))
			source_test_classified(result, value, Value, Text) and source_test_category(result, value, StringText)
		},
	)
}

expect {
	values = ["true", "True", "TRUE", "false", "False", "FALSE"]
	values.all(|value| source_test_classified(Yaml.tokenize_str(Str.join_with(["value: ", value], "")), value, Value, Boolean))
}

expect {
	values = ["null", "Null", "NULL", "~"]
	values.all(|value| source_test_classified(Yaml.tokenize_str(Str.join_with(["value: ", value], "")), value, Value, Null))
}

expect {
	result = Yaml.tokenize_str("a: 'true'\nb: \"42\"\nc: 'null'\n")
	source_test_classified(result, "'true'", Value, Text) and source_test_classified(result, "\"42\"", Value, Text) and source_test_classified(result, "'null'", Value, Text) and source_test_category(result, "'true'", StringText)
}

expect {
	source = "a: \"unterminated"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Recovered and result.diagnostics.any(|diagnostic| diagnostic.code == UnclosedQuote)
}

expect {
	source = "a: \"bad\\q escape\"\nnext: true\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Recovered and result.diagnostics.any(|diagnostic| diagnostic.code == InvalidEscape) and source_test_classified(result, "next", Key, Text)
}

expect {
	["[one, {two: three}", "{a: [b, c]"].all(
		|source| {
			result = Yaml.tokenize_str(source)
			source_test_lossless(result, source.to_utf8()) and result.status == Recovered and result.diagnostics.any(|diagnostic| diagnostic.code == UnclosedCollection)
		},
	)
}

expect {
	["a: ]\nnext: true\n", "a: [one}\nnext: true\n"].all(
		|source| {
			result = Yaml.tokenize_str(source)
			source_test_lossless(result, source.to_utf8()) and result.status == Recovered and result.diagnostics.any(|diagnostic| diagnostic.code == UnexpectedDelimiter)
		},
	)
}

expect {
	source = "a:\n\tb: value\nnext: true\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Recovered and result.diagnostics.any(|diagnostic| diagnostic.code == InvalidIndentation)
}

expect {
	["a: |0\n  text\n", "a: >22\n  text\n", "a: |+-\n  text\n"].all(
		|source| {
			result = Yaml.tokenize_str(source)
			source_test_lossless(result, source.to_utf8()) and result.status == Recovered and result.diagnostics.any(|diagnostic| diagnostic.code == InvalidBlockHeader)
		},
	)
}

expect {
	source : List(U8)
	source = [97, 58, 32, 0, 10, 98, 58, 32, 255, 254, 10]
	result = Yaml.tokenize_bytes(source)
	source_test_lossless(result, source) and result.status == Recovered and result.diagnostics.any(|diagnostic| diagnostic.code == InvalidCharacter) and result.diagnostics.any(|diagnostic| diagnostic.code == InvalidUtf8)
}

# Every single byte, including invalid UTF-8, remains an exact source partition.
expect {
	var $valid = True
	var $value = 0.U16
	while $value < 256 {
		bytes = [$value.to_u8_wrap()]
		if !source_test_lossless(Yaml.tokenize_bytes(bytes), bytes) {
			$valid = False
		}
		$value = $value + 1
	}
	$valid
}

# Deterministic malformed byte cases exercise transitions around every byte.
expect {
	var $valid = True
	var $seed = 0.U64
	while $seed < 128 {
		var $bytes = []
		var $index = 0.U64
		while $index < 64 {
			$bytes = $bytes.append((($seed * 73 + $index * 151 + $index * $index) % 256).to_u8_wrap())
			$index = $index + 1
		}
		if !source_test_lossless(Yaml.tokenize_bytes($bytes), $bytes) {
			$valid = False
		}
		$seed = $seed + 1
	}
	$valid
}

# A common source prefix is useful throughout interactive editing, including
# prefixes ending inside UTF-8, an escape, a flow collection or a block header.
expect {
	source = "name: \"café\\n\"\nflow: [one, {two: 2}]\nrun: |-\n  echo '# text'\n".to_utf8()
	var $valid = True
	var $length = 0
	while $length <= source.len() {
		prefix = source.sublist({ start: 0, len: $length })
		if !source_test_lossless(Yaml.tokenize_bytes(prefix), prefix) {
			$valid = False
		}
		$length = $length + 1
	}
	$valid
}

# The complete issue91 workflow keeps GitHub expression text inside its YAML
# scalar. All spans, including the café UTF-8 bytes, still reference the input.
expect {
	source = Str.join_with(
		[
			"# Build and test",
			"name: \"CI #1\"",
			"on:",
			"  push:",
			"  pull_request:",
			"jobs:",
			"  test:",
			"    runs-on: \${{ matrix.os }}",
			"    timeout-minutes: 10",
			"    continue-on-error: false",
			"    strategy:",
			"      matrix:",
			"        os: [ubuntu-latest, macos-latest]",
			"    steps:",
			"      - uses: actions/checkout@0123456789abcdef0123456789abcdef01234567",
			"      - name: 'Check café'",
			"        env:",
			"          DOCS_URL: https://example.com/manual#setup",
			"        run: |-",
			"          # This is shell text inside a YAML scalar",
			"          echo \"\${{ matrix.os }}\"",
		],
		"\n",
	)
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Complete and result.diagnostics.is_empty() and source_test_classified(result, "on", Key, Text) and source_test_category(result, "on", PropertyName) and source_test_classified(result, "10", Value, Number) and source_test_classified(result, "false", Value, Boolean) and source_test_has_token(result, "https://example.com/manual#setup", PlainScalar) and source_test_has_token(result, "'Check café'", SingleQuotedScalar) and source_test_has_token(result, "\${{ matrix.os }}", PlainScalar) and result.tokens.keep_if(|token| token.kind == Comment).len() == 1
}

# Compact sequence mappings count the mapping's indentation for explicit block
# indentation; a sibling key is outside the scalar even when indented two spaces.
expect {
	source = "- run: |2\n    echo yes\n  next: true\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Complete and source_test_classified(result, "next", Key, Text) and source_test_classified(result, "true", Value, Boolean) and result.tokens.any(|token| token.kind == BlockScalarContent and source_test_slice(result, token).contains("echo yes") and !source_test_slice(result, token).contains("next"))
}

expect {
	source = "value: !<tag:yaml.org,2002:str> true\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and source_test_has_token(result, "!<tag:yaml.org,2002:str>", Tag) and source_test_classified(result, "true", Value, Boolean)
}

# Numeric escapes name Unicode scalar values, not UTF-16 surrogate halves or
# codepoints above U+10FFFF, even though every hex digit is individually valid.
expect {
	["value: \"\\uD800\"", "value: \"\\uDFFF\"", "value: \"\\U00110000\"", "value: \"\\UFFFFFFFF\""].all(
		|source| {
			result = Yaml.tokenize_str(source)
			source_test_lossless(result, source.to_utf8()) and result.status == Recovered and result.diagnostics.any(|diagnostic| diagnostic.code == InvalidEscape)
		},
	)
}

expect {
	source = "a: \"\\u0000\\uD7FF\\uE000\\U0010FFFF\"\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Complete and result.diagnostics.is_empty()
}

# Raw non-printable source characters remain visible and diagnosed even inside
# lexical constructs that otherwise consume an entire quoted string or line.
expect {
	["value: \"a\u(0)b\"\n", "value: 'a\u(1)b'\n", "# bad \u(7) comment\n", "run: |\n  echo \u(0)\n", "%YAML \u(0)\n", "value: \u(80)\n", "value: \u(FFFE)\n"].all(
		|source| {
			result = Yaml.tokenize_str(source)
			source_test_lossless(result, source.to_utf8()) and result.status == Recovered and result.diagnostics.any(|diagnostic| diagnostic.code == InvalidCharacter)
		},
	)
}

# Valid UTF-8 boundary sequences must not be mistaken for malformed bytes.
expect {
	["value: café\n", "value: \u(80)\n", "value: \u(800)\n", "value: \u(D7FF)\n", "value: \u(E000)\n", "value: \u(10000)\n", "value: \u(10FFFF)\n"].all(
		|source| {
			result = Yaml.tokenize_bytes(source.to_utf8())
			source_test_lossless(result, source.to_utf8()) and !result.diagnostics.any(|diagnostic| diagnostic.code == InvalidUtf8)
		},
	)
}

expect {
	source = "a: café\r\n次: true\r\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.tokens.any(|token| source_test_slice(result, token) == "café" and token.start == 3 and token.end == 8) and result.tokens.any(|token| source_test_slice(result, token) == "次" and token.start == 10 and token.end == 13 and token.role == Key)
}

# Exhausting the documented flow-depth budget must retain the remaining bytes
# as a usable fallback instead of dropping or attempting to recurse over them.
expect {
	var $source = ""
	var $index = 0
	while $index < 300 {
		$source = Str.join_with([$source, "["], "")
		$index = $index + 1
	}
	result = Yaml.tokenize_str($source)
	source_test_lossless(result, $source.to_utf8()) and result.status == Limited and result.diagnostics.any(|diagnostic| diagnostic.code == ResourceLimit) and result.tokens.any(|token| token.kind == Invalid)
}

# Modest repeated-input smoke catches accidental loss of progress on long
# comments, plain scalars, punctuation and many short independent documents.
expect {
	var $source = ""
	var $index = 0
	while $index < 128 {
		$source = Str.join_with([$source, "---\non: [true, false, null, 123]\nurl: https://example.com/#fragment # comment\n"], "")
		$index = $index + 1
	}
	result = Yaml.tokenize_str($source)
	source_test_lossless(result, $source.to_utf8()) and result.status == Complete and result.diagnostics.is_empty() and result.tokens.keep_if(|token| token.kind == DocumentStart).len() == 128 and result.tokens.keep_if(|token| token.kind == Comment).len() == 128
}

source_test_slices = |text, kind| {
	result = Yaml.tokenize_str(text)
	result.tokens.keep_if(|token| token.kind == kind).map(|token| result.source.sublist({ start: token.start, len: token.end - token.start }))
}

# Root block scalars may have unindented content (block indentation -1).
# YAML 1.2.2 example9.3: https://yaml.org/spec/1.2.2/#example-93-bare-documents
expect source_test_slices("|\nhello\n", BlockScalarContent) == ["hello\n".to_utf8()]
expect source_test_slices("|\n%!PS-Adobe-2.0 # Not the first line\n", BlockScalarContent) == ["%!PS-Adobe-2.0 # Not the first line\n".to_utf8()]

# Compact mappings start after the sequence indicator; |2 is relative to that.
expect source_test_slices("- run: |2\n    echo hi\n  name: step\n", BlockScalarContent) == ["    echo hi\n".to_utf8()]
expect source_test_slices("- - run: |2\n      echo hi\n    name: step\n", BlockScalarContent) == ["      echo hi\n".to_utf8()]

# The BOM is source trivia, not part of the next scalar or comment.
bom = Str.from_utf8([0xEF, 0xBB, 0xBF]) ?? ""
expect source_test_slices(bom.concat("# comment\non: true\n"), Comment) == ["# comment".to_utf8()]
expect source_test_slices(bom.concat("on: true\n"), PlainScalar) == ["on".to_utf8(), "true".to_utf8()]

# Raw controls remain invalid even inside quoted, comment or block text.
expect !Yaml.tokenize_bytes(['"', 'a', 1, 'b', '"']).diagnostics.is_empty()
expect !Yaml.tokenize_bytes(['#', ' ', 127]).diagnostics.is_empty()
expect !Yaml.tokenize_bytes(['|', '\n', ' ', ' ', 1, '\n']).diagnostics.is_empty()

# YAML's printable set excludes U+0080 but includes U+0085 as text.
expect !Yaml.tokenize_bytes([0xC2, 0x80]).diagnostics.is_empty()
expect Yaml.tokenize_bytes([0xC2, 0x85]).diagnostics.is_empty()

# Hexadecimal escape digits must encode Unicode scalar values.
expect !Yaml.tokenize_str("\"\\uD800\"").diagnostics.is_empty()
expect !Yaml.tokenize_str("\"\\U00110000\"").diagnostics.is_empty()
expect Yaml.tokenize_str("\"\\U0010FFFF\"").diagnostics.is_empty()

# Anchor names include # and : but stop before flow punctuation.
expect source_test_slices("[&a:b#c value, *a:b#c]", Anchor) == ["&a:b#c".to_utf8()]
expect source_test_slices("[&a:b#c value, *a:b#c]", Alias) == ["*a:b#c".to_utf8()]
expect source_test_slices("!<tag:example.com,2000:app/foo> value", Tag) == ["!<tag:example.com,2000:app/foo>".to_utf8()]

# Invalid verbatim tags must stay displayable and report lexical recovery.
expect !Yaml.tokenize_str("!<tag:example.com/foo bar> value").diagnostics.is_empty()
expect !Yaml.tokenize_str("!<tag:example.com/foo").diagnostics.is_empty()

expect {
	source = "- - |2\n    text\n  - next\n"
	result = Yaml.tokenize_str(source)
	source_test_lossless(result, source.to_utf8()) and result.status == Complete and result.tokens.keep_if(|token| token.kind == SequenceEntry).len() == 3 and source_test_has_token(result, "next", PlainScalar) and result.tokens.any(|token| token.kind == BlockScalarContent and source_test_slice(result, token).contains("text") and !source_test_slice(result, token).contains("next"))
}

# Structured generation exercises valid YAML paths that arbitrary byte fuzzing
# rarely reaches: mixed collections, nested jobs, block scripts, scalar types,
# source widths, comments and line endings. Expected categories are model data.
expect {
	values = [
		{ spelling: "123456789012345678901234567890", scalar: Number },
		{ spelling: "1e10000", scalar: Number },
		{ spelling: "0xABC", scalar: Number },
		{ spelling: "true", scalar: Boolean },
		{ spelling: "NULL", scalar: Null },
		{ spelling: "on", scalar: Text },
		{ spelling: "'false'", scalar: Text },
		{ spelling: "\"42\"", scalar: Text },
		{ spelling: "https://example.com/#fragment", scalar: Text },
	]
	["\n", "\r\n"].all(
		|ending| ["  ", "    "].all(
			|unit| values.all(
				|value| {
					base = Str.join_with([unit, unit], "")
					source = Str.join_with(
						[
							"---",
							"on:",
							"  push:",
							"jobs:",
							Str.join_with([unit, "test:"], ""),
							Str.join_with([base, "count: ", value.spelling], ""),
							Str.join_with([base, "nested: [{\"name\": \"quoted # text\"}, true, null]"], ""),
							Str.join_with([base, "url: https://example.com/#fragment"], ""),
							Str.join_with([base, "run: |2-"], ""),
							Str.join_with([base, "  # shell text"], ""),
							Str.join_with([base, "  echo café"], ""),
							Str.join_with([base, "next: done # YAML comment"], ""),
						],
						ending,
					)
					result = Yaml.tokenize_str(source)
					source_test_lossless(result, source.to_utf8()) and result.status == Complete and result.diagnostics.is_empty() and source_test_classified(result, value.spelling, Value, value.scalar) and source_test_classified(result, "on", Key, Text) and source_test_classified(result, "next", Key, Text) and source_test_has_token(result, "https://example.com/#fragment", PlainScalar) and source_test_has_token(result, "\"quoted # text\"", DoubleQuotedScalar) and result.tokens.keep_if(|token| token.kind == Comment).len() == 1 and result.tokens.any(|token| token.kind == BlockScalarContent and source_test_slice(result, token).contains("# shell text") and !source_test_slice(result, token).contains("next"))
				},
			),
		),
	)
}

expect {
	result = Yaml.tokenize_bytes([0xFF])
	result.status == Recovered and result.tokens.all(|token| token.scalar == Text) and result.diagnostics.any(|diagnostic| diagnostic.code == InvalidUtf8)
}

# Quotations use semantic parsing, including multiline literals and typed decoding.
expect {
	document : Yaml
	document =
		\\enabled: true
		\\items: [1, 2]
	document.get("enabled") == Ok(Bool(True))
}

expect {
	config : Yaml.Decoded({ version : Str, maximum : U128 })
	config = "version: 1.10\nmaximum: 340282366920938463463374607431768211455\n"
	config.value == { version: "1.10", maximum: 340282366920938463463374607431768211455 }
}

expect {
	yaml_quote_validate({ source: "mode: ON", name: "config.yaml" }) == Err(BadQuotedBytes("config.yaml:1:7: YAML: LegacyBoolean(\"ON\")"))
}

expect yaml_quote_validate({ source: "" }) == Ok(Null)

expect {
	yaml_quote_validate({ source: "on: 'off'\nno: \"YES\"\n" }) == Yaml.parse_str("on: 'off'\nno: \"YES\"\n", {}).map_err(|_| BadQuotedBytes("unexpected parse error"))
}

expect {
	source = "nested:\n  - yes\n"
	yaml_quote_validate({ source, lints: { legacy_booleans: False } }) == Yaml.parse_str(source, {}).map_err(|_| BadQuotedBytes("unexpected parse error"))
}

expect {
	match yaml_quote_validate({ source: "mode: yes\nbroken: [", name: "bad.yaml" }) {
		Err(BadQuotedBytes(message)) => message.starts_with("bad.yaml:2:") and !message.contains("LegacyBoolean")
		Ok(_) => False
	}
}

expect {
	result : Try({ user_id : U64 }, [BadQuotedBytes(Str)])
	result = yaml_quote_validate_as({ source: "userId: 18446744073709551615\nextra: ignored", keys: CamelCase })
	result == Ok({ user_id: 18446744073709551615 })
}

expect {
	result : Try({ user_id : U64 }, [BadQuotedBytes(Str)])
	result = yaml_quote_validate_as({ source: "user-id: 7\nextra: ignored", name: "strict.yaml", keys: KebabCase, unknown_keys: Reject })
	match result {
		Err(BadQuotedBytes(message)) => message.starts_with("strict.yaml:2:") and message.contains("extra")
		Ok(_) => False
	}
}

expect {
	result : Try({ required : Str }, [BadQuotedBytes(Str)])
	result = yaml_quote_validate_as({ source: "{}", name: "missing.yaml" })
	match result {
		Err(BadQuotedBytes(message)) => message.starts_with("missing.yaml: YAML:") and message.contains("required")
		Ok(_) => False
	}
}

CheckedYamlFailure := [Never].{
	parser_for : Yaml.Format([InvalidYaml(Yaml.Error), CustomYamlFailure(Str), ..errors]) -> (Yaml.Cursor -> Try({ value : CheckedYamlFailure, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), CustomYamlFailure(Str), ..errors]))
	parser_for = |_| |_| Err(CustomYamlFailure("custom detail"))
}

expect {
	result : Try(CheckedYamlFailure, [BadQuotedBytes(Str)])
	result = yaml_quote_validate_as({ source: "anything" })
	match result {
		Err(BadQuotedBytes(message)) => message.contains("CustomYamlFailure") and message.contains("custom detail")
		Ok(_) => False
	}
}

# A closed native problem union can retain its domain when embedded in text.
expect {
	parser = Parser.Utf8.string("config: ").skip(Yaml.parser({}).map_problem(|problem| YamlProblem(problem)))
	(parser).parse_str("config: x: 1") == Ok("config: ")
}
expect {
	parser = Parser.Utf8.string("config: ").skip(Yaml.parser({}).map_problem(|problem| YamlProblem(problem)))
	match (parser).parse_str("config: [") {
		Err(ParseError(error)) => error.location == Text({ offset: 8, line: 1, column: 9 }) and error.problem == YamlProblem(UnclosedFlowCollection)
		_ => False
	}
}

# Render legacy line-only scanner positions without inventing a byte offset.
yaml_position : Yaml.Error -> { line : U64, column : U64 }
yaml_position = |error| match error.location {
	LineColumn(position) => position
	Text(position) => { line: position.line, column: position.column }
	_ => crash "expected retained YAML source coordinates"
}

yaml_quote_validate : Yaml.ValidationProps -> Try(Yaml, [BadQuotedBytes(Str)])
yaml_quote_validate = |props| Yaml.validate(props).map_err(|InvalidYaml(error)| checked_error(props.name, error))

yaml_quote_validate_as : Yaml.DecodeValidationProps -> Try(a, [BadQuotedBytes(Str)])
	where [a.Yaml.Parseable([InvalidYaml(Yaml.Error), ..errs])]
yaml_quote_validate_as = |props| Yaml.validate_as(props).map_err(
	|failure| match failure {
		InvalidYaml(error) => checked_error(props.name, error)
		other => Parser.Quotation.error({ name: props.name, format: "YAML", message: "decoding failed: ${Str.inspect(other)}" })
	},
)

## Configured typed parsers expose the same receiver runners as custom grammars.
expect {
	value : { port : U16 }
	value = Yaml.value_parser({}).parse_str("port: 8080")?
	value.port == 8080
}

## Missing fields retain their key and explicitly have no physical location.
expect {
	result : Try({ required : Str }, [InvalidYaml(Yaml.Error)])
	result = Yaml.decode_str("other: value", {})
	match result {
		Err(InvalidYaml(error)) => error.problem == MissingRequiredField("required") and error.location == Unavailable(NotRetained) and error.path == [Key("required")]
		Ok(_) => False
	}
}

## Upgrade retained line/column information only when its original source is present.
yaml_at_source : Str, Yaml.Error -> Yaml.Error
yaml_at_source = |source, error| {
	owned = own_yaml_error(error)
	match owned.location {
		LineColumn(position) => {
			offset = offset_of(source.to_utf8(), position.line, position.column)
			physical = Parser.Quotation.position(source, offset)
			{ ..owned, location: Text({ offset, line: physical.line, column: physical.column }) }
		}
		InputOffset(offset) => { ..owned, location: InputOffset(offset) }
		ByteOffset(offset) => { ..owned, location: ByteOffset(offset) }
		Text(position) => { ..owned, location: Text(position) }
		Unavailable(reason) => { ..owned, location: Unavailable(reason) }
	}
}

## Preserve authored source identity while adding byte coordinates that are known here.
yaml_at_named_source : Str, Str, Yaml.Error -> Yaml.Error
yaml_at_named_source = |source, name, error| {
	located = yaml_at_source(source, error)
	has_source = located.path.any(
		|segment| match segment {
			Source(_) => True
			_ => False
		},
	)
	{ ..located, path: if (has_source) located.path else [Source(DiagnosticOwnership.own_text(name))].concat(located.path) }
}

# Native failures retain only YAML problems and original positions at complete-source boundaries.
expect {
	source = "\u(FEFF)é: [x"
	expected = DiagnosticCore.{ problem: UnclosedFlowCollection, location: Text({ offset: 7, line: 1, column: 8 }), path: [] }
	Yaml.parse_str(source, {}) == Err(InvalidYaml(expected))
}
expect {
	source = "name: café\r\nitems: ["
	expected = DiagnosticCore.{ problem: UnclosedFlowCollection, location: Text({ offset: 20, line: 2, column: 8 }), path: [] }
	parsed : Try({ items : List(Str) }, [InvalidYaml(Yaml.Error)])
	parsed = Yaml.decode_str(source, {})
	parsed == Err(InvalidYaml(expected)) and Yaml.validate({ source, name: "settings.yaml" }) == Err(InvalidYaml({ ..expected, path: [Source("settings.yaml")] }))
}
expect {
	value : Try({ level : [Debug, Info] }, [InvalidYaml(Yaml.Error)])
	value = Yaml.decode_str("é: x\r\nlevel: Loud", {})
	value == Err(InvalidYaml(DiagnosticCore.{ problem: UnknownTag("Loud"), location: Text({ offset: 14, line: 2, column: 8 }), path: [] }))
}
expect {
	cursor = Yaml.Cursor.{ events: [], pos: 0 }
	format : Yaml.Format([InvalidYaml(Yaml.Error)])
	format = YamlFormat.{ keys: SnakeCase, unknown_keys: Reject }
	expected = DiagnosticCore.{ problem: UnexpectedEnd, location: Unavailable(NotRetained), path: [] }
	format.parse_str(cursor).map_ok(|_| {}) == Err(InvalidYaml(expected)) and format.skip_record_field(cursor).map_ok(|_| {}) == Err(InvalidYaml(expected)) and format.invalid_value(cursor) == InvalidYaml(DiagnosticCore.{ problem: UndecodableValue, location: Unavailable(NotRetained), path: [] })
}

# A derived scalar participates in the enclosing record's complete error row.
YamlAge := { years : U64 }.{
	is_eq : _
	parser_for : Yaml.Format([InvalidYaml(Yaml.Error), AgeTooLarge({ max : U64, actual : U64 }), ..errors]) -> (Yaml.Cursor -> Try({ value : YamlAge, rest : Yaml.Cursor }, [InvalidYaml(Yaml.Error), AgeTooLarge({ max : U64, actual : U64 }), ..errors]))
	parser_for = |format| |cursor| {
		parsed = format.parse_u64(cursor)?
		if parsed.value > 150 {
			Err(AgeTooLarge({ max: 150, actual: parsed.value }))
		} else {
			Ok({ value: YamlAge.{ years: parsed.value }, rest: parsed.rest })
		}
	}
}
expect {
	accepted : Try({ age : YamlAge }, [InvalidYaml(Yaml.Error), AgeTooLarge({ max : U64, actual : U64 })])
	accepted = Yaml.decode_str("age: 36", {})
	rejected : Try({ age : YamlAge }, [InvalidYaml(Yaml.Error), AgeTooLarge({ max : U64, actual : U64 })])
	rejected = Yaml.decode_str("age: 151", {})
	accepted == Ok({ age: YamlAge.{ years: 36 } }) and rejected == Err(AgeTooLarge({ max: 150, actual: 151 }))
}
expect {
	parser : Parser(Parser.Utf8.Bytes, CheckedYamlFailure, [InvalidYaml(Yaml.Error), CustomYamlFailure(Str)])
	parser = Yaml.value_parser({})
	match parser.parse_str("anything") {
		Err(ParseError(error)) => error.problem == CustomYamlFailure("custom detail") and error.location == Unavailable(NotRetained) and error.path == []
		Ok(_) => False
	}
}

own_yaml_problem : Yaml.Problem -> Yaml.Problem
own_yaml_problem = |problem| match problem {
	TypeMismatch(detail) => TypeMismatch({ expected: detail.expected, actual: own_yaml_actual(detail.actual) })
	UnknownTag(text) => UnknownTag(DiagnosticOwnership.own_text(text))
	UnknownKey(text) => UnknownKey(DiagnosticOwnership.own_text(text))
	MissingRequiredField(text) => MissingRequiredField(DiagnosticOwnership.own_text(text))
	LegacyBoolean(text) => LegacyBoolean(DiagnosticOwnership.own_text(text))
	DuplicateKey(text) => DuplicateKey(DiagnosticOwnership.own_text(text))
	InvalidEscape(text) => InvalidEscape(DiagnosticOwnership.own_text(text))
	IntegerOutOfRange(detail) => IntegerOutOfRange({ value: DiagnosticOwnership.own_text(detail.value), target: detail.target })
	NumberOutOfRange(detail) => NumberOutOfRange({ value: DiagnosticOwnership.own_text(detail.value), target: detail.target })
	other => other
}

own_yaml_actual : Yaml.Actual -> Yaml.Actual
own_yaml_actual = |actual| match actual {
	MappingKey(text) => MappingKey(DiagnosticOwnership.own_text(text))
	QuotedScalar(text) => QuotedScalar(DiagnosticOwnership.own_text(text))
	PlainScalar(text) => PlainScalar(DiagnosticOwnership.own_text(text))
	other => other
}

own_yaml_error : Yaml.Error -> Yaml.Error
own_yaml_error = |error| DiagnosticCore.{ problem: own_yaml_problem(error.problem), location: error.location, path: DiagnosticOwnership.own_path(error.path) }
