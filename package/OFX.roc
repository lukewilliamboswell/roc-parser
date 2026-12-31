import DiagnosticOwnership
import Diagnostic
import Streaming
import Xml
import Parser

## Streaming banking and credit-card OFX 1.x SGML and 2.x XML statements.
## Amounts, identifiers, and timestamps remain exact strings. Unknown XML
## transaction elements are preserved in order. Unknown SGML tags are rejected
## because their omitted-close behaviour is ambiguous. DTDs are unsupported.
OFX := { statements : List(OFX.Statement) }.{

	## Compare statements in order, preserving identifiers and exact amount strings.
	is_eq : _

	## Hash the ordered statements using the same fields as equality.
	to_hash : _

	## Resource kinds enforced by bounded OFX readers.
	Resource : [HeaderBytes, TokenBytes, FieldBytes, RecordBytes, Depth, Fields, ExtensionDepth]

	## A syntax, encoding, statement, transaction or resource failure.
	Problem : [LimitExceeded({ resource : Resource, max : U64, observed : Diagnostic.Observed }), IncompleteDocument, UnfinishedStatement, TrailingContent, NonAsciiHeader, SyntaxMismatch, SelfClosingEndTag, EmptyTagName, MalformedHeaderField(Str), DuplicateHeaderField(Str), UnsupportedHeader(Str), UnsupportedDataFormat(Str), UnsupportedEncoding(Str), CompressionUnsupported, UnknownHeaderField(Str), InconsistentHeader, EncodingCharsetMismatch, UnsupportedCharset(Str), HeaderEncodingMismatch, NonAsciiByte, UnexpectedText, InvalidCharacterData, InvalidEncoding(Streaming.EncodingError), DtdUnsupported, PaddedCdataUnsupported, MalformedCommentOrCdata, SgmlCommentUnsupported, CdataPlacementUnsupported, ProcessingInstructionPlacement, PrologueOrder, MalformedXmlDeclaration, XmlDeclarationOrder, DeclarationEncodingMismatch, MalformedProcessingInstruction, UnsupportedXmlHeader, UnknownProcessingInstruction, UnsupportedDeclaration, InvalidTagName(Str), ExpectedRoot, MultipleRoots, InvestmentUnsupported, UnsupportedElement(Str), UnknownSgmlTag(Str), NestedScalar, NestedStatement, InvalidParent({ element : Str, parent : Str }), AccountOrder, DuplicateBalance(Str), NestedRecord, RecordOutsideStatement, MismatchedClosingTag({ actual : Str, expected : Try(Str, [NoOpenElement]) }), MalformedRecord, EmptyStatement, UnexpectedTransactionText, NestedTransactionScalar, InvalidSignon, UnnormalizedContext, InvalidContextCharacter, InvalidUid, InvalidWrapper, InvalidCurrency(Diagnostic.Excerpt), MissingAccountId, MissingBankId, InvalidStartTimestamp(Diagnostic.Excerpt), InvalidEndTimestamp(Diagnostic.Excerpt), UnnormalizedTransaction, ExpectedExtensionElement, DuplicateExtension(Str), ExtensionOrder(Str), InvalidTransactionCharacter, InvalidTransactionType(Str), InvalidPostedTimestamp(Diagnostic.Excerpt), InvalidAmount(Diagnostic.Excerpt), MissingTransactionId, InvalidBalance(Balance), InvalidExtensionText(Str), InvalidExtensionName(Str), ExtensionAttributesUnsupported, UnknownSgmlExtension(Str), UnrepresentableCharacter(Str), HeaderChanged, TransactionOutsideList, BalanceOutsideStatement, BalanceOrder, StatementEnded, InvalidAggregate, UnsupportedScalarField(Str), FieldAttributesUnsupported, MissingXmlDeclaration, ContextOrder(Str), SignonOrder, UnsuccessfulResponse(Str), DuplicateField(Str)]

	## The OFX problem with its location and path when available.
	Error : Diagnostic(Problem)

	## Writer wire syntax; readers detect either family.
	Syntax : [Xml203, Sgml102]

	## Auto honours the header and defaults to UTF-8.
	TextEncoding : [Auto, Utf8, Windows1252]

	## Bounded parser resources; limits are terminal errors.
	Props := { syntax : [Auto, Xml, Sgml] ?? Auto, encoding : TextEncoding ?? Auto, max_token_bytes : U64 ?? 65_536, max_record_bytes : U64 ?? 4_194_304, max_depth : U64 ?? 64, max_fields : U64 ?? 1024, errors : Streaming.RecoveryProps ?? {} }

	## XML 2.03 and UTF-8 are the default output.
	WriteProps := { syntax : Syntax ?? Xml203, encoding : Streaming.TextEncoding ?? Utf8, max_record_bytes : U64 ?? 4_194_304, chunk_bytes : U64 ?? 65_536 }

	## Account identifiers preserve leading zeroes. Empty optional fields are absent.
	Account : { bank_id : Str, branch_id : Str, account_id : Str, account_type : Str, key : Str }

	## Statement metadata emitted before its first transaction or balance.
	Status : { code : Str, severity : Str, message : Str }

	## Supported response metadata preserved across dialect conversion.
	Header : { old_uid : Str, new_uid : Str, server_date : Str, language : Str, org : Str, fid : Str }

	## Statement wrapper identity and successful response status.
	Context : { kind : [Bank, CreditCard], currency : Str, account : Account, start : Str, end : Str, transaction_id : Str, status : Status, header : Header }

	## Exact financial values with supported extension elements in source order.
	Transaction : { type : Str, posted : Str, amount : Str, id : Str, name : Str, memo : Str, check_number : Str, extensions : List(Xml.Node) }

	## Exact amount and timestamp.
	Balance : { amount : Str, as_of : Str }

	## Bounded logical reader/writer items.
	Event : [StatementStart(Context), Transaction(Transaction), LedgerBalance(Balance), AvailableBalance(Balance), StatementEnd]

	## Whole-document convenience representation.
	Statement : { context : Context, transactions : List(Transaction), ledger_balance : Try(Balance, [Missing]), available_balance : Try(Balance, [Missing]) }

	## Configure bounded statement events for the common streaming API.
	decoder : Props -> Streaming.Decoder(State, Event, [InvalidOfx(Error)])
	decoder = |props| Streaming.decoder({ initial_state: initial(props), step: |state, bytes, end| Streaming.map_step_error(advance(state, bytes, end), |error| InvalidOfx(error)), errors: props.errors })

	## Configure atomic item validation and document finalization.
	encoder : WriteProps -> Streaming.Encoder(WriteState, Event, [InvalidOfx(Error)])
	encoder = |props| Streaming.encoder({ initial_state: initial_writer(props), encode: |state, event| write_event(state, event).map_ok(|result| { state: result.writer, bytes: result.bytes }), finish: finish_writer, chunk_bytes: props.chunk_bytes })

	## Collect a complete encoded document with encounter-order fail-fast errors.
	parse_bytes : List(U8), Props -> Try(OFX, [InvalidOfx(Error)])
	parse_bytes = |bytes, props| {
		match xml_whole(bytes, props) {
			Ok(document) => Ok(document)
			Err(UseStreaming) => collect_bytes(bytes, props)
		}
	}

	## Parse already decoded UTF-8; contradictory encoding headers fail.
	parse_str : Str, Props -> Try(OFX, [InvalidOfx(Error)])
	parse_str = |source, props| parse_bytes(source.to_utf8(), { ..props, encoding: Utf8 })

	## Complete OFX document as a byte combinator.
	parser : Props -> Parser(Parser.Utf8.Bytes, OFX, Problem)
	parser = |props| Parser.custom(
		|bytes| match parse_bytes(bytes, props) {
			Ok(value) => Ok({ value, rest: [] })
			Err(InvalidOfx(error)) => Err(ParseError(Diagnostic.{ location: InputOffset(text_position(error).offset), path: error.path, problem: error.problem }))
		},
	)

	## Compilation-time validation options.
	ValidationProps := { source : Str, name : Str ?? "<literal>", options : Props ?? {} }

	## Validate imported or quoted OFX.
	validate : ValidationProps -> Try(OFX, [InvalidOfx(Error)])
	validate = |props| parse_bytes(props.source.to_utf8(), { ..props.options, encoding: Utf8 }).map_err(|InvalidOfx(error)| InvalidOfx({ ..error, path: [Source(DiagnosticOwnership.own_text(props.name))].concat(error.path) }))

	## Checked literal conversion.
	from_quote : Str -> Try(OFX, [BadQuotedBytes(Str)])
	from_quote = |source| validate({ source: source }).map_err(
		|InvalidOfx(error)| {
			position = Diagnostic.line_column(error.location) ?? { line: 1, column: 1 }
			Parser.Quotation.error({ name: "<literal>", format: "OFX", message: Str.inspect(error.problem), line: position.line, column: position.column })
		},
	)

	## Collect encoded output; event writing remains bounded by record size.
	encode : OFX, WriteProps -> Try(List(U8), [InvalidOfx(Error), InvalidChunkSize(Diagnostic(Streaming.ChunkSizeProblem))])
	encode = |document, props| {
		if props.chunk_bytes == 0 {
			return Err(InvalidChunkSize(Diagnostic.{ problem: BelowMinimum({ minimum: 1, actual: 0 }), location: Unavailable(NotApplicable), path: [Key("chunk_bytes")] }))
		}
		var $writer = initial_writer(props)
		var $bytes = []
		for statement in document.statements {
			var $events = [StatementStart(statement.context)].concat(statement.transactions.map(|value| Transaction(value)))
			match statement.ledger_balance {
				Ok(value) => {
					$events = $events.append(LedgerBalance(value))
				}
				Err(_) => {}
			}
			match statement.available_balance {
				Ok(value) => {
					$events = $events.append(AvailableBalance(value))
				}
				Err(_) => {}
			}
			$events = $events.append(StatementEnd)
			for event in $events {
				next = write_event($writer, event)?
				$writer = next.writer
				$bytes = $bytes.concat(next.bytes)
			}
		}
		Ok($bytes.concat(finish_writer($writer)?))
	}
}

initial_writer : OFX.WriteProps -> WriteState
initial_writer = |props| { props, opened: False, statement: False, list_open: False, kind: Bank, balances: [], header: empty_header }

finish_writer : WriteState -> Try(List(U8), [InvalidOfx(OFX.Error)])
finish_writer = |state| {
	if state.statement {
		return Err(InvalidOfx(write_error(UnfinishedStatement)))
	}
	encode_text(if (state.opened) "</OFX>\n" else "${preamble(state.props, empty_header)}<OFX></OFX>\n", state.props.encoding).map_err(|error| InvalidOfx(error))
}

Frame : { name : Str, offset : U64 }

# Statement metadata changes rarely while tokens are consumed. Keep it behind
# shared boxes so moving the lexical state does not copy all its strings.
State : { props : OFX.Props, offset : U64, line : U64, column : U64, last_cr : Bool, token : List(U8), token_mode : Bool, quote : U8, header : List(U8), header_done : Bool, syntax : OFX.Syntax, encoding : [Utf8, Windows1252, Ascii], stack : List(Frame), capture : List(U8), capture_tag : Str, capture_depth : U64, leaf : List(U8), context : Box(OFX.Context), started : Bool, in_statement : Bool, root_seen : Bool, root_closed : Bool, header_info : Box(OFX.Header), wrapper_id : Str, wrapper_status : Box(OFX.Status), status_seen : Bool, context_seen : List(Str), balances_seen : List(Str), terminal : Bool }

WriteState : { props : OFX.WriteProps, opened : Bool, statement : Bool, list_open : Bool, kind : [Bank, CreditCard], balances : List(Str), header : OFX.Header }

empty_account : OFX.Account
empty_account = { bank_id: "", branch_id: "", account_id: "", account_type: "", key: "" }

empty_context : OFX.Context
empty_context = { kind: Bank, currency: "", account: empty_account, start: "", end: "", transaction_id: "", status: { code: "", severity: "", message: "" }, header: empty_header }

empty_header : OFX.Header
empty_header = { old_uid: "NONE", new_uid: "NONE", server_date: "20000101000000", language: "ENG", org: "", fid: "" }

empty_statement : OFX.Context -> OFX.Statement
empty_statement = |context| { context, transactions: [], ledger_balance: Err(Missing), available_balance: Err(Missing) }

collect_bytes : List(U8), OFX.Props -> Try(OFX, [InvalidOfx(OFX.Error)])
collect_bytes = |bytes, props| {
	var $state = initial(props)
	var $at = 0
	var $statements = []
	var $current = empty_statement(empty_context)
	while True {
		result = advance($state, bytes.drop_first($at), Final)
		$state = result.state
		$at = $at + result.consumed
		match result.outcome {
			Item(StatementStart(context)) => {
				$current = empty_statement(context)
			}
			Item(Transaction(entry)) => {
				$current = { ..$current, transactions: $current.transactions.append(entry) }
			}
			Item(LedgerBalance(balance)) => {
				$current = { ..$current, ledger_balance: Ok(balance) }
			}
			Item(AvailableBalance(balance)) => {
				$current = { ..$current, available_balance: Ok(balance) }
			}
			Item(StatementEnd) => {
				$statements = $statements.append($current)
			}
			Failed(error) | RecordError(error) => return Err(InvalidOfx(error))
			Done => return Ok(OFX.{ statements: $statements })
			NeedInput => return Err(InvalidOfx(located_problem($state, IncompleteDocument)))
		}
	}
}

initial : OFX.Props -> State
initial = |props| { props, offset: 0, line: 1, column: 1, last_cr: False, token: [], token_mode: False, quote: 0, header: [], header_done: False, syntax: Xml203, encoding: if (props.encoding == Windows1252) Windows1252 else Utf8, stack: [], capture: [], capture_tag: "", capture_depth: 0, leaf: [], context: Box.box(empty_context), started: False, in_statement: False, root_seen: False, root_closed: False, header_info: Box.box(empty_header), wrapper_id: "", wrapper_status: Box.box({ code: "", severity: "", message: "" }), status_seen: False, context_seen: [], balances_seen: [], terminal: False }

located_problem : State, OFX.Problem -> OFX.Error
located_problem = |state, detail| Diagnostic.{ location: Text({ offset: state.offset, line: state.line, column: state.column }), path: [], problem: own_ofx_problem(detail) }

write_error : OFX.Problem -> OFX.Error
write_error = |detail| Diagnostic.{ location: Unavailable(GeneratedValue), path: [], problem: own_ofx_problem(detail) }

move : State, U8 -> State
move = |state, byte| {
	if byte == '\r' {
		{ ..state, offset: state.offset + 1, line: state.line + 1, column: 1, last_cr: True }
	}
	else if byte == '\n' {
		{ ..state, offset: state.offset + 1, line: state.line + (if (state.last_cr) 0 else 1), column: 1, last_cr: False }
	}
	else {
		{ ..state, offset: state.offset + 1, column: state.column + 1, last_cr: False }
	}
}

markup_start : Parser.Utf8.ByteClass
markup_start = Parser.Utf8.ByteClass.from_bytes(['<'])

# Apply source coordinates once per span, visiting only its line endings.
# In particular, CRLF remains one line ending even when split between calls.
move_span : State, List(U8), U64, U64 -> State
move_span = |state, bytes, start, end| {
	# A short token must not rescan the rest of a compact source chunk.
	span_bytes = bytes.take_first(end)
	var $at = start
	var $line = state.line
	var $column = state.column
	var $last_cr = state.last_cr
	while $at < end {
		next = Parser.Utf8.find_line_end(span_bytes, $at)
		if next >= end {
			break
		}
		if next > $at {
			$last_cr = False
		}
		byte = bytes.get(next) ?? 0
		if byte == '\r' {
			$line = $line + 1
			$last_cr = True
		} else {
			$line = $line + (if ($last_cr) 0 else 1)
			$last_cr = False
		}
		$column = 1
		$at = next + 1
	}
	if $at < end {
		$column = $column + end - $at
		$last_cr = False
	}
	{ ..state, offset: state.offset + end - start, line: $line, column: $column, last_cr: $last_cr }
}

# Include at most the first excess byte so limit errors keep their original
# offset and the unfinished buffer never grows to the rest of a large chunk.
bounded_end : U64, U64, U64, U64 -> U64
bounded_end = |start, end, retained, limit| {
	allowance = if (retained >= limit) 0 else limit - retained
	if end - start > allowance {
		start + allowance + 1
	} else {
		end
	}
}

# Keep the scanner's cursor and quote state in small locals. Materialize one
# token per call rather than updating the full decoder for every byte.
scan_token : List(U8), List(U8), U64, U64, U8 -> { token : List(U8), at : U64, quote : U8, complete : Bool }
scan_token = |prefix, bytes, start, end, quote| {
	joined = |index| if (index < prefix.len()) prefix.get(index) ?? 0 else bytes.get(start + index - prefix.len()) ?? 0
	available = prefix.len() + end - start
	comment = available >= 4 and joined(0) == '<' and joined(1) == '!' and joined(2) == '-' and joined(3) == '-'
	cdata = available >= 9 and joined(0) == '<' and joined(1) == '!' and joined(2) == '[' and joined(3) == 'C' and joined(4) == 'D' and joined(5) == 'A' and joined(6) == 'T' and joined(7) == 'A' and joined(8) == '['
	pi = available >= 2 and joined(0) == '<' and joined(1) == '?'
	var $at = start
	var $quote = quote
	while $at < end {
		byte = bytes.get($at) ?? 0
		$at = $at + 1
		if byte == '"' or byte == '\'' {
			$quote = if ($quote == 0) byte else if ($quote == byte) 0 else $quote
		}
		if byte == '>' {
			len = prefix.len() + $at - start
			complete = if (comment) len >= 3 and joined(len - 2) == '-' and joined(len - 3) == '-' else if (cdata) len >= 3 and joined(len - 2) == ']' and joined(len - 3) == ']' else if (pi) len >= 2 and joined(len - 2) == '?' else $quote == 0
			if complete {
				return { token: prefix.concat(bytes.sublist({ start, len: $at - start })), at: $at, quote: $quote, complete: True }
			}
		}
	}
	{ token: prefix.concat(bytes.sublist({ start, len: $at - start })), at: $at, quote: $quote, complete: False }
}

advance : State, List(U8), Streaming.InputEnd -> Streaming.Step(State, OFX.Event, OFX.Error)
advance = |state, bytes, ending| {
	if state.terminal {
		return { state, consumed: 0, outcome: Done }
	}
	var $s = state
	var $at = 0
	var $borrowed_leaf = False
	while $at < bytes.len() {
		byte = bytes.get($at) ?? 0
		if $s.header_done and $s.token_mode {
			end = bounded_end($at, bytes.len(), $s.token.len(), $s.props.max_token_bytes)
			prefix = $s.token
			$s = { ..$s, token: [] }
			scanned = scan_token(prefix, bytes, $at, end, $s.quote)
			$s = move_span($s, bytes, $at, scanned.at)
			$at = scanned.at
			$s = { ..$s, token: scanned.token, quote: scanned.quote }
			if $s.token.len() > $s.props.max_token_bytes {
				return { state: { ..$s, terminal: True }, consumed: $at, outcome: Failed(located_problem($s, LimitExceeded({ resource: TokenBytes, max: $s.props.max_token_bytes, observed: AtLeast(($s.props.max_token_bytes) + 1) }))) }
			}
			if scanned.complete {
				match consume_token($s) {
					Err(failure) => return { state: { ..failure.state, terminal: True }, consumed: $at, outcome: Failed(failure.error) }
					Ok({ state: next, outcome }) => {
						$s = { ..next, token: [], token_mode: False, quote: 0 }
						match outcome {
							Quiet => {}
							Emitted(event) => return { state: $s, consumed: $at, outcome: Item(event) }
							Rejected(error) => return { state: $s, consumed: $at, outcome: RecordError(error) }
						}
					}
				}
			}
		} else if $s.header_done and byte != '<' {
			end = bounded_end($at, bounded_end($at, Parser.Utf8.find_any(bytes, $at, markup_start), $s.leaf.len(), $s.props.max_token_bytes), $s.capture.len() + $s.leaf.len(), $s.props.max_record_bytes)
			$borrowed_leaf = $s.leaf.is_empty()
			$s = move_span($s, bytes, $at, end)
			$s = { ..$s, leaf: $s.leaf.concat(bytes.sublist({ start: $at, len: end - $at })) }
			$at = end
			if $s.leaf.len() > $s.props.max_token_bytes {
				return { state: { ..$s, terminal: True }, consumed: $at, outcome: Failed(located_problem($s, LimitExceeded({ resource: FieldBytes, max: $s.props.max_token_bytes, observed: AtLeast(($s.props.max_token_bytes) + 1) }))) }
			}
		} else {
			$s = move($s, byte)
			$at = $at + 1
			if !$s.header_done {
				if byte == '<' {
					match read_header($s) {
						Err(error) => return { state: { ..$s, terminal: True }, consumed: $at, outcome: Failed(error) }
						Ok(next) => {
							$s = { ..next, token_mode: True, token: ['<'] }
						}
					}
				} else {
					$s = { ..$s, header: $s.header.append(byte) }
					if $s.header.len() > $s.props.max_token_bytes {
						return { state: { ..$s, terminal: True }, consumed: $at, outcome: Failed(located_problem($s, LimitExceeded({ resource: HeaderBytes, max: $s.props.max_token_bytes, observed: AtLeast(($s.props.max_token_bytes) + 1) }))) }
					}
				}
			} else {
				if !$s.capture_tag.is_empty() {
					$s = { ..$s, capture: $s.capture.concat($s.leaf) }
				}
				else if !$s.leaf.is_empty() {
					match consume_text($s) {
						Err(error) => return { state: { ..$s, terminal: True }, consumed: $at, outcome: Failed(error) }
						Ok(next) => {
							$s = next
						}
					}
				}
				$s = { ..$s, leaf: [], token_mode: True, token: ['<'] }
				$borrowed_leaf = False
			}
		}
		if $s.capture.len() + $s.leaf.len() > $s.props.max_record_bytes {
			return { state: { ..$s, terminal: True }, consumed: $at, outcome: Failed(located_problem($s, LimitExceeded({ resource: RecordBytes, max: $s.props.max_record_bytes, observed: AtLeast(($s.props.max_record_bytes) + 1) }))) }
		}
	}
	if ending == Final {
		if $s.token_mode or !$s.header_done or !$s.stack.is_empty() or !$s.root_closed {
			return { state: { ..$s, terminal: True }, consumed: $at, outcome: Failed(located_problem($s, IncompleteDocument)) }
		}
		if !Str.from_utf8_lossy($s.leaf).trim().is_empty() {
			return { state: { ..$s, terminal: True }, consumed: $at, outcome: Failed(located_problem($s, TrailingContent)) }
		}
		{ state: { ..$s, terminal: True }, consumed: $at, outcome: Done }
	} else {
		if $borrowed_leaf {
			# A complete field may borrow its current chunk, but an unfinished
			# field must not keep that entire allocation alive across pulls.
			var $owned = List.with_capacity($s.leaf.len())
			for byte in $s.leaf {
				$owned = $owned.append(byte)
			}
			$s = { ..$s, leaf: $owned }
		}
		{ state: $s, consumed: $at, outcome: NeedInput }
	}
}

lower : Str -> Str
lower = |text| Str.from_utf8_lossy(text.to_utf8().map(|b| if (b >= 'A' and b <= 'Z') b + 32 else b))

read_header : State -> Try(State, OFX.Error)
read_header = |state| {
	header_bytes = if (state.header.starts_with([239, 187, 191])) state.header.drop_first(3) else state.header
	text = Str.from_utf8(header_bytes).map_err(|_| located_problem(state, NonAsciiHeader))?
	if text.to_utf8().any(|b| b > 127) {
		return Err(located_problem(state, NonAsciiHeader))
	}
	if text.trim().is_empty() {
		if state.props.syntax == Sgml {
			return Err(located_problem(state, SyntaxMismatch))
		}
		return Ok({ ..state, header_done: True })
	}
	if state.props.syntax == Xml {
		return Err(located_problem(state, SyntaxMismatch))
	}
	var $encoding = Utf8
	var $charset = "NONE"
	var $version = ""
	var $seen = []
	var $header_info = Box.unbox(state.header_info)
	for line in text.replace_each("\r", "").split_on("\n").keep_if(|s| !s.trim().is_empty()) {
		parts = line.split_on(":")
		if parts.len() != 2 {
			return Err(located_problem(state, MalformedHeaderField(line)))
		}
		key = (parts.first() ?? "").trim()
		value = (parts.last() ?? "").trim()
		if $seen.contains(key) {
			return Err(located_problem(state, DuplicateHeaderField(key)))
		}
		$seen = $seen.append(key)
		match key {
			"OFXHEADER" => if value != "100" {
				return Err(located_problem(state, UnsupportedHeader(value)))
			}
			"DATA" => if value != "OFXSGML" {
				return Err(located_problem(state, UnsupportedDataFormat(value)))
			}
			"VERSION" => {
				$version = value
			}
			"ENCODING" => match lower(value) {
				"usascii" => {
					$encoding = Ascii
				}
				"utf-8" | "utf8" | "unicode" => {
					$encoding = Utf8
				}
				_ => return Err(located_problem(state, UnsupportedEncoding(value)))
			}
			"CHARSET" => {
				$charset = value
			}
			"SECURITY" | "COMPRESSION" => if value != "NONE" {
				return Err(located_problem(state, CompressionUnsupported))
			}
			"OLDFILEUID" => {
				$header_info = { ..$header_info, old_uid: value }
			}
			"NEWFILEUID" => {
				$header_info = { ..$header_info, new_uid: value }
			}
			_ => return Err(located_problem(state, UnknownHeaderField(key)))
		}
	}
	if !$seen.contains("OFXHEADER") or !$version.starts_with("1") {
		return Err(located_problem(state, InconsistentHeader))
	}
	if $charset == "1252" {
		if $encoding != Ascii {
			return Err(located_problem(state, EncodingCharsetMismatch))
		}
		$encoding = Windows1252
	} else if $charset != "NONE" and $charset != "0" {
		return Err(located_problem(state, UnsupportedCharset($charset)))
	}
	if (state.props.encoding == Utf8 and $encoding == Windows1252) or (state.props.encoding == Windows1252 and $encoding != Windows1252) {
		return Err(located_problem(state, HeaderEncodingMismatch))
	}
	Ok({ ..state, header_done: True, syntax: Sgml102, encoding: $encoding, header: [], header_info: Box.box($header_info) })
}

decode : State, List(U8) -> Try(Str, OFX.Error)
decode = |state, bytes| {
	if state.encoding == Ascii and bytes.any(|b| b > 127) {
		return Err(located_problem(state, NonAsciiByte))
	}
	Streaming.decode_text(bytes, if (state.encoding == Windows1252) Windows1252 else Utf8).map_err(|BadEncoding(error)| located_problem(state, InvalidEncoding(error)))
}

consume_text : State -> Try(State, OFX.Error)
consume_text = |state| {
	text = decode(state, state.leaf)?
	top = state.stack.last().map_ok(|frame| frame.name) ?? ""
	if !leaf_tag(top) {
		if !text.trim().is_empty() {
			return Err(located_problem(state, UnexpectedText))
		}
		return Ok(state)
	}
	decoded = Xml.parse_str("<v>${text}</v>", {}).map_err(|_| located_problem(state, InvalidCharacterData))?.root.text().trim()
	consume_field(state, top, decoded)
}

# Both byte-chunk parsing and the validated XML source fold reach this handler
# with decoded, normalized field content.
consume_field : State, Str, Str -> Try(State, OFX.Error)
consume_field = |state, top, decoded| {
	if ["CURDEF", "DTSTART", "DTEND"].contains(top) {
		if state.started or state.context_seen.contains(top) {
			return Err(located_problem(state, ContextOrder(top)))
		}
	}
	context = Box.unbox(state.context)
	if ["DTSERVER", "LANGUAGE", "ORG", "FID"].contains(top) {
		if state.started {
			return Err(located_problem(state, SignonOrder))
		}
		header = Box.unbox(state.header_info)
		next_header = match top {
			"DTSERVER" => { ..header, server_date: decoded }
			"LANGUAGE" => { ..header, language: decoded }
			"ORG" => { ..header, org: decoded }
			_ => { ..header, fid: decoded }
		}
		return Ok({ ..state, header_info: Box.box(next_header) })
	}
	match top {
		"CURDEF" => Ok({ ..state, context_seen: state.context_seen.append(top), context: Box.box({ ..context, currency: decoded }) })
		"DTSTART" => Ok({ ..state, context_seen: state.context_seen.append(top), context: Box.box({ ..context, start: decoded }) })
		"DTEND" => Ok({ ..state, context_seen: state.context_seen.append(top), context: Box.box({ ..context, end: decoded }) })
		"TRNUID" => Ok({ ..state, wrapper_id: decoded })
		"CODE" => {
			if decoded != "0" {
				return Err(located_problem(state, UnsuccessfulResponse(decoded)))
			}
			Ok({ ..state, wrapper_status: Box.box({ ..Box.unbox(state.wrapper_status), code: decoded }) })
		}
		"SEVERITY" => Ok({ ..state, wrapper_status: Box.box({ ..Box.unbox(state.wrapper_status), severity: decoded }) })
		"MESSAGE" => Ok({ ..state, wrapper_status: Box.box({ ..Box.unbox(state.wrapper_status), message: decoded }) })
		_ => Ok(state)
	}
}

Action : [Quiet, Emitted(OFX.Event), Rejected(OFX.Error)]

Consumed : { state : State, outcome : Action }

# Keep the failure state in the result so callers can consume the input state
# without retaining aliases for a cold error arm.
TokenFailure : { state : State, error : OFX.Error }

token_failure : State, OFX.Problem -> TokenFailure
token_failure = |state, detail| { state, error: located_problem(state, detail) }

consume_token : State -> Try(Consumed, TokenFailure)
consume_token = |state| {
	text = decode(state, state.token).map_err(|error| { state, error })?
	if text.starts_with("<!DOCTYPE") or text.starts_with("<!ENTITY") {
		return Err(token_failure(state, DtdUnsupported))
	}
	if text.starts_with("<!--") or text.starts_with("<![CDATA[") {
		if text.starts_with("<![CDATA[") and text.count_utf8_bytes() < 12 {
			return Err(token_failure(state, MalformedCommentOrCdata))
		}
		if text.starts_with("<![CDATA[") and ["NAME", "MEMO", "FITID", "TRNTYPE", "DTPOSTED", "TRNAMT", "CHECKNUM", "BANKID", "BRANCHID", "ACCTID", "ACCTTYPE", "ACCTKEY", "BALAMT", "DTASOF"].contains(state.stack.last().map_ok(|frame| frame.name) ?? "") {
			content = Str.from_utf8_lossy(text.to_utf8().sublist({ start: 9, len: text.count_utf8_bytes() - 12 }))
			if content != content.trim() {
				return Err(token_failure(state, PaddedCdataUnsupported))
			}
		}
		_ = Xml.parse_str("<v>${text}</v>", {}).map_err(|_| token_failure(state, MalformedCommentOrCdata))?
		if state.syntax == Sgml102 {
			return Err(token_failure(state, SgmlCommentUnsupported))
		}
		if !state.capture_tag.is_empty() {
			return Ok({ state: { ..state, capture: state.capture.concat(state.token) }, outcome: Quiet })
		}
		if text.starts_with("<![CDATA[") {
			return Err(token_failure(state, CdataPlacementUnsupported))
		}
		return Ok({ state, outcome: Quiet })
	}
	if text.starts_with("<?") {
		if state.root_seen {
			return Err(token_failure(state, ProcessingInstructionPlacement))
		}
		if state.syntax == Sgml102 {
			return Err(token_failure(state, SyntaxMismatch))
		}
		low = lower(text)
		marker = if (low.starts_with("<?xml ")) "xml" else "ofx"
		if state.context_seen.contains(marker) or (marker == "xml" and state.context_seen.contains("ofx")) {
			return Err(token_failure(state, PrologueOrder))
		}
		if marker == "xml" {
			_ = Xml.parse_str("${text}<v/>", {}).map_err(|_| token_failure(state, MalformedXmlDeclaration))?
			if !state.header.is_empty() and state.header != [239, 187, 191] {
				return Err(token_failure(state, XmlDeclarationOrder))
			}
		}
		var $next = state
		if low.starts_with("<?xml ") {
			declared = xml_encoding(text).map_err(|detail| token_failure(state, detail))?
			$next = { ..state, encoding: declared }
			if (state.props.encoding == Utf8 and $next.encoding == Windows1252) or (state.props.encoding == Windows1252 and $next.encoding != Windows1252) {
				return Err(token_failure(state, DeclarationEncodingMismatch))
			}
		} else if text.starts_with("<?OFX ") {
			if state.token.len() < 8 {
				return Err(token_failure(state, MalformedProcessingInstruction))
			}
			attrs = Str.from_utf8_lossy(state.token.sublist({ start: 6, len: state.token.len() - 8 }))
			node = Xml.parse_str("<p ${attrs}/>", {}).map_err(|_| token_failure(state, MalformedProcessingInstruction))?.root
			if node.attribute("OFXHEADER") != Ok("200") or !(node.attribute("VERSION") ?? "").starts_with("2") or node.attribute("SECURITY") != Ok("NONE") {
				return Err(token_failure(state, UnsupportedXmlHeader))
			}
			$next = { ..$next, header_info: Box.box({ ..Box.unbox($next.header_info), old_uid: node.attribute("OLDFILEUID") ?? "NONE", new_uid: node.attribute("NEWFILEUID") ?? "NONE" }) }
		} else {
			return Err(token_failure(state, UnknownProcessingInstruction))
		}
		return Ok({ state: { ..$next, context_seen: state.context_seen.append(marker) }, outcome: Quiet })
	}
	if text.starts_with("<!") {
		return Err(token_failure(state, UnsupportedDeclaration))
	}
	closing = text.starts_with("</")
	self_closed = text.ends_with("/>")
	if closing and self_closed {
		return Err(token_failure(state, SelfClosingEndTag))
	}
	start = if (closing) 2 else 1
	end = text.count_utf8_bytes() - (if (self_closed) 2 else 1)
	if end < start {
		return Err(token_failure(state, EmptyTagName))
	}
	name = Str.from_utf8_lossy(state.token.sublist({ start, len: end - start })).trim()
	if !valid_name(name) {
		return Err(token_failure(state, InvalidTagName(name)))
	}
	# Retaining the original record just to access its token would also keep
	# capture/stack aliases alive and force copies on every append below.
	token = state.token
	token_len = token.len()
	consume_name(state, name, closing, self_closed, token, token_len, text)
}

consume_name : State, Str, Bool, Bool, List(U8), U64, Str -> Try(Consumed, TokenFailure)
consume_name = |state, name, closing, self_closed, token, token_len, text| {
	var $s = state
	top = $s.stack.last().map_ok(|frame| frame.name) ?? ""
	if $s.syntax == Sgml102 and leaf_tag(top) and !(closing and name == top) {
		if !$s.capture_tag.is_empty() {
			$s = { ..$s, capture: $s.capture.concat("</${top}>".to_utf8()) }
		}
		$s = { ..$s, stack: $s.stack.drop_last(1) }
	}
	if closing {
		return close_tag($s, name, text, Err(Missing))
	}
	if $s.root_closed {
		return Err(token_failure($s, TrailingContent))
	}
	if !$s.root_seen {
		if name != "OFX" {
			return Err(token_failure($s, ExpectedRoot))
		}
		$s = { ..$s, root_seen: True }
	} else if $s.stack.is_empty() {
		return Err(token_failure($s, MultipleRoots))
	}
	if name == "INVSTMTMSGSRSV1" or name == "INVSTMTRS" {
		return Err(token_failure($s, InvestmentUnsupported))
	}
	if $s.syntax == Xml203 and $s.capture_tag.is_empty() and !aggregate_tag(name) and !leaf_tag(name) {
		return Err(token_failure($s, UnsupportedElement(name)))
	}
	if $s.syntax == Sgml102 and !aggregate_tag(name) and !leaf_tag(name) {
		return Err(token_failure($s, UnknownSgmlTag(name)))
	}
	if $s.stack.len() >= $s.props.max_depth {
		return Err(token_failure($s, LimitExceeded({ resource: Depth, max: $s.props.max_depth, observed: AtLeast(($s.props.max_depth) + 1) })))
	}
	if leaf_tag($s.stack.last().map_ok(|frame| frame.name) ?? "") {
		return Err(token_failure($s, NestedScalar))
	}
	if name == "STMTTRNRS" or name == "CCSTMTTRNRS" {
		$s = { ..$s, wrapper_id: "", wrapper_status: Box.box({ code: "", severity: "", message: "" }), status_seen: False }
	}
	if name == "STMTRS" or name == "CCSTMTRS" {
		if $s.in_statement {
			return Err(token_failure($s, NestedStatement))
		}
		$s = { ..$s, context: Box.box({ ..empty_context, kind: if (name == "STMTRS") Bank else CreditCard, transaction_id: $s.wrapper_id, status: Box.unbox($s.wrapper_status), header: Box.unbox($s.header_info) }), started: False, in_statement: True, context_seen: [], balances_seen: [] }
	}
	parent = $s.stack.last().map_ok(|frame| frame.name) ?? ""
	if !placement(name, parent) {
		return Err(token_failure($s, InvalidParent({ element: name, parent: parent })))
	}
	if name == "BANKACCTFROM" or name == "CCACCTFROM" {
		if $s.started or $s.context_seen.contains("account") {
			return Err(token_failure($s, AccountOrder))
		}
		$s = { ..$s, context_seen: $s.context_seen.append("account") }
	}
	if name == "LEDGERBAL" or name == "AVAILBAL" {
		if $s.balances_seen.contains(name) or (name == "LEDGERBAL" and $s.balances_seen.contains("AVAILBAL")) {
			return Err(token_failure($s, DuplicateBalance(name)))
		}
		$s = { ..$s, balances_seen: $s.balances_seen.append(name) }
	}
	if capture_tag(name) {
		if !$s.capture_tag.is_empty() {
			return Err(token_failure($s, NestedRecord))
		}
		$s = { ..$s, capture_tag: name, capture_depth: $s.stack.len(), capture: [] }
	}
	if !$s.capture_tag.is_empty() {
		$s = { ..$s, capture: $s.capture.concat(token) }
	}
	$s = { ..$s, stack: $s.stack.append({ name, offset: $s.offset - token_len }) }
	if self_closed {
		return close_tag($s, name, "", Err(Missing))
	}
	if name == "STMTTRN" or name == "LEDGERBAL" or name == "AVAILBAL" {
		if !$s.in_statement {
			return Err(token_failure($s, RecordOutsideStatement))
		}
		if !$s.started {
			current = $s
			validate_context(Box.unbox(current.context)).map_err(|detail| token_failure(current, detail))?
			$s = { ..$s, started: True }
			return Ok({ state: $s, outcome: Emitted(StatementStart(Box.unbox($s.context))) })
		}
	}
	Ok({ state: $s, outcome: Quiet })
}

close_tag : State, Str, Str, Try(Xml.Node, [Missing]) -> Try(Consumed, TokenFailure)
close_tag = |state, name, text, parsed| {
	if state.stack.last().map_ok(|frame| frame.name) != Ok(name) {
		return Err(token_failure(state, MismatchedClosingTag({ actual: name, expected: state.stack.last().map_ok(|frame| frame.name).map_err(|_| NoOpenElement) })))
	}
	var $s = { ..state, stack: state.stack.drop_last(1) }
	if !$s.capture_tag.is_empty() {
		$s = { ..$s, capture: $s.capture.concat(text.to_utf8()) }
		if $s.stack.len() == $s.capture_depth {
			if $s.capture.len() > $s.props.max_record_bytes {
				return Err(token_failure($s, LimitExceeded({ resource: RecordBytes, max: $s.props.max_record_bytes, observed: AtLeast(($s.props.max_record_bytes) + 1) })))
			}
			root = match parsed {
				Ok(node) => node
				Err(Missing) => {
					current = $s
					captured = decode(current, current.capture).map_err(|error| { state: current, error })?
					Xml.parse_str(captured, {}).map_err(|_| token_failure(current, MalformedRecord))?.root
				}
			}
			$s = { ..$s, capture: [], capture_tag: "" }
			if name == "STMTTRN" {
				if children(root).len() > $s.props.max_fields {
					return Err(token_failure($s, LimitExceeded({ resource: Fields, max: $s.props.max_fields, observed: AtLeast(($s.props.max_fields) + 1) })))
				}
				match transaction(root) {
					Ok(value) => return Ok({ state: $s, outcome: Emitted(Transaction(value)) })
					Err(detail) => return Ok({ state: $s, outcome: Rejected(located_problem($s, detail)) })
				}
			} else if name == "BANKACCTFROM" or name == "CCACCTFROM" {
				current = $s
				account = account_from(root).map_err(|detail| token_failure(current, detail))?
				$s = { ..$s, context: Box.box({ ..Box.unbox($s.context), account }) }
			} else {
				current = $s
				balance = balance_from(root).map_err(|detail| token_failure(current, detail))?
				return Ok({ state: $s, outcome: Emitted(if (name == "LEDGERBAL") LedgerBalance(balance) else AvailableBalance(balance)) })
			}
		}
	}
	if name == "BANKTRANLIST" and !$s.started {
		current = $s
		validate_context(Box.unbox(current.context)).map_err(|detail| token_failure(current, detail))?
		return Ok({ state: { ..$s, started: True }, outcome: Emitted(StatementStart(Box.unbox($s.context))) })
	}
	if name == "STMTRS" or name == "CCSTMTRS" {
		if !$s.started {
			return Err(token_failure($s, EmptyStatement))
		}
		return Ok({ state: { ..$s, in_statement: False }, outcome: Emitted(StatementEnd) })
	}
	if name == "STATUS" {
		$s = { ..$s, status_seen: True }
	}
	if name == "OFX" {
		$s = { ..$s, root_closed: True }
	}
	Ok({ state: $s, outcome: Quiet })
}

# A whole UTF-8 XML document is lexed once. The same logical handlers validate
# its hierarchy and values; only the current captured record needs XML nodes.
# Any refusal falls back to the byte reader, which owns public diagnostics.
CurrentInfo : { context : OFX.Context, ledger_balance : Try(OFX.Balance, [Missing]), available_balance : Try(OFX.Balance, [Missing]) }

Current : { info : Box(CurrentInfo), transactions : List(OFX.Transaction) }

WholeLimits : { token : U64, record : U64, depth : U64 }

CaptureFrame : { name : Str, first : U64, offset : U64, leaf : Bool, core : U8 }

Scalars : { values : List(Str), seen : U8 }

empty_scalars : Scalars
empty_scalars = { values: [], seen: 0 }

Whole : WholeWith(Box(State))

WholeWith(reader) : { reader : reader, limits : WholeLimits, nodes : List(Xml.Node), frames : List(CaptureFrame), capture_base : U64, capture_start : U64, scalars : Scalars, current : Current, statements : List(OFX.Statement) }

map_reader : WholeWith(a), (a -> b) -> WholeWith(b)
map_reader = |whole, transform| {
	{ reader, limits, nodes, frames, capture_base, capture_start, scalars, current, statements } = whole
	{ reader: transform(reader), limits, nodes, frames, capture_base, capture_start, scalars, current, statements }
}

current_statement : OFX.Context -> Current
current_statement = |context| { info: Box.box({ context, ledger_balance: Err(Missing), available_balance: Err(Missing) }), transactions: [] }

xml_whole : List(U8), OFX.Props -> Try(OFX, [UseStreaming])
xml_whole = |bytes, props| {
	if props.syntax == Sgml or props.encoding == Windows1252 {
		return Err(UseStreaming)
	}
	source = Str.from_utf8(bytes).map_err(|_| UseStreaming)?
	opened = { reader: Box.box(initial(props)), limits: { token: props.max_token_bytes, record: props.max_record_bytes, depth: props.max_depth }, nodes: [], frames: [], capture_base: 0, capture_start: 0, scalars: empty_scalars, current: current_statement(empty_context), statements: [] }
	match Xml.fold_source(source, { max_depth: props.max_depth, max_elements: 18446744073709551615, max_attributes: 0 }, opened, |state, event| whole_event(bytes, state, event)) {
		Folded(value) => {
			reader = Box.unbox(value.reader)
			if !reader.root_closed or reader.in_statement or !reader.stack.is_empty() or !value.frames.is_empty() {
				return Err(UseStreaming)
			}
			Ok(OFX.{ statements: value.statements })
		}
		Failed(_) | Rejected(_, _) => Err(UseStreaming)
	}
}

whole_span : Xml.SourceEvent -> Xml.SourceSpan
whole_span = |event| match event {
	Start(value) => value.span
	End(span) | Declaration(span) | Gap(span) => span
	Text(value) | CData(value) | Comment(value) => value.span
	ProcessingInstruction(value) => value.span
}

whole_event : List(U8), Whole, Xml.SourceEvent -> Try(Whole, [UseStreaming])
whole_event = |bytes, input, event| {
	span = whole_span(event)
	width = span.end - span.start
	if width > input.limits.token {
		return Err(UseStreaming)
	}
	if !input.frames.is_empty() {
		if span.end < input.capture_start or span.end - input.capture_start > input.limits.record {
			return Err(UseStreaming)
		}
		return capture_event(input, event, span)
	}
	whole_outer(bytes, input, event, span)
}

# Outside a captured record the existing handlers own all context/header
# transitions. The reader remains boxed and untouched during captured content.
whole_outer : List(U8), Whole, Xml.SourceEvent, Xml.SourceSpan -> Try(Whole, [UseStreaming])
whole_outer = |bytes, input, event, span| {
	{ reader, limits, nodes, frames, capture_base, capture_start, scalars, current, statements } = input
	width = span.end - span.start
	var $reader = { ..Box.unbox(reader), offset: span.end }
	match event {
		Gap(_) if !$reader.header_done => {
			$reader = { ..$reader, header: $reader.header.concat(bytes.sublist({ start: span.start, len: width })) }
			if $reader.header.len() > limits.token {
				return Err(UseStreaming)
			}
			return Ok({ reader: Box.box($reader), limits, nodes, frames, capture_base, capture_start, scalars, current, statements })
		}
		_ => {}
	}
	if !$reader.header_done {
		$reader = read_header($reader).map_err(|_| UseStreaming)?
	}
	# Keep the reader unboxed until the event handler finishes its updates.
	whole = { reader: $reader, limits, nodes, frames, capture_base, capture_start, scalars, current, statements }
	match event {
		Start(value) => {
			if !value.attributes.is_empty() or (!leaf_tag(value.name) and !aggregate_tag(value.name) and !valid_name(value.name)) {
				return Err(UseStreaming)
			}
			whole_start(whole, value.name, value.empty, span)
		}
		End(_) => whole_outer_close(whole)
		Text(value) => {
			if width > limits.record {
				return Err(UseStreaming)
			}
			whole_outer_text(whole, value.value)
		}
		CData(_) => Err(UseStreaming)
		Gap(_) if width > limits.record => Err(UseStreaming)
		Comment(_) | Gap(_) => Ok(map_reader(whole, Box.box))
		Declaration(_) | ProcessingInstruction(_) => {
			{ reader: prior, limits: caps, nodes: ns, frames: fs, capture_base: base, capture_start: start, scalars: sv, current: statement, statements: complete } = whole
			consumed = consume_token({ ..prior, token: bytes.sublist({ start: span.start, len: width }) }).map_err(|_| UseStreaming)?
			if consumed.state.encoding != Utf8 {
				return Err(UseStreaming)
			}
			whole_action({ reader: Box.box({ ..consumed.state, token: [] }), limits: caps, nodes: ns, frames: fs, capture_base: base, capture_start: start, scalars: sv, current: statement, statements: complete }, consumed.outcome)
		}
	}
}

whole_start : WholeWith(State), Str, Bool, Xml.SourceSpan -> Try(Whole, [UseStreaming])
whole_start = |input, name, empty, span| {
	{ reader, limits, nodes, frames, capture_base, capture_start, scalars, current, statements } = input
	consumed = consume_name(reader, name, False, False, [], span.end - span.start, "").map_err(|_| UseStreaming)?
	{ state: next, outcome } = consumed
	active = !next.capture_tag.is_empty()
	if active and (span.end - span.start > limits.record or next.stack.is_empty()) {
		return Err(UseStreaming)
	}
	base = if (active) next.capture_depth else capture_base
	whole = whole_action({ reader: Box.box(next), limits, nodes, frames: if (active) [{ name, first: nodes.len(), offset: span.start, leaf: False, core: 7 }] else frames, capture_base: base, capture_start: if (active) span.start else capture_start, scalars: if (active and name == "STMTTRN") { values: List.repeat("", 7), seen: 0 } else scalars, current, statements }, outcome)?
	if empty {
		if active {
			capture_close(whole, span)
		} else {
			whole_outer_close(map_reader(whole, Box.unbox))
		}
	} else {
		Ok(whole)
	}
}

# Captured content needs only the syntax stack and nodes. Control names whose
# legacy transitions can alter outer state deliberately use the original reader.
capture_event : Whole, Xml.SourceEvent, Xml.SourceSpan -> Try(Whole, [UseStreaming])
capture_event = |input, event, span| match event {
	Start(value) => {
		{ reader, limits, nodes, frames, capture_base, capture_start, scalars, current, statements } = input
		parent = frames.last().map_err(|_| UseStreaming)?
		name = value.name
		core = if (!scalars.values.is_empty() and frames.len() == 1) core_slot(name) else 7
		if !value.attributes.is_empty() or parent.leaf or capture_base + frames.len() >= limits.depth {
			return Err(UseStreaming)
		}
		# Scalars are initialized only for a STMTTRN capture root. These seven
		# literal names are valid leaves placed directly under that root; none
		# can open another capture or change the outer reader's control state.
		leaf = if core < 7 {
			True
		} else {
			known_leaf = leaf_tag(name)
			if (!known_leaf and !aggregate_tag(name) and !valid_name(name)) or !placement(name, parent.name) or capture_tag(name) {
				return Err(UseStreaming)
			}
			match name {
				"OFX" | "STMTTRNRS" | "CCSTMTTRNRS" | "STMTRS" | "CCSTMTRS" | "STATUS" | "INVSTMTMSGSRSV1" | "INVSTMTRS" => return Err(UseStreaming)
				_ => {}
			}
			known_leaf
		}
		var $seen = scalars.seen
		if core < 7 {
			mask = (1.U8).shl_wrap(core)
			if $seen.bitwise_and(mask) != 0 {
				return Err(UseStreaming)
			}
			$seen = $seen.bitwise_or(mask)
		}
		next = { reader, limits, nodes, frames: frames.append({ name, first: nodes.len(), offset: span.start, leaf, core }), capture_base, capture_start, scalars: { values: scalars.values, seen: $seen }, current, statements }
		if value.empty {
			capture_close(next, span)
		} else {
			Ok(next)
		}
	}
	End(_) => capture_close(input, span)
	Text(value) => capture_text(input, value.value)
	CData(value) => {
		top = input.frames.last().map_err(|_| UseStreaming)?.name
		if ["NAME", "MEMO", "FITID", "TRNTYPE", "DTPOSTED", "TRNAMT", "CHECKNUM", "BANKID", "BRANCHID", "ACCTID", "ACCTTYPE", "ACCTKEY", "BALAMT", "DTASOF"].contains(top) and value.value != value.value.trim() {
			return Err(UseStreaming)
		}
		capture_text(input, value.value)
	}
	Comment(_) => Ok(input)
	Gap(_) | Declaration(_) | ProcessingInstruction(_) => Err(UseStreaming)
}

capture_text : Whole, Str -> Try(Whole, [UseStreaming])
capture_text = |input, value| {
	{ reader, limits, nodes, frames, capture_base, capture_start, scalars, current, statements } = input
	if !scalars.values.is_empty() and frames.len() == 1 {
		if !value.trim().is_empty() {
			return Err(UseStreaming)
		}
		return Ok({ reader, limits, nodes, frames, capture_base, capture_start, scalars, current, statements })
	}
	Ok({ reader, limits, nodes: if (value.is_empty()) nodes else nodes.append(Text(value)), frames, capture_base, capture_start, scalars, current, statements })
}

core_slot : Str -> U8
core_slot = |name| match name {
	"TRNTYPE" => 0
	"DTPOSTED" => 1
	"TRNAMT" => 2
	"FITID" => 3
	"NAME" => 4
	"MEMO" => 5
	"CHECKNUM" => 6
	_ => 7
}

# Known scalar children need text, not an intermediate Element or child list.
# Joining a fragmented field once keeps comment/CDATA-heavy fields linear.
core_text : List(Xml.Node), U64 -> Try(Str, [UseStreaming])
core_text = |nodes, first| {
	if nodes.len() == first {
		return Ok("")
	}
	if nodes.len() == first + 1 {
		return match nodes.get(first) {
			Ok(Text(value)) => Ok(value.trim().release_excess_capacity())
			_ => Err(UseStreaming)
		}
	}
	var $parts = List.with_capacity(nodes.len() - first)
	var $at = first
	while $at < nodes.len() {
		match nodes.get($at) {
			Ok(Text(value)) => {
				$parts = $parts.append(value)
			}
			_ => return Err(UseStreaming)
		}
		$at = $at + 1
	}
	Ok(Str.join_with($parts, "").trim().release_excess_capacity())
}

capture_close : Whole, Xml.SourceSpan -> Try(Whole, [UseStreaming])
capture_close = |input, span| {
	{ reader, limits, nodes, frames, capture_base, capture_start, scalars, current, statements } = input
	frame = frames.last().map_err(|_| UseStreaming)?
	remaining = frames.drop_last(1)
	if frame.core < 7 {
		value = core_text(nodes, frame.first)?
		{ values: prior, seen } = scalars
		values = prior.set(frame.core.to_u64(), value).map_err(|_| UseStreaming)?
		return Ok({ reader, limits, nodes: nodes.take_first(frame.first), frames: remaining, capture_base, capture_start, scalars: { values, seen }, current, statements })
	}
	if remaining.is_empty() and !scalars.values.is_empty() {
		state = Box.unbox(reader)
		extensions = whole_children(nodes, frame.first)
		if scalars.seen.count_one_bits().to_u64() + extensions.len() > state.props.max_fields {
			return Err(UseStreaming)
		}
		value = { type: scalars.values.get(0) ?? "", posted: scalars.values.get(1) ?? "", amount: scalars.values.get(2) ?? "", id: scalars.values.get(3) ?? "", name: scalars.values.get(4) ?? "", memo: scalars.values.get(5) ?? "", check_number: scalars.values.get(6) ?? "", extensions }
		# Every core slot came from core_text (or the empty default), so its
		# joined text already has normalized edge whitespace.
		validate_normalized_transaction_fields(value, True).map_err(|_| UseStreaming)?
		if state.capture_tag != "STMTTRN" or state.stack.last().map_ok(|entry| entry.name) != Ok("STMTTRN") {
			return Err(UseStreaming)
		}
		next = { ..state, offset: span.end, stack: state.stack.drop_last(1), capture: [], capture_tag: "" }
		return whole_action({ reader: Box.box(next), limits, nodes: nodes.take_first(frame.first), frames: remaining, capture_base: 0, capture_start: 0, scalars: empty_scalars, current, statements }, Emitted(Transaction(value)))
	}
	node = Element({ name: frame.name, attributes: [], children: whole_children(nodes, frame.first) })
	prefix = nodes.take_first(frame.first)
	if !remaining.is_empty() {
		return Ok({ reader, limits, nodes: prefix.append(node), frames: remaining, capture_base, capture_start, scalars, current, statements })
	}
	consumed = close_tag({ ..Box.unbox(reader), offset: span.end }, frame.name, "", Ok(node)).map_err(|_| UseStreaming)?
	whole_action({ reader: Box.box(consumed.state), limits, nodes: prefix, frames: remaining, capture_base: 0, capture_start: 0, scalars: empty_scalars, current, statements }, consumed.outcome)
}

# Adjacent text across comments/CDATA has the same coalescing as Xml.parse_str.
# Join a run once at close, so many small segments remain linear.
whole_children : List(Xml.Node), U64 -> List(Xml.Node)
whole_children = |nodes, first| {
	var $out = List.with_capacity(nodes.len() - first)
	var $at = first
	var $single = ""
	var $parts = []
	while $at < nodes.len() {
		match nodes.get($at) {
			Ok(Text(value)) => {
				if !value.is_empty() {
					if $single.is_empty() {
						$single = value
					} else {
						$parts = $parts.append(value)
					}
				}
			}
			Ok(node) => {
				if !$single.is_empty() {
					$out = $out.append(Text(if ($parts.is_empty()) $single else Str.join_with($parts.prepend($single), "")))
					$single = ""
					$parts = []
				}
				$out = $out.append(node)
			}
			Err(_) => {}
		}
		$at = $at + 1
	}
	if !$single.is_empty() {
		$out = $out.append(Text(if ($parts.is_empty()) $single else Str.join_with($parts.prepend($single), "")))
	}
	$out
}

whole_outer_close : WholeWith(State) -> Try(Whole, [UseStreaming])
whole_outer_close = |input| {
	{ reader: state, limits, nodes, frames, capture_base, capture_start, scalars, current, statements } = input
	name = state.stack.last().map_err(|_| UseStreaming)?.name
	consumed = close_tag(state, name, "", Err(Missing)).map_err(|_| UseStreaming)?
	whole_action({ reader: Box.box(consumed.state), limits, nodes, frames, capture_base, capture_start, scalars, current, statements }, consumed.outcome)
}

whole_outer_text : WholeWith(State), Str -> Try(Whole, [UseStreaming])
whole_outer_text = |input, value| {
	{ reader: state, limits, nodes, frames, capture_base, capture_start, scalars, current, statements } = input
	top = state.stack.last().map_ok(|frame| frame.name) ?? ""
	if !leaf_tag(top) {
		if !value.trim().is_empty() {
			return Err(UseStreaming)
		}
		return Ok({ reader: Box.box(state), limits, nodes, frames, capture_base, capture_start, scalars, current, statements })
	}
	next = consume_field(state, top, value.trim()).map_err(|_| UseStreaming)?
	Ok({ reader: Box.box(next), limits, nodes, frames, capture_base, capture_start, scalars, current, statements })
}

whole_action : Whole, Action -> Try(Whole, [UseStreaming])
whole_action = |input, action| {
	match action {
		Quiet => Ok(input)
		Rejected(_) => Err(UseStreaming)
		Emitted(event) => {
			{ reader, limits, nodes, frames, capture_base, capture_start, scalars, current, statements } = input
			match event {
				StatementStart(context) => Ok({ reader, limits, nodes, frames, capture_base, capture_start, scalars, current: current_statement(context), statements })
				Transaction(value) => {
					# Keep the growing list outside its metadata box: unboxing a
					# statement must not leave a second owner during append.
					{ info, transactions } = current
					Ok({ reader, limits, nodes, frames, capture_base, capture_start, scalars, current: { info, transactions: transactions.append(value) }, statements })
				}
				LedgerBalance(value) => Ok({ reader, limits, nodes, frames, capture_base, capture_start, scalars, current: { info: Box.box({ ..Box.unbox(current.info), ledger_balance: Ok(value) }), transactions: current.transactions }, statements })
				AvailableBalance(value) => Ok({ reader, limits, nodes, frames, capture_base, capture_start, scalars, current: { info: Box.box({ ..Box.unbox(current.info), available_balance: Ok(value) }), transactions: current.transactions }, statements })
				StatementEnd => {
					{ info, transactions } = current
					metadata = Box.unbox(info)
					statement = { context: metadata.context, transactions, ledger_balance: metadata.ledger_balance, available_balance: metadata.available_balance }
					Ok({ reader, limits, nodes, frames, capture_base, capture_start, scalars, current: current_statement(empty_context), statements: statements.append(statement) })
				}
			}
		}
	}
}

capture_tag : Str -> Bool
capture_tag = |name| match name {
	"STMTTRN" | "BANKACCTFROM" | "CCACCTFROM" | "LEDGERBAL" | "AVAILBAL" => True
	_ => False
}

aggregate_tag : Str -> Bool
aggregate_tag = |name| match name {
	"OFX" | "SIGNONMSGSRSV1" | "SONRS" | "STATUS" | "FI" | "BANKMSGSRSV1" | "STMTTRNRS" | "STMTRS" | "BANKACCTFROM" | "BANKTRANLIST" | "STMTTRN" | "LEDGERBAL" | "AVAILBAL" | "CREDITCARDMSGSRSV1" | "CCSTMTTRNRS" | "CCSTMTRS" | "CCACCTFROM" | "CURRENCY" | "ORIGCURRENCY" | "PAYEE" | "BANKACCTTO" | "CCACCTTO" => True
	_ => False
}

leaf_tag : Str -> Bool
leaf_tag = |name| match name {
	"CODE" | "SEVERITY" | "MESSAGE" | "DTSERVER" | "LANGUAGE" | "ORG" | "FID" | "TRNUID" | "CLTCOOKIE" | "CURDEF" | "BANKID" | "BRANCHID" | "ACCTID" | "ACCTTYPE" | "ACCTKEY" | "DTSTART" | "DTEND" | "TRNTYPE" | "DTPOSTED" | "DTUSER" | "DTAVAIL" | "TRNAMT" | "FITID" | "CORRECTFITID" | "CORRECTACTION" | "SRVRTID" | "CHECKNUM" | "REFNUM" | "NAME" | "MEMO" | "SIC" | "PAYEEID" | "BALAMT" | "DTASOF" | "CURRENCYRATE" | "CURSYM" | "ADDR1" | "ADDR2" | "ADDR3" | "CITY" | "STATE" | "POSTALCODE" | "COUNTRY" | "PHONE" | "USERKEY" | "INTU.BID" => True
	_ => False
}

children : Xml.Node -> List(Xml.Node)
children = |node| match node {
	Element(element) => element.children.keep_if(|child| child.name().is_ok())
	Text(_) => []
}

field : Xml.Node, Str -> Str
field = |node, name| node.children_named(name).first().map_ok(scalar_text) ?? ""

# XML parsing coalesces scalar text into one child. Avoid a generic work-list
# traversal, and detach long slices so a small retained field cannot pin a
# discarded record or caller chunk.
scalar_text : Xml.Node -> Str
scalar_text = |node| match node {
	Element(element) => match element.children {
		[] => ""
		[Text(value)] => value.trim().release_excess_capacity()
		_ => node.text().trim()
	}
	Text(value) => value.trim().release_excess_capacity()
}

has_element_children : Xml.Node -> Bool
has_element_children = |node| match node {
	Text(_) => False
	Element(element) => {
		var $at = 0.U64
		while $at < element.children.len() {
			match element.children.get($at) {
				Ok(Element(_)) => return True
				_ => {}
			}
			$at = $at + 1
		}
		False
	}
}

unique : Xml.Node -> Try({}, OFX.Problem)
unique = |node| {
	var $names = []
	for child in children(node) {
		name = child.name() ?? ""
		if $names.contains(name) {
			return Err(DuplicateField(name))
		}
		$names = $names.append(name)
	}
	Ok({})
}

account_from : Xml.Node -> Try(OFX.Account, OFX.Problem)
account_from = |node| {
	unique(node)?
	scalar_fields(node, if (node.name() == Ok("CCACCTFROM")) ["ACCTID", "ACCTKEY"] else ["BANKID", "BRANCHID", "ACCTID", "ACCTTYPE", "ACCTKEY"])?
	Ok({ bank_id: field(node, "BANKID"), branch_id: field(node, "BRANCHID"), account_id: field(node, "ACCTID"), account_type: field(node, "ACCTTYPE"), key: field(node, "ACCTKEY") })
}

transaction : Xml.Node -> Try(OFX.Transaction, OFX.Problem)
transaction = |node| match node {
	Text(_) => Err(UnexpectedTransactionText)
	Element(element) => {
		var $names = []
		var $aggregate_ok = element.attributes.is_empty()
		var $nested = False
		var $type = ""
		var $posted = ""
		var $amount = ""
		var $id = ""
		var $name = ""
		var $memo = ""
		var $check_number = ""
		var $extensions = []
		var $at = 0.U64
		while $at < element.children.len() {
			match element.children.get($at) {
				Ok(Text(value)) => {
					if !value.trim().is_empty() {
						$aggregate_ok = False
					}
				}
				Ok(child) => {
					name = child.name() ?? ""
					if $names.contains(name) {
						return Err(DuplicateField(name))
					}
					$names = $names.append(name)
					if leaf_tag(name) and has_element_children(child) {
						$nested = True
					}
					match name {
						"TRNTYPE" => {
							$type = scalar_text(child)
						}
						"DTPOSTED" => {
							$posted = scalar_text(child)
						}
						"TRNAMT" => {
							$amount = scalar_text(child)
						}
						"FITID" => {
							$id = scalar_text(child)
						}
						"NAME" => {
							$name = scalar_text(child)
						}
						"MEMO" => {
							$memo = scalar_text(child)
						}
						"CHECKNUM" => {
							$check_number = scalar_text(child)
						}
						_ => {
							$extensions = $extensions.append(child)
						}
					}
				}
				Err(_) => {}
			}
			$at = $at + 1
		}
		# Match the existing diagnostic precedence even though these checks are
		# gathered in one pass: duplicates, aggregate text, nested scalars, values.
		if !$aggregate_ok {
			return Err(UnexpectedTransactionText)
		}
		if $nested {
			return Err(NestedTransactionScalar)
		}
		value = { type: $type, posted: $posted, amount: $amount, id: $id, name: $name, memo: $memo, check_number: $check_number, extensions: $extensions }
		# Both callers supply a tree constructed by the XML character validators.
		validate_transaction_fields(value, True)?
		Ok(value)
	}
}

validate_context : OFX.Context -> Try({}, OFX.Problem)
validate_context = |context| {
	if !timestamp(context.header.server_date) or context.header.language.count_utf8_bytes() != 3 or !context.header.language.to_utf8().all(|byte| byte >= 'A' and byte <= 'Z') {
		return Err(InvalidSignon)
	}
	if [context.account.bank_id, context.account.branch_id, context.account.account_id, context.account.account_type, context.account.key, context.transaction_id].any(|text| text != text.trim()) {
		return Err(UnnormalizedContext)
	}
	if ![context.currency, context.account.bank_id, context.account.branch_id, context.account.account_id, context.account.account_type, context.account.key, context.transaction_id, context.status.message, context.header.org, context.header.fid].all(valid_text) {
		return Err(InvalidContextCharacter)
	}
	if [context.header.old_uid, context.header.new_uid].any(|text| text.to_utf8().any(|byte| byte < 32 or byte > 126 or byte == '"' or byte == ':' or byte == '<' or byte == '>')) {
		return Err(InvalidUid)
	}
	if context.transaction_id.is_empty() or context.status.code != "0" or context.status.severity != "INFO" {
		return Err(InvalidWrapper)
	}
	if context.currency.count_utf8_bytes() != 3 or !context.currency.to_utf8().all(|b| b >= 'A' and b <= 'Z') {
		return Err(InvalidCurrency(Diagnostic.excerpt((context.currency).to_utf8())))
	}
	if context.account.account_id.is_empty() {
		return Err(MissingAccountId)
	}
	if context.kind == Bank and context.account.bank_id.is_empty() {
		return Err(MissingBankId)
	}
	if !context.start.is_empty() and !timestamp(context.start) {
		return Err(InvalidStartTimestamp(Diagnostic.excerpt((context.start).to_utf8())))
	}
	if !context.end.is_empty() and !timestamp(context.end) {
		return Err(InvalidEndTimestamp(Diagnostic.excerpt((context.end).to_utf8())))
	}
	Ok({})
}

validate_transaction : OFX.Transaction -> Try({}, OFX.Problem)
validate_transaction = |value| validate_transaction_fields(value, False)

validate_transaction_fields : OFX.Transaction, Bool -> Try({}, OFX.Problem)
validate_transaction_fields = |value, checked_xml| {
	if value.id != value.id.trim() or value.name != value.name.trim() or value.memo != value.memo.trim() or value.check_number != value.check_number.trim() {
		return Err(UnnormalizedTransaction)
	}
	validate_normalized_transaction_fields(value, checked_xml)
}

# The direct XML projection establishes normalized values in core_text. Other
# callers retain the whitespace guard above, including its diagnostic priority.
validate_normalized_transaction_fields : OFX.Transaction, Bool -> Try({}, OFX.Problem)
validate_normalized_transaction_fields = |value, checked_xml| {
	var $extension_names = []
	var $rank = 0
	for node in value.extensions {
		name = node.name().map_err(|_| ExpectedExtensionElement)?
		if ["TRNTYPE", "DTPOSTED", "TRNAMT", "FITID", "NAME", "MEMO", "CHECKNUM"].contains(name) or $extension_names.contains(name) {
			return Err(DuplicateExtension(name))
		}
		$extension_names = $extension_names.append(name)
		if field_rank(name) < 999 {
			if field_rank(name) < $rank {
				return Err(ExtensionOrder(name))
			}
			$rank = field_rank(name)
		}
	}
	if !checked_xml and (!valid_text(value.type) or !valid_text(value.posted) or !valid_text(value.amount) or !valid_text(value.id) or !valid_text(value.name) or !valid_text(value.memo) or !valid_text(value.check_number)) {
		return Err(InvalidTransactionCharacter)
	}
	if !transaction_type(value.type) {
		return Err(InvalidTransactionType(value.type))
	}
	if !timestamp(value.posted) {
		return Err(InvalidPostedTimestamp(Diagnostic.excerpt((value.posted).to_utf8())))
	}
	if !decimal(value.amount) {
		return Err(InvalidAmount(Diagnostic.excerpt((value.amount).to_utf8())))
	}
	if value.id.is_empty() {
		return Err(MissingTransactionId)
	}
	Ok({})
}

transaction_type : Str -> Bool
transaction_type = |value| match value {
	"CREDIT" | "DEBIT" | "INT" | "DIV" | "FEE" | "SRVCHG" | "DEP" | "ATM" | "POS" | "XFER" | "CHECK" | "PAYMENT" | "CASH" | "DIRECTDEP" | "DIRECTDEBIT" | "REPEATPMT" | "HOLD" | "OTHER" => True
	_ => False
}

balance_from : Xml.Node -> Try(OFX.Balance, OFX.Problem)
balance_from = |node| {
	unique(node)?
	scalar_fields(node, ["BALAMT", "DTASOF"])?
	value = { amount: field(node, "BALAMT"), as_of: field(node, "DTASOF") }
	if !decimal(value.amount) or !timestamp(value.as_of) {
		return Err(InvalidBalance(value))
	}
	Ok(value)
}

digits : Str -> Bool
digits = |text| digit_bytes(text.to_utf8())

digit_bytes : List(U8) -> Bool
digit_bytes = |bytes| {
	if bytes.is_empty() {
		return False
	}
	var $at = 0.U64
	while $at < bytes.len() {
		byte = bytes.get($at) ?? 0
		if byte < '0' or byte > '9' {
			return False
		}
		$at = $at + 1
	}
	True
}

decimal : Str -> Bool
decimal = |text| {
	bytes = text.to_utf8()
	if bytes.len() > 128 {
		return False
	}
	var $at = if (bytes.first() == Ok('-') or bytes.first() == Ok('+')) 1 else 0
	var $digits = 0.U64
	var $point = False
	while $at < bytes.len() {
		byte = bytes.get($at) ?? 0
		if byte >= '0' and byte <= '9' {
			$digits = $digits + 1
		} else if byte == '.' and !$point and $digits > 0 {
			$point = True
			$digits = 0
		} else {
			return False
		}
		$at = $at + 1
	}
	$digits > 0
}

timestamp : Str -> Bool
timestamp = |text| {
	len = text.count_utf8_bytes()
	if len == 8 or len == 10 or len == 12 or len == 14 {
		bytes = text.to_utf8()
		if digit_bytes(bytes) {
			return timestamp_calendar(bytes)
		}
	}
	timestamp_general(text)
}

# Fractional seconds and timezone spellings retain the general grammar. Both
# paths share the same calendar and clock validation after checking digits.
timestamp_general : Str -> Bool
timestamp_general = |text| {
	parts = text.split_on("[")
	if parts.len() > 2 {
		return False
	}
	base = (parts.first() ?? "").split_on(".")
	date = base.first() ?? ""
	len = date.count_utf8_bytes()
	if ![8, 10, 12, 14].contains(len) or !digits(date) or base.len() > 2 {
		return False
	}
	if base.len() == 2 and (len != 14 or !digits(base.last() ?? "")) {
		return False
	}
	if !timestamp_calendar(date.to_utf8()) {
		return False
	}
	if parts.len() == 2 {
		zone = parts.last() ?? ""
		if !zone.ends_with("]") {
			return False
		}
		interior = Str.from_utf8_lossy(zone.to_utf8().drop_last(1))
		if interior.contains("[") or interior.contains("]") or interior.split_on(":").len() > 2 {
			return False
		}
		offset = interior.split_on(":").first() ?? ""
		if !decimal(offset) {
			return False
		}
		amount = F64.from_str(offset) ?? 99
		if amount < -12 or amount > 14 {
			return False
		}
	}
	True
}

# `bytes` contains exactly 8, 10, 12 or 14 ASCII digits, established by either
# caller. Avoid building a month-length list for each transaction timestamp.
timestamp_calendar : List(U8) -> Bool
timestamp_calendar = |bytes| {
	len = bytes.len()
	num = |at, count| {
		var $value = 0.U64
		var $pos = at
		while $pos < at + count {
			$value = $value * 10 + ((bytes.get($pos) ?? '0') - '0').to_u64()
			$pos = $pos + 1
		}
		$value
	}
	year = num(0, 4)
	month = num(4, 2)
	day = num(6, 2)
	if year == 0 or month == 0 or month > 12 {
		return False
	}
	leap = year % 4 == 0 and (year % 100 != 0 or year % 400 == 0)
	maxday = match month {
		2 => if (leap) 29 else 28
		4 | 6 | 9 | 11 => 30
		_ => 31
	}
	!(day == 0 or day > maxday or (len >= 10 and num(8, 2) > 23) or (len >= 12 and num(10, 2) > 59) or (len >= 14 and num(12, 2) > 60))
}

escape : Str -> Str
escape = |value| value.replace_each("&", "&amp;").replace_each("<", "&lt;").replace_each(">", "&gt;")

scalar : Str, Str, OFX.Syntax -> Str
scalar = |name, value, syntax| if (value.is_empty()) "" else "<${name}>${escape(value)}${if (syntax == Xml203) "</${name}>" else ""}\n"

node_xml : Xml.Node, { syntax : OFX.Syntax, depth : U64, parent : Str } -> Try(Str, OFX.Problem)
node_xml = |node, { syntax, depth, parent }| match node {
	Text(value) => if (valid_text(value)) Ok(escape(value)) else Err(InvalidExtensionText(value))
	Element(element) => {
		if depth >= 64 {
			return Err(LimitExceeded({ resource: ExtensionDepth, max: 64, observed: AtLeast((64) + 1) }))
		}
		if !valid_name(element.name) {
			return Err(InvalidExtensionName(element.name))
		}
		if !element.attributes.is_empty() {
			return Err(ExtensionAttributesUnsupported)
		}
		if syntax == Sgml102 and !aggregate_tag(element.name) and !leaf_tag(element.name) {
			return Err(UnknownSgmlExtension(element.name))
		}
		if leaf_tag(parent) {
			return Err(NestedScalar)
		}
		if !placement(element.name, parent) {
			return Err(InvalidParent({ element: element.name, parent }))
		}
		var $body = ""
		for child in element.children {
			$body = Str.concat($body, node_xml(child, { syntax, depth: depth + 1, parent: element.name })?)
		}
		# The next tag closes an SGML leaf. A separator here would become
		# part of the extension's text each time the statement is encoded.
		Ok("<${element.name}>${$body}${if (syntax == Sgml102 and leaf_tag(element.name)) "" else "</${element.name}>"}")
	}
}

preamble : OFX.WriteProps, OFX.Header -> Str
preamble = |props, header| {
	if props.syntax == Xml203 {
		"<?xml version=\"1.0\" encoding=\"${if (props.encoding == Utf8) "UTF-8" else "windows-1252"}\"?>\n<?OFX OFXHEADER=\"200\" VERSION=\"203\" SECURITY=\"NONE\" OLDFILEUID=\"${escape(header.old_uid)}\" NEWFILEUID=\"${escape(header.new_uid)}\"?>\n"
	}
	else {
		"OFXHEADER:100\nDATA:OFXSGML\nVERSION:102\nSECURITY:NONE\nENCODING:${if (props.encoding == Utf8) "UTF-8" else "USASCII"}\nCHARSET:${if (props.encoding == Utf8) "NONE" else "1252"}\nCOMPRESSION:NONE\nOLDFILEUID:${header.old_uid}\nNEWFILEUID:${header.new_uid}\n\n"
	}
}

encode_text : Str, Streaming.TextEncoding -> Try(List(U8), OFX.Error)
encode_text = |text, encoding| {
	if encoding == Utf8 {
		return Ok(text.to_utf8())
	}
	var $out = []
	var $bytes = text.to_utf8()
	while !$bytes.is_empty() {
		first = $bytes.first() ?? 0
		if first < 128 {
			$out = $out.append(first)
			$bytes = $bytes.drop_first(1)
		} else {
			width = if (first < 224) 2 else if (first < 240) 3 else 4
			encoded = $bytes.take_first(width)
			var $found = False
			var $candidate = 128.U64
			while $candidate < 256 {
				match Streaming.decode_text([$candidate.to_u8_wrap()], Windows1252) {
					Ok(value) if value.to_utf8() == encoded => {
						$out = $out.append($candidate.to_u8_wrap())
						$found = True
						break
					}
					_ => {}
				}
				$candidate = $candidate + 1
			}
			if !$found {
				return Err(write_error(UnrepresentableCharacter(Str.from_utf8_lossy(encoded))))
			}
			$bytes = $bytes.drop_first(width)
		}
	}
	Ok($out)
}

write_event : WriteState, OFX.Event -> Try({ writer : WriteState, bytes : List(U8) }, [InvalidOfx(OFX.Error)])
write_event = |writer, event| {
	var $next = writer
	var $text = ""
	syntax = writer.props.syntax
	match event {
		StatementStart(context) => {
			if writer.statement {
				return Err(InvalidOfx(write_error(NestedStatement)))
			}
			validate_context(context).map_err(|detail| InvalidOfx(write_error(detail)))?
			if writer.opened and writer.header != context.header {
				return Err(InvalidOfx(write_error(HeaderChanged)))
			}
			if !writer.opened {
				header = context.header
				$text = "${preamble(writer.props, header)}<OFX><SIGNONMSGSRSV1><SONRS><STATUS>${scalar("CODE", "0", syntax)}${scalar("SEVERITY", "INFO", syntax)}</STATUS>${scalar("DTSERVER", header.server_date, syntax)}${scalar("LANGUAGE", header.language, syntax)}${if (header.org.is_empty() and header.fid.is_empty()) "" else "<FI>${scalar("ORG", header.org, syntax)}${scalar("FID", header.fid, syntax)}</FI>"}</SONRS></SIGNONMSGSRSV1>"
			}
			kind = context.kind
			group = if (kind == Bank) "BANKMSGSRSV1" else "CREDITCARDMSGSRSV1"
			wrap = if (kind == Bank) "STMTTRNRS" else "CCSTMTTRNRS"
			stmt = if (kind == Bank) "STMTRS" else "CCSTMTRS"
			acct = if (kind == Bank) "BANKACCTFROM" else "CCACCTFROM"
			account = context.account
			$text = Str.concat($text, "<${group}><${wrap}>${scalar("TRNUID", context.transaction_id, syntax)}<STATUS>${scalar("CODE", context.status.code, syntax)}${scalar("SEVERITY", context.status.severity, syntax)}${scalar("MESSAGE", context.status.message, syntax)}</STATUS><${stmt}>${scalar("CURDEF", context.currency, syntax)}<${acct}>${scalar("BANKID", account.bank_id, syntax)}${scalar("BRANCHID", account.branch_id, syntax)}${scalar("ACCTID", account.account_id, syntax)}${scalar("ACCTTYPE", account.account_type, syntax)}${scalar("ACCTKEY", account.key, syntax)}</${acct}><BANKTRANLIST>${scalar("DTSTART", context.start, syntax)}${scalar("DTEND", context.end, syntax)}")
			$next = { ..writer, opened: True, statement: True, list_open: True, kind, balances: [], header: context.header }
		}
		Transaction(value) => {
			if !writer.statement or !writer.list_open {
				return Err(InvalidOfx(write_error(TransactionOutsideList)))
			}
			validate_transaction(value).map_err(|detail| InvalidOfx(write_error(detail)))?
			$text = Str.concat($text, transaction_text(value, syntax).map_err(|detail| InvalidOfx(write_error(detail)))?)
		}
		LedgerBalance(balance) | AvailableBalance(balance) => {
			if !writer.statement {
				return Err(InvalidOfx(write_error(BalanceOutsideStatement)))
			}
			if !decimal(balance.amount) or !timestamp(balance.as_of) {
				return Err(InvalidOfx(write_error(InvalidBalance(balance))))
			}
			name = match event {
				LedgerBalance(_) => "LEDGERBAL"
				_ => "AVAILBAL"
			}
			if writer.balances.contains(name) or (name == "LEDGERBAL" and writer.balances.contains("AVAILBAL")) {
				return Err(InvalidOfx(write_error(BalanceOrder)))
			}
			$text = Str.concat($text, "${if (writer.list_open) "</BANKTRANLIST>" else ""}<${name}>${scalar("BALAMT", balance.amount, syntax)}${scalar("DTASOF", balance.as_of, syntax)}</${name}>\n")
			$next = { ..writer, list_open: False, balances: writer.balances.append(name) }
		}
		StatementEnd => {
			if !writer.statement {
				return Err(InvalidOfx(write_error(StatementEnded)))
			}
			group = if (writer.kind == Bank) "BANKMSGSRSV1" else "CREDITCARDMSGSRSV1"
			wrap = if (writer.kind == Bank) "STMTTRNRS" else "CCSTMTTRNRS"
			stmt = if (writer.kind == Bank) "STMTRS" else "CCSTMTRS"
			$text = Str.concat($text, "${if (writer.list_open) "</BANKTRANLIST>" else ""}</${stmt}></${wrap}></${group}>\n")
			$next = { ..writer, statement: False, list_open: False }
		}
	}
	bytes = encode_text($text, writer.props.encoding).map_err(|error| InvalidOfx(error))?
	if bytes.len() > writer.props.max_record_bytes {
		return Err(InvalidOfx(write_error(LimitExceeded({ resource: RecordBytes, max: writer.props.max_record_bytes, observed: AtLeast((writer.props.max_record_bytes) + 1) }))))
	}
	Ok({ writer: $next, bytes })
}

sample_xml : Str
sample_xml = "<OFX><BANKMSGSRSV1><STMTTRNRS><TRNUID>0</TRNUID><STATUS><CODE>0</CODE><SEVERITY>INFO</SEVERITY></STATUS><STMTRS><CURDEF>AUD</CURDEF><BANKACCTFROM><BANKID>012</BANKID><ACCTID>000123</ACCTID><ACCTTYPE>CHECKING</ACCTTYPE></BANKACCTFROM><BANKTRANLIST><DTSTART>20260101</DTSTART><DTEND>20260201</DTEND><STMTTRN><TRNTYPE>DEBIT</TRNTYPE><DTPOSTED>20260103120000[-5:EST]</DTPOSTED><TRNAMT>-12.30</TRNAMT><FITID>00001</FITID><NAME>Café &amp; tea</NAME><MEMO>One</MEMO></STMTTRN></BANKTRANLIST><LEDGERBAL><BALAMT>100.00</BALAMT><DTASOF>20260201</DTASOF></LEDGERBAL></STMTRS></STMTTRNRS></BANKMSGSRSV1></OFX>"

expect {
	document = OFX.parse_str(sample_xml, {})?
	statement = document.statements.first()?
	value = statement.transactions.first()?
	statement.context.account.account_id == "000123" and value.amount == "-12.30" and value.id == "00001" and value.name == "Café & tea" and value.posted == "20260103120000[-5:EST]"
}

expect {
	document = OFX.parse_str(sample_xml, {})?
	xml = OFX.encode(document, {})?
	sgml = OFX.encode(document, { syntax: Sgml102 })?
	OFX.parse_bytes(xml, {}) == Ok(document) and OFX.parse_bytes(sgml, {}) == Ok(document)
}

expect {
	document = OFX.parse_str(sample_xml, {})?
	encoded = OFX.encode(document, { syntax: Sgml102, encoding: Windows1252 })?
	encoded.contains(233) and OFX.parse_bytes(encoded, {}) == Ok(document) and OFX.parse_bytes(encoded, { encoding: Utf8 }).is_err()
}

expect {
	bytes = sample_xml.to_utf8()
	expected = List.from_iter((OFX.decoder({})).read_iter([bytes].iter()))
	actual = List.from_iter((OFX.decoder({})).read_iter(bytes.map(|byte| [byte]).iter()))
	expected == actual and expected.last() == Ok(Ok(Finished({ emitted_items: 4, rejected_records: 0 })))
}

## Preserve the correction target and action through an XML to SGML round trip.
expect {
	source = sample_xml.replace_first("</FITID>", "</FITID><CORRECTFITID>00002</CORRECTFITID><CORRECTACTION>REPLACE</CORRECTACTION>")
	document = OFX.parse_str(source, {})?
	correcting = document.statements.first()?.transactions.first()?
	sgml = OFX.encode(document, { syntax: Sgml102 })?
	correcting.extensions == [
		Element({ name: "CORRECTFITID", attributes: [], children: [Text("00002")] }),
		Element({ name: "CORRECTACTION", attributes: [], children: [Text("REPLACE")] }),
	] and OFX.parse_bytes(sgml, {}) == Ok(document)
}

## A writer must reject correction fields placed inside another extension.
expect {
	document = OFX.parse_str(sample_xml, {})?
	statement = document.statements.first()?
	first = statement.transactions.first()?
	[("CORRECTFITID", "00002"), ("CORRECTACTION", "DELETE")].all(
		|(field_name, value)| {
			field_node = Element({ name: field_name, attributes: [], children: [Text(value)] })
			nested = Element({ name: "PAYEE", attributes: [], children: [field_node] })
			invalid = OFX.{ statements: [{ ..statement, transactions: [{ ..first, extensions: [nested] }] }] }
			[OFX.encode(invalid, {}), OFX.encode(invalid, { syntax: Sgml102 })].all(
				|result| match result {
					Err(InvalidOfx(error)) => error.problem == InvalidParent({ element: field_name, parent: "PAYEE" })
					_ => False
				},
			)
		},
	)
}

## Correction fields belong directly to a transaction in both OFX dialects.
expect {
	document = OFX.parse_str(sample_xml, {})?
	sgml = Str.from_utf8(OFX.encode(document, { syntax: Sgml102 })?)?
	[("CORRECTFITID", "00002"), ("CORRECTACTION", "REPLACE")].all(
		|(field_name, value)| {
			xml = sample_xml.replace_first("</BANKTRANLIST>", "<${field_name}>${value}</${field_name}></BANKTRANLIST>")
			sgml_source = sgml.replace_first("</BANKTRANLIST>", "<${field_name}>${value}</BANKTRANLIST>")
			[xml, sgml_source].all(
				|source| {
					bytes = source.to_utf8()
					full = OFX.parse_bytes(bytes, {})
					stream = OFX.decoder({}).collect(bytes.iter().map(|byte| [byte]))
					match (full, stream) {
						(Err(InvalidOfx(first)), Err(InvalidOfx(second))) =>
							first.problem == InvalidParent({ element: field_name, parent: "BANKTRANLIST" }) and first == second
						_ => False
					}
				},
			)
		},
	)
}

expect {
	invalid = sample_xml.replace_each("-12.30", "bad")
	reported = List.from_iter((OFX.decoder({ errors: { policy: ReportInvalidRecords } })).read_iter([invalid.to_utf8()].iter()))
	skipped = List.from_iter((OFX.decoder({ errors: { policy: SkipInvalidRecords } })).read_iter([invalid.to_utf8()].iter()))
	reported.len() == 5 and skipped.len() == 4 and reported.last() == Ok(Ok(Finished({ emitted_items: 3, rejected_records: 1 }))) and OFX.parse_str(invalid, {}).is_err()
}

expect OFX.parse_bytes(sample_xml.to_utf8(), { max_depth: 3 }).is_err()
expect OFX.parse_bytes(sample_xml.to_utf8(), { max_token_bytes: 5 }).is_err()
expect OFX.parse_bytes(sample_xml.to_utf8(), { syntax: Sgml }).is_err()
expect OFX.parse_str(sample_xml.replace_each("</OFX>", ""), {}).is_err()
expect OFX.parse_str(sample_xml.replace_each("<OFX>", "<!DOCTYPE OFX><OFX>"), {}).is_err()
expect OFX.parse_str(sample_xml.replace_each("20260103120000[-5:EST]", "20260230000000"), {}).is_err()
expect decimal("-0.000001") and !decimal("NaN") and !decimal("1e3")
expect timestamp("20240229120000.123[5.5:IST]") and !timestamp("20230229")

valid_text : Str -> Bool
valid_text = |value| {
	# Str already guarantees UTF-8. XML 1.0 excludes ASCII controls other than
	# tab/newline/CR, and the two BMP noncharacters U+FFFE and U+FFFF.
	bytes = value.to_utf8()
	var $at = 0
	while $at < bytes.len() {
		byte = bytes.get($at) ?? 0
		if byte < 0x20 and byte != '\t' and byte != '\n' and byte != '\r' {
			return False
		}
		if byte == 0xEF and bytes.get($at + 1) == Ok(0xBF) and (bytes.get($at + 2) == Ok(0xBE) or bytes.get($at + 2) == Ok(0xBF)) {
			return False
		}
		$at = $at + 1
	}
	True
}

placement : Str, Str -> Bool
placement = |name, parent| match name {
	"STMTTRN" => parent == "BANKTRANLIST"
	"CODE" | "SEVERITY" | "MESSAGE" => parent == "STATUS"
	"TRNUID" | "CLTCOOKIE" => parent == "STMTTRNRS" or parent == "CCSTMTTRNRS"
	"STATUS" => parent == "STMTTRNRS" or parent == "CCSTMTTRNRS" or parent == "SONRS"
	"DTSERVER" | "LANGUAGE" | "USERKEY" => parent == "SONRS"
	"FI" => parent == "SONRS"
	"ORG" | "FID" => parent == "FI"
	"TRNTYPE" | "DTPOSTED" | "TRNAMT" | "FITID" | "CORRECTFITID" | "CORRECTACTION" | "CHECKNUM" | "MEMO" => parent == "STMTTRN"
	"BANKID" | "BRANCHID" => parent == "BANKACCTFROM" or parent == "BANKACCTTO"
	"ACCTID" | "ACCTTYPE" | "ACCTKEY" => ["BANKACCTFROM", "BANKACCTTO", "CCACCTFROM", "CCACCTTO"].contains(parent)
	"BALAMT" | "DTASOF" => parent == "LEDGERBAL" or parent == "AVAILBAL"
	"BANKTRANLIST" | "LEDGERBAL" | "AVAILBAL" | "CURDEF" => parent == "STMTRS" or parent == "CCSTMTRS"
	"BANKACCTFROM" => parent == "STMTRS"
	"CCACCTFROM" => parent == "CCSTMTRS"
	"DTSTART" | "DTEND" => parent == "BANKTRANLIST"
	"STMTRS" => parent == "STMTTRNRS"
	"CCSTMTRS" => parent == "CCSTMTTRNRS"
	"STMTTRNRS" => parent == "BANKMSGSRSV1"
	"CCSTMTTRNRS" => parent == "CREDITCARDMSGSRSV1"
	"BANKMSGSRSV1" | "CREDITCARDMSGSRSV1" | "SIGNONMSGSRSV1" => parent == "OFX"
	"SONRS" => parent == "SIGNONMSGSRSV1"
	_ => True
}

expect OFX.parse_str(sample_xml.replace_each("</BANKTRANLIST>", "</BANKTRANLIST><CURDEF>USD</CURDEF>"), {}).is_err()
expect OFX.parse_str(sample_xml.replace_each("</LEDGERBAL>", "</LEDGERBAL><LEDGERBAL><BALAMT>999</BALAMT><DTASOF>20260201</DTASOF></LEDGERBAL>"), {}).is_err()
expect OFX.parse_str(sample_xml.replace_each("<BANKTRANLIST>", "").replace_each("</BANKTRANLIST>", ""), {}).is_err()
expect OFX.parse_str(sample_xml.replace_each("<OFX>", "<OFX><!-- bad -- comment -->"), {}).is_err()
expect OFX.parse_bytes("\u(feff)${sample_xml}".to_utf8(), {}).is_ok()
expect {
	document = OFX.parse_str(sample_xml, {})?
	statement = document.statements.first()?
	value = statement.transactions.first()?
	opened = write_event(initial_writer({ encoding: Windows1252 }), StatementStart(statement.context))?
	write_event(opened.writer, Transaction({ ..value, name: "😀" })).is_err()
}

transaction_text : OFX.Transaction, OFX.Syntax -> Try(Str, OFX.Problem)
transaction_text = |value, syntax| {
	var $body = "<STMTTRN>"
	extension = { syntax, depth: 0.U64, parent: "STMTTRN" }
	var $extensions = value.extensions
	for pair in [("TRNTYPE", value.type), ("DTPOSTED", value.posted), ("TRNAMT", value.amount), ("FITID", value.id), ("CHECKNUM", value.check_number), ("NAME", value.name), ("MEMO", value.memo)] {
		while !$extensions.is_empty() {
			next_rank = $extensions.find_first(|node| field_rank(node.name() ?? "") < 999).map_ok(|node| field_rank(node.name() ?? "")) ?? 999
			if next_rank > field_rank(pair.0) {
				break
			}
			node = $extensions.first() ?? Text("")
			$body = Str.concat($body, node_xml(node, extension)?)
			$extensions = $extensions.drop_first(1)
		}
		$body = Str.concat($body, scalar(pair.0, pair.1, syntax))
	}
	for node in $extensions {
		$body = Str.concat($body, node_xml(node, extension)?)
	}
	Ok("${$body}</STMTTRN>\n")
}

field_rank : Str -> U64
field_rank = |name| ["TRNTYPE", "DTPOSTED", "DTUSER", "DTAVAIL", "TRNAMT", "FITID", "CORRECTFITID", "CORRECTACTION", "SRVRTID", "CHECKNUM", "REFNUM", "SIC", "PAYEEID", "NAME", "PAYEE", "EXTDNAME", "BANKACCTTO", "CCACCTTO", "MEMO", "IMAGEDATA", "CURRENCY", "ORIGCURRENCY", "INV401KSOURCE"].find_first_index(|known| known == name) ?? 999

expect OFX.parse_str(sample_xml.replace_each("<BANKMSGSRSV1>", "<BANKMSGSRSV1><CURDEF>USD</CURDEF>"), {}).is_err()
expect OFX.parse_str(sample_xml.replace_each("</OFX>", "<TAXMSGSRSV1></TAXMSGSRSV1></OFX>"), {}).is_err()
expect {
	document = OFX.parse_str(sample_xml, {})?
	statement = document.statements.first()?
	value = statement.transactions.first()?
	opened = write_event(initial_writer({}), StatementStart(statement.context))?
	collision = Element({ name: "FITID", attributes: [], children: [Text("duplicate")] })
	write_event(opened.writer, Transaction({ ..value, extensions: [collision] })).is_err()
}

expect {
	xml = "<?xml version=\"1.0\" encoding=\"windows-1252\"?>${sample_xml.replace_each("Café &amp; tea", "<![CDATA[Café & tea]]>")}"
	encoded = encode_text(xml, Windows1252)?
	OFX.parse_bytes(encoded, {}).map_ok(|document| document.statements.first().map_ok(|statement| statement.transactions.first().map_ok(|value| value.name))) == Ok(Ok(Ok("Café & tea")))
}
expect {
	body = sample_xml.split_on("<STMTTRN>").last() ?? ""
	record = "<STMTTRN>${body.split_on("</STMTTRN>").first() ?? ""}</STMTTRN>"
	OFX.parse_bytes(sample_xml.to_utf8(), { max_record_bytes: record.count_utf8_bytes() - 1 }).is_err()
}
expect {
	document = OFX.parse_str(sample_xml, {})?
	statement = document.statements.first()?
	value = statement.transactions.first()?
	opened = write_event(initial_writer({}), StatementStart(statement.context))?
	nul = Element({ name: "VENDOR", attributes: [], children: [Text("\u(0)")] })
	write_event(opened.writer, Transaction({ ..value, extensions: [nul] })).is_err()
}
expect {
	document = OFX.parse_str(sample_xml, {})?
	context = document.statements.first()?.context
	write_event(initial_writer({ syntax: Sgml102 }), StatementStart({ ..context, header: { ..context.header, old_uid: "a:b" } })).is_err() and write_event(initial_writer({ syntax: Sgml102 }), StatementStart({ ..context, header: { ..context.header, old_uid: "a<b" } })).is_err()
}
expect {
	bytes = "\u(feff)${sample_xml}".to_utf8()
	List.from_iter((OFX.decoder({})).read_iter([bytes].iter())) == List.from_iter((OFX.decoder({})).read_iter(bytes.map(|byte| [byte]).iter()))
}

expect {
	document = OFX.parse_str(sample_xml, {})?
	statement = document.statements.first()?
	opened = write_event(initial_writer({}), StatementStart(statement.context))?
	balance = statement.ledger_balance?
	once = write_event(opened.writer, LedgerBalance(balance))?
	write_event(once.writer, LedgerBalance(balance)).is_err()
}
expect !timestamp("20260101[5:EST:extra]") and !timestamp("20260101[5:EST]extra]")

expect OFX.parse_str("<?xml version=\"1.0\"?><?xml version=\"1.0\"?>${sample_xml}", {}).is_err()
expect OFX.parse_str(" <?xml version=\"1.0\"?>${sample_xml}", {}).is_err()

valid_name : Str -> Bool
valid_name = |name| {
	bytes = name.to_utf8()
	first = bytes.first() ?? 0
	if !((first >= 'A' and first <= 'Z') or first == '_' or first == ':') {
		return False
	}
	var $at = 1.U64
	while $at < bytes.len() {
		byte = bytes.get($at) ?? 0
		if !((byte >= 'A' and byte <= 'Z') or (byte >= '0' and byte <= '9') or byte == '.' or byte == '_' or byte == ':') {
			return False
		}
		$at = $at + 1
	}
	True
}
expect {
	document = OFX.parse_str(sample_xml, {})?
	statement = document.statements.first()?
	value = statement.transactions.first()?
	opened = write_event(initial_writer({}), StatementStart(statement.context))?
	["1EXT", ".EXT"].all(|name| write_event(opened.writer, Transaction({ ..value, extensions: [Element({ name, attributes: [], children: [Text("x")] })] })).is_err())
}
expect OFX.parse_str(sample_xml.replace_each("<OFX>", "<OFX><1EXT></1EXT>"), {}).is_err()

aggregate_whitespace : Xml.Node -> Bool
aggregate_whitespace = |node| match node {
	Text(_) => False
	Element(element) => element.attributes.is_empty() and element.children.all(
		|child| match child {
			Text(value) => value.trim().is_empty()
			Element(_) => True
		},
	)
}

scalar_fields : Xml.Node, List(Str) -> Try({}, OFX.Problem)
scalar_fields = |node, allowed| {
	if !aggregate_whitespace(node) {
		return Err(InvalidAggregate)
	}
	for child in children(node) {
		if !allowed.contains(child.name() ?? "") or !children(child).is_empty() {
			return Err(UnsupportedScalarField(child.name() ?? ""))
		}
		match child {
			Element(element) if !element.attributes.is_empty() => return Err(FieldAttributesUnsupported)
			_ => {}
		}
	}
	Ok({})
}
expect OFX.parse_str(sample_xml.replace_each("</BANKACCTFROM>", "<EXTRA>x</EXTRA></BANKACCTFROM>"), {}).is_err()
expect OFX.parse_str(sample_xml.replace_each("</LEDGERBAL>", "<EXTRA>x</EXTRA></LEDGERBAL>"), {}).is_err()
expect OFX.parse_str(sample_xml.replace_each("<STMTTRN>", "<STMTTRN>discarded"), {}).is_err()

xml_encoding : Str -> Try([Utf8, Windows1252, Ascii], OFX.Problem)
xml_encoding = |text| {
	xml = Xml.parse_str("${text}<v/>", {}).map_err(|_| MalformedXmlDeclaration)?
	match xml.declaration {
		Err(_) => Err(MissingXmlDeclaration)
		Ok(declaration) => match declaration.encoding {
			Err(_) | Ok(Utf8Encoding) => Ok(Utf8)
			Ok(OtherEncoding(value)) => match lower(value) {
				"windows-1252" => Ok(Windows1252)
				"us-ascii" => Ok(Ascii)
				_ => Err(UnsupportedEncoding(value))
			}
		}
	}
}
expect OFX.parse_bytes("<?xml version=\"1.0\" encoding=\"UTF-8\"?>${sample_xml}".to_utf8(), { encoding: Windows1252 }).is_err()
expect OFX.parse_str("<?xml version=\"1.0\" encoding=\"invalid-utf-8\"?>${sample_xml}", {}).is_err()

expect OFX.parse_str(sample_xml.replace_each("Café &amp; tea", "<![CDATA[  padded  ]]>"), {}).is_err()
expect OFX.parse_str(sample_xml.replace_each("<MEMO>One</MEMO>", "<MEMO><![CDATA[  padded  ]]></MEMO>"), {}).is_err()
expect {
	document = OFX.parse_str(sample_xml.replace_each("Café &amp; tea", "  ordinary  "), {})?
	document.statements.first()?.transactions.first()?.name == "ordinary"
}

expect ["", "\t\r\n", "plain & < > ]]> text", "Café 日本", "\u(20)\u(D7FF)\u(E000)\u(FFFD)", "\u(10000)\u(10FFFF)", "\u(0)", "\u(8)", "\u(B)", "\u(C)", "\u(1F)", "\u(FFFE)", "\u(FFFF)"].all(|value| valid_text(value) == Xml.parse_str("<v>${escape(value)}</v>", {}).is_ok())
expect ["0", "+0", "-1", "123456789012345678901234567890.0001", "0.00"].all(decimal)
expect ["", "+", "-", ".5", "1.", "1.2.3", "1e2", " 1", "1 ", "1\n"].all(|value| !decimal(value))

expect ["", "plain", "\r", "\n", "\r\n", "a\r\nb\rc\nd", "\n\r\n\r"].all(
	|text| {
		bytes = text.to_utf8()
		base = move(initial({}), '\r')
		var $same = True
		for first in (0.U64).to(bytes.len()) {
			start = bytes.take_first(first).fold(base, move)
			for last in first.to(bytes.len()) {
				bulk = move_span(start, bytes, first, last)
				individual = bytes.sublist({ start: first, len: last - first }).fold(start, move)
				$same = $same and { offset: bulk.offset, line: bulk.line, column: bulk.column, last_cr: bulk.last_cr } == { offset: individual.offset, line: individual.line, column: individual.column, last_cr: individual.last_cr }
			}
		}
		$same
	},
)

# Short spans ignore a distant line ending in an otherwise compact source;
# the span that actually contains it still advances the physical line.
expect {
	bytes = List.repeat('x', 131072).append('\n')
	first = move_span(initial({}), bytes, 0, 16)
	second = move_span(first, bytes, 16, 32)
	last = move_span(second, bytes, 32, bytes.len())
	first.offset == 16 and first.line == 1 and first.column == 17 and second.offset == 32 and second.line == 1 and second.column == 33 and last.offset == bytes.len() and last.line == 2 and last.column == 1 and !last.last_cr
}

expect {
	bytes = sample_xml.replace_each(">", ">\r\n").replace_each("-12.30", "bad").to_utf8()
	List.from_iter((OFX.decoder({})).read_iter([bytes].iter())) == List.from_iter((OFX.decoder({})).read_iter(bytes.map(|byte| [byte]).iter()))
}

expect {
	source = sample_xml.replace_each("Café &amp; tea", "<![CDATA[a>b]]>").replace_each("<MEMO>", "<!-- > ' \" -->\r\n<MEMO>")
	bytes = source.to_utf8()
	List.from_iter((OFX.decoder({})).read_iter([bytes].iter())) == List.from_iter((OFX.decoder({})).read_iter(bytes.map(|byte| [byte]).iter())) and OFX.parse_str(source, {})?.statements.first()?.transactions.first()?.name == "a>b"
}

expect {
	bytes = "\r\n${sample_xml}".to_utf8()
	[0, 1, 3, 7, 8, 16].all(|limit| List.from_iter((OFX.decoder({ max_token_bytes: limit })).read_iter([bytes].iter())) == List.from_iter((OFX.decoder({ max_token_bytes: limit })).read_iter(bytes.map(|byte| [byte]).iter())))
}

expect {
	bytes = sample_xml.to_utf8()
	body = Str.from_utf8(bytes.sublist({ start: 5, len: bytes.len() - 11 }))?
	second = body.replace_each("<TRNUID>0", "<TRNUID>2").replace_each("<CURDEF>AUD", "<CURDEF>USD").replace_each("<ACCTID>000123", "<ACCTID>000456")
	document = OFX.parse_str("<OFX>${body}${second}</OFX>", {})?
	first = document.statements.first()?.context
	last = document.statements.last()?.context
	document.statements.len() == 2 and first.account.account_id == "000123" and first.currency == "AUD" and first.transaction_id == "0" and last.account.account_id == "000456" and last.currency == "USD" and last.transaction_id == "2"
}

expect {
	failed = OFX.decoder({}).step({ bytes: "<OFX></BAD>".to_utf8(), end: Final })
	match failed.outcome {
		Failed(InvalidOfx(error)) => {
			after = failed.state.step({ bytes: "unread".to_utf8(), end: Final })
			text_position(error).offset == 11 and text_position(error).line == 1 and text_position(error).column == 12 and error.problem == MismatchedClosingTag({ actual: "BAD", expected: Ok("OFX") }) and after.consumed == 0 and after.outcome == Done
		}
		_ => False
	}
}

expect ["</>", "<OFX></>", "<OFX></OFX/>", "<OFX></ />", "<OFX><//>", "<OFX><>", "<?OFX?>", "<?OFX ?>", "<?xml?>", "<?xml ?>", "<![CDATA[>", "<![CDATA[]]>", "<OFX><![CDATA[]]></OFX>"].all(|source| OFX.parse_str(source, {}).is_err())

expect {
	source = sample_xml.replace_each("<MEMO>One</MEMO>", "<MEMO><![CDATA[]]></MEMO>")
	OFX.parse_str(source, {})?.statements.first()?.transactions.first()?.memo == ""
}

expect xml_whole(sample_xml.to_utf8(), {}).is_ok()

expect [sample_xml, "\u(feff)${sample_xml}", "<?xml version=\"1.0\" encoding=\"UTF-8\"?>${sample_xml}", sample_xml.replace_each("<MEMO>One</MEMO>", "<MEMO>one<!-- gap --><![CDATA[two]]>&amp;three</MEMO>"), sample_xml.replace_each("</STMTTRN>", "<VENDOR><ITEM>one<!-- gap --><![CDATA[two]]>&amp;three<INNER/>four</ITEM></VENDOR></STMTTRN>"), sample_xml.replace_each("-12.30", "bad"), sample_xml.replace_each("</NAME>", "</WRONG>"), sample_xml.replace_each("<MEMO>One</MEMO>", "<MEMO><![CDATA[ padded ]]></MEMO>"), "<OFX></OFX/>", "<OFX/>", "<!--before--><OFX/><!--after-->"].all(|source| OFX.parse_str(source, {}) == collect_bytes(source.to_utf8(), { encoding: Utf8 }))

expect {
	bytes = sample_xml.to_utf8()
	[0, 1, 8, 64, 128, 512, 1024].all(|limit| OFX.parse_bytes(bytes, { max_token_bytes: limit }) == collect_bytes(bytes, { max_token_bytes: limit }) and OFX.parse_bytes(bytes, { max_record_bytes: limit }) == collect_bytes(bytes, { max_record_bytes: limit }))
}

expect {
	node = Xml.parse_str("<STMTTRN>text<MEMO><EXTRA/></MEMO><MEMO>duplicate</MEMO></STMTTRN>", {})?.root
	transaction(node) == Err(DuplicateField("MEMO"))
}

expect {
	node = Xml.parse_str("<STMTTRN>text<MEMO><EXTRA/></MEMO></STMTTRN>", {})?.root
	transaction(node) == Err(UnexpectedTransactionText)
}

expect {
	node = Xml.parse_str("<STMTTRN><MEMO><EXTRA/></MEMO></STMTTRN>", {})?.root
	transaction(node) == Err(NestedTransactionScalar)
}

expect {
	statement = OFX.parse_str(sample_xml, {})?.statements.first()?
	value = statement.transactions.first()?
	opened = write_event(initial_writer({}), StatementStart(statement.context))?
	write_event(opened.writer, Transaction({ ..value, name: "bad\u(0)" })).is_err() and write_event(opened.writer, Transaction({ ..value, memo: "bad\u(FFFF)" })).is_err()
}

expect [Text(" direct "), Element({ name: "V", attributes: [], children: [] }), Element({ name: "V", attributes: [], children: [Text(" Café 日本 ")] }), Element({ name: "V", attributes: [], children: [Text(" a"), Element({ name: "B", attributes: [], children: [Text("b")] }), Text("c ")] })].all(|node| scalar_text(node) == node.text().trim())

expect {
	prefix = Str.repeat("x", 4096)
	source = "${prefix} 01234567890123456789012345678901 \r\n"
	slice = source.drop_first_bytes(prefix.count_utf8_bytes())?
	node = Element({ name: "FITID", attributes: [], children: [Text(slice)] })
	scalar_text(node) == "01234567890123456789012345678901"
}

expect {
	source = sample_xml.replace_each("</STMTTRN>", "<VENDOR><VALUE>a<INNER/>b</VALUE><![CDATA[ padded ]]></VENDOR></STMTTRN>")
	xml_whole(source.to_utf8(), {}).is_ok() and OFX.parse_str(source, {}) == collect_bytes(source.to_utf8(), { encoding: Utf8 })
}

expect {
	source = sample_xml.replace_each("</STMTTRN>", "<VENDOR><OFX/></VENDOR></STMTTRN>").replace_each("<LEDGERBAL><BALAMT>100.00</BALAMT><DTASOF>20260201</DTASOF></LEDGERBAL>", "")
	xml_whole(source.to_utf8(), {}).is_err() and OFX.parse_str(source, {}) == collect_bytes(source.to_utf8(), { encoding: Utf8 })
}

expect {
	source = sample_xml.replace_each("</STMTTRN>", "<VENDOR><VALUE><INNER/></VALUE></VENDOR></STMTTRN>")
	bytes = source.to_utf8()
	[0, 1, 5, 6, 7, 8, 9, 10, 16].all(|limit| OFX.parse_bytes(bytes, { max_depth: limit }) == collect_bytes(bytes, { max_depth: limit }))
}

expect {
	source = sample_xml.replace_each("<NAME>Café &amp; tea</NAME>", "<NAME>Café <!-- gap --><![CDATA[& tea]]></NAME>").replace_each("<MEMO>One</MEMO>", "<MEMO/><CHECKNUM>00042</CHECKNUM><PAYEE><NAME>Other</NAME></PAYEE><VENDOR>extension</VENDOR>")
	xml_whole(source.to_utf8(), {}).is_ok() and OFX.parse_str(source, {}) == collect_bytes(source.to_utf8(), { encoding: Utf8 })
}

expect [sample_xml.replace_each("</STMTTRN>", "<NAME/></STMTTRN>"), sample_xml.replace_each("<MEMO>One</MEMO>", "<MEMO><VENDOR/></MEMO>"), sample_xml.replace_each("<MEMO>One</MEMO>", "<MEMO bad='attribute'>One</MEMO>"), sample_xml.replace_each("</STMTTRN>", "unexpected text</STMTTRN>"), sample_xml.replace_each("</STMTTRN>", "<VENDOR/><VENDOR/></STMTTRN>"), sample_xml.replace_each("<FITID>00001</FITID>", ""), sample_xml.replace_each("<TRNAMT>-12.30</TRNAMT>", "<TRNAMT>invalid</TRNAMT>")].all(|source| OFX.parse_str(source, {}) == collect_bytes(source.to_utf8(), { encoding: Utf8 }))

expect {
	bytes = sample_xml.replace_each("</STMTTRN>", "<CHECKNUM/><VENDOR/></STMTTRN>").to_utf8()
	[0, 1, 5, 6, 7, 8, 9, 1024].all(|limit| OFX.parse_bytes(bytes, { max_fields: limit }) == collect_bytes(bytes, { max_fields: limit }))
}

expect {
	source = sample_xml.replace_each("<MEMO>One</MEMO>", "<MEMO>a<!--1-->b<![CDATA[c]]><!--2-->d</MEMO>")
	document = OFX.parse_str(source, {})?
	document.statements.first()?.transactions.first()?.memo == "abcd" and OFX.parse_str(source, {}) == collect_bytes(source.to_utf8(), { encoding: Utf8 })
}

expect ["00010101", "19000228", "20000229", "20240229", "24000229", "20260101", "2026010123", "202601012359", "20260101235960", "20260228235959", "99991231235960"].all(|value| timestamp(value) and timestamp_general(value))

expect ["", "2026010", "202601010", "20260101000", "2026010100000", "202601010000000", "00000101", "19000229", "20230229", "20260431", "20260001", "20261301", "20260100", "20260132", "2026010124", "202601012360", "20260101235961", "2026é01", "２０２６０１０１", "202601 1", "2026\u(0)101"].all(|value| !timestamp(value) and !timestamp_general(value))

expect ["20260101[+1]", "20260101[-12:WEST]", "20260101[14:]", "20260101235960.001[-5:EST]", "20260101000000.5[5.5:IST]", "20260101[15]", "20260101[-13]", "20260101[5.]"].all(|value| timestamp(value) == timestamp_general(value)) and timestamp("20260101[+1]") and timestamp("20260101235960.001[-5:EST]") and !timestamp("20260101[15]") and !timestamp("20260101[-13]")

expect ["DEBIT", "DIRECTDEBIT", "OTHER"].all(transaction_type) and ["", "credit", "DEBIT ", "INVALID"].all(|value| !transaction_type(value))

expect ["TRNTYPE", "DTPOSTED", "TRNAMT", "FITID", "NAME", "MEMO", "CHECKNUM"].all(|name| core_slot(name) < 7 and leaf_tag(name) and valid_name(name) and placement(name, "STMTTRN") and !capture_tag(name))

expect {
	source = sample_xml.replace_each("</STMTTRN>", "<CHECKNUM>00042</CHECKNUM></STMTTRN>")
	["TRNTYPE", "DTPOSTED", "TRNAMT", "FITID", "NAME", "MEMO", "CHECKNUM"].all(
		|name| {
			padded = source.replace_each("<${name}>", "<${name}>\t\u(2003)\r\n").replace_each("</${name}>", "\u(A0) </${name}>")
			xml_whole(padded.to_utf8(), {}).is_ok() and OFX.parse_str(padded, {}) == OFX.parse_str(source, {}) and OFX.parse_str(padded, {}) == collect_bytes(padded.to_utf8(), { encoding: Utf8 })
		},
	)
}

expect {
	source = sample_xml.replace_each("</STMTTRN>", "<CHECKNUM>00042</CHECKNUM></STMTTRN>")
	["TRNTYPE", "DTPOSTED", "TRNAMT", "FITID", "NAME", "MEMO", "CHECKNUM"].all(
		|name| {
			padded = source.replace_each("<${name}>", "<${name}><![CDATA[ \u(2003)]]>")
			xml_whole(padded.to_utf8(), {}).is_err() and OFX.parse_str(padded, {}).is_err() and OFX.parse_str(padded, {}) == collect_bytes(padded.to_utf8(), { encoding: Utf8 })
		},
	)
}

expect {
	statement = OFX.parse_str(sample_xml, {})?.statements.first()?
	value = statement.transactions.first()?
	opened = write_event(initial_writer({}), StatementStart(statement.context))?
	padded = "\u(2003)padded\u(A0)"
	[{ ..value, type: "INVALID", id: padded }, { ..value, type: "INVALID", name: padded }, { ..value, type: "INVALID", memo: padded }, { ..value, type: "INVALID", check_number: padded }].all(|changed| validate_transaction_fields(changed, True) == Err(UnnormalizedTransaction) and write_event(opened.writer, Transaction(changed)).is_err())
}

expect {
	source = sample_xml.replace_each("</STMTTRN>", "<CHECKNUM>00042</CHECKNUM></STMTTRN>")
	["TRNTYPE", "DTPOSTED", "TRNAMT", "FITID", "NAME", "MEMO", "CHECKNUM"].all(
		|name| {
			[source.replace_each("<${name}>", "<${name} forbidden='attribute'>"), source.replace_each("</${name}>", "<INNER/></${name}>"), source.replace_each("</STMTTRN>", "<${name}/></STMTTRN>")].all(|invalid| xml_whole(invalid.to_utf8(), {}).is_err() and OFX.parse_str(invalid, {}) == collect_bytes(invalid.to_utf8(), { encoding: Utf8 }))
		},
	)
}

text_position : OFX.Error -> { offset : U64, line : U64, column : U64 }
text_position = |error| match error.location {
	Text(position) => position
	_ => crash "OFX: text coordinates requested for a non-source diagnostic"
}

# Own complete failure identifiers while leaving successful fields source-backed.
own_ofx_problem : OFX.Problem -> OFX.Problem
own_ofx_problem = |problem| match problem {
	MalformedHeaderField(text) => MalformedHeaderField(DiagnosticOwnership.own_text(text))
	DuplicateHeaderField(text) => DuplicateHeaderField(DiagnosticOwnership.own_text(text))
	UnsupportedHeader(text) => UnsupportedHeader(DiagnosticOwnership.own_text(text))
	UnsupportedDataFormat(text) => UnsupportedDataFormat(DiagnosticOwnership.own_text(text))
	UnsupportedEncoding(text) => UnsupportedEncoding(DiagnosticOwnership.own_text(text))
	UnknownHeaderField(text) => UnknownHeaderField(DiagnosticOwnership.own_text(text))
	UnsupportedCharset(text) => UnsupportedCharset(DiagnosticOwnership.own_text(text))
	InvalidTagName(text) => InvalidTagName(DiagnosticOwnership.own_text(text))
	UnsupportedElement(text) => UnsupportedElement(DiagnosticOwnership.own_text(text))
	UnknownSgmlTag(text) => UnknownSgmlTag(DiagnosticOwnership.own_text(text))
	DuplicateBalance(text) => DuplicateBalance(DiagnosticOwnership.own_text(text))
	DuplicateExtension(text) => DuplicateExtension(DiagnosticOwnership.own_text(text))
	ExtensionOrder(text) => ExtensionOrder(DiagnosticOwnership.own_text(text))
	InvalidTransactionType(text) => InvalidTransactionType(DiagnosticOwnership.own_text(text))
	InvalidExtensionText(text) => InvalidExtensionText(DiagnosticOwnership.own_text(text))
	InvalidExtensionName(text) => InvalidExtensionName(DiagnosticOwnership.own_text(text))
	UnknownSgmlExtension(text) => UnknownSgmlExtension(DiagnosticOwnership.own_text(text))
	UnrepresentableCharacter(text) => UnrepresentableCharacter(DiagnosticOwnership.own_text(text))
	UnsupportedScalarField(text) => UnsupportedScalarField(DiagnosticOwnership.own_text(text))
	ContextOrder(text) => ContextOrder(DiagnosticOwnership.own_text(text))
	UnsuccessfulResponse(text) => UnsuccessfulResponse(DiagnosticOwnership.own_text(text))
	DuplicateField(text) => DuplicateField(DiagnosticOwnership.own_text(text))
	InvalidParent(detail) => InvalidParent({ element: DiagnosticOwnership.own_text(detail.element), parent: DiagnosticOwnership.own_text(detail.parent) })
	MismatchedClosingTag(detail) => MismatchedClosingTag({ actual: DiagnosticOwnership.own_text(detail.actual), expected: detail.expected.map_ok(DiagnosticOwnership.own_text) })
	InvalidBalance(value) => InvalidBalance({ amount: DiagnosticOwnership.own_text(value.amount), as_of: DiagnosticOwnership.own_text(value.as_of) })
	other => other
}
