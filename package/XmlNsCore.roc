import DiagnosticOwnership
import Diagnostic
import XmlNsTypes
import Streaming
import XmlCore

## XML with namespaces resolved, following
## [Namespaces in XML 1.0 (Third Edition)](https://www.w3.org/TR/xml-names/).
##
## Every element and attribute name is split into an optional prefix and a
## local part, and the prefix is resolved to the namespace bound to it in
## scope. A binding (an `xmlns` or `xmlns:p` attribute) covers its element
## and that element's descendants, and an inner binding shadows an outer
## one. Unprefixed elements are in the default namespace, if one is in
## scope; unprefixed attributes are in no namespace. The `xml` prefix is
## always bound to [Xml.Namespaced.xml_namespace].
##
## Names are resolved while the document is read, so only one tree is ever
## built. Declarations are kept in each element's `bindings`, in source
## order, and every name keeps its prefix, so a tree can be written back
## with the prefixes and declarations it was read with.
##
## ```roc
## expect {
##     doc = Xml.Namespaced.parse_str("<feed xmlns='http://www.w3.org/2005/Atom'><title>News</title></feed>", {})?
##     atom = Uri("http://www.w3.org/2005/Atom")
##     doc.root.children_named(atom, "title").map(|title| title.text()) == ["News"]
## }
## ```
##
## Namespace names are compared as strings, as the specification requires,
## and a namespace problem is reported with the location of the start tag.
## Problems are reported in document order: a namespace problem in a start
## tag comes before a well-formedness error later in the document.
XmlNsCore := {
	declaration : Try(XmlCore.Declaration, [Missing]),
	root : XmlNsCore.Node,
}.{

	## Compare two documents structurally (declaration and tree).
	is_eq : _

	## Hash a document, so documents can be `Dict` keys and `Set` members.
	to_hash : _

	## The namespace a name is in. `xmlns=""` puts unprefixed elements in
	## `NoNamespace`, and unprefixed attributes are always in it.
	Namespace : XmlNsTypes.Namespace

	## A resolved name: its namespace, its local part, and the prefix it was
	## written with.
	##
	## ```roc
	## expect {
	##     doc = Xml.Namespaced.parse_str("<s:svg xmlns:s='http://www.w3.org/2000/svg'/>", {})?
	##     name = doc.root.name()?
	##     name.namespace == Uri("http://www.w3.org/2000/svg") and name.local == "svg" and name.prefix == Prefix("s")
	## }
	## ```
	Name : XmlNsTypes.Name

	## A namespace declaration: `xmlns:p="u"` binds `Prefix("p")`, and
	## `xmlns="u"` binds `Default` (to `NoNamespace` for `xmlns=""`).
	Binding : XmlNsTypes.Binding

	## An attribute other than a namespace declaration, with its resolved
	## name and its decoded value.
	Attribute : XmlNsTypes.Attribute

	## An element or text node of a namespaced document.
	##
	## An `Element` holds its resolved `name`, the namespace declarations it
	## makes in `bindings` (in source order), its other `attributes` in source
	## order, and its `children` in document order. `Text` is as in
	## [Xml.Node].
	Node : XmlNsTypes.Node

	## A rule of Namespaces in XML 1.0 that a document breaks.
	##
	## - `UndeclaredPrefix(p)`: an element or attribute name uses a prefix
	##   with no binding in scope.
	## - `ReservedPrefix(p)`: `xmlns` is declared or used as an element
	##   prefix, or `xml` is bound to a namespace other than its own.
	## - `ReservedNamespace(u)`: the `xml` or `xmlns` namespace is bound to
	##   another prefix or as the default.
	## - `EmptyNamespace(p)`: `xmlns:p=""`, which XML 1.0 does not allow.
	## - `NotAQName(name)`: more than one colon, or an empty or malformed
	##   prefix or local part.
	## - `DuplicateAttribute(name)`: two attributes with the same namespace and
	##   local name, such as `a:x` and `b:x` with `a` and `b` bound to the
	##   same namespace.
	Problem : [
		UndeclaredPrefix(Str),
		ReservedPrefix(Str),
		ReservedNamespace(Str),
		EmptyNamespace(Str),
		NotAQName(Str),
		DuplicateAttribute(Name),
	]

	## A namespace problem and the location of the start tag it is in.
	NamespaceProblem : Diagnostic(Problem)

	## Why reading stopped: an [Xml.ReadError], or a namespace problem.
	ReadError : [
		InvalidXml(XmlCore.Error),

		InvalidNamespace(NamespaceProblem),
	]

	## One step through a namespaced document, as [Xml.Event] with resolved
	## names and an element's namespace declarations in `bindings`.
	Event : [
		Start({ name : Name, bindings : List(Binding), attributes : List(Attribute) }),
		End(Name),
		Text(Str),
	]

	## Chunked namespace errors retain original byte positions.
	StreamError : [InvalidXml(XmlCore.StreamError), InvalidNamespace(NamespaceProblem)]

	## Configured namespace-aware decoder for the shared reader contract.
	Decoder : Streaming.Decoder(NamespaceChunkState, Event, StreamError)

	## Call `.read_iter(chunks)`, `.read_stream(source)`, or `.step({ bytes, end })`.
	decoder : XmlCore.StreamProps -> Decoder
	decoder = |props| Streaming.decoder({ initial_state: NamespaceChunkState.{ inner: XmlCore.namespace_decoder(props), scope: empty_scope, done: False }, step: namespace_chunk_step, errors: props.errors })

	## A pull reader that resolves namespaces as it reads, as [Xml.Reader]
	## does for names as written. Keep only the latest reader and `return`
	## from the loop's `Done` arm.
	Reader :: {
		inner : XmlCore.Reader,
		scope : Scope,
		last_start : [Started({ name : Name, bindings : List(Binding), attributes : List(Attribute) }), NotStarted],
	}.{

		## The next event, `Done` at the end of the document, or `Failed`.
		next : Reader -> [Event(XmlNsCore.Event, Reader), Done, Failed(XmlNsCore.ReadError)]
		next = |input_reader| {
			inner = input_reader.inner
			scope = input_reader.scope
			match inner.next() {
				Event(Start(tag), rest) =>
					match resolve_start(scope, tag.name, tag.attributes) {
						Ok(resolved) => {
							start = { name: resolved.name, bindings: resolved.bindings, attributes: resolved.attributes }
							Event(Start(start), { inner: rest, scope: resolved.scope, last_start: Started(start) })
						}

						Err(problem) => {
							Failed(InvalidNamespace(Diagnostic.{ problem: own_problem(problem), location: rest.metadata().location, path: [] }))
						}
					}

				Event(End(_), rest) => {
					name = scope.names.last() ?? { namespace: NoNamespace, local: "", prefix: Unprefixed }
					Event(End(name), { inner: rest, scope: pop_scope(scope), last_start: NotStarted })
				}

				Event(Text(text), rest) => Event(Text(text), { inner: rest, scope, last_start: NotStarted })
				Done => Done
				Failed(error) => Failed(widen(error))
			}
		}

		## Directly after a `Start` event, that element and its subtree, and
		## the reader after its end tag. `NotAfterStart` otherwise.
		element : Reader -> [Element(XmlNsCore.Node, Reader), Failed(XmlNsCore.ReadError), NotAfterStart]
		element = |input_reader| {
			projection : ProjectedElement(ElementHead, XmlNsCore.Node)
			projection = {
				head: |name, bindings, attributes| { name, bindings, attributes },
				text: |text| Text(text),
				branch: |head, children| Element({ name: head.name, bindings: head.bindings, attributes: head.attributes, children }),
				leaf: |head, child| Element({ name: head.name, bindings: head.bindings, attributes: head.attributes, children: [child] }),
			}
			match input_reader.last_start {
				NotStarted => NotAfterStart
				Started(start) => build_element(input_reader, start, projection, |_| {}, project_expanded_head)
			}
		}

		## Build a validated subtree as your own type directly after a `Start`
		## event. Returns the node and the reader after the end tag, or
		## `NotAfterStart` at any other position.
		##
		## `projection.head` receives the resolved element name, namespace
		## declarations, and resolved attributes. `projection.text` converts
		## parsed text. `projection.branch` builds the element from its children.
		## `projection.leaf` builds the equivalent element for a single child.
		##
		## `prepare` derives a value from the default namespace in scope and,
		## for a prefixed opening element, from its namespace as well. For a
		## nested start without declarations, `prepared_head` can use the
		## matching preparation for the default namespace or the exact opening
		## prefix. It receives the element's prefix and local name, and the
		## validated unprefixed attributes in source order, with decoded values.
		## A successful prepared head should match `projection.head`. Return
		## `UseExpanded` to have the parser call `projection.head`.
		##
		## The opening element, other prefixes, and qualified attributes use
		## `projection.head`. A nested namespace declaration can restart the
		## subtree with expanded heads, so callbacks may be called again. XML
		## and namespace errors follow the same order as `element`.
		element_with_prepared_leaf : Reader, ProjectedElement(head, node), (XmlNsCore.Namespace -> prepared), PreparedHead(head, prepared) -> [Element(node, Reader), Failed(XmlNsCore.ReadError), NotAfterStart]
		element_with_prepared_leaf = |input_reader, projection, prepare, prepared_head| {
			match input_reader.last_start {
				NotStarted => NotAfterStart
				Started(start) => match start.name.prefix {
					Unprefixed => build_element(
						input_reader,
						start,
						projection,
						prepare,
						|prepared, entries, active, default_namespace, name, attributes, project| {
							project_prepared_head(prepared, entries, active, default_namespace, name, attributes, project, prepared_head)
						},
					)
					Prefix(prefix) => {
						opening_namespace = start.name.namespace
						written_prefix = "${prefix}:"
						build_element(
							input_reader,
							start,
							projection,
							|default_namespace| { default: prepare(default_namespace), prefix, written_prefix, opening: prepare(opening_namespace) },
							|prepared, entries, active, default_namespace, name, attributes, project| {
								project_prepared_prefix_head(prepared, entries, active, default_namespace, name, attributes, project, prepared_head)
							},
						)
					}
				}
			}
		}

		## Original position and declaration of this pull reader.
		metadata : Reader -> XmlCore.Metadata
		metadata = |input_reader| input_reader.inner.metadata()

	}

	## A [XmlNsCore.Reader] positioned before the root element. The limits of
	## `props` apply, and `namespaces` is always set.
	reader : Str, XmlCore.ReaderProps -> Try(Reader, ReadError)
	reader = |input, props| {
		namespaced = { max_depth: props.max_depth, max_elements: props.max_elements, max_attributes: props.max_attributes, namespaces: True }
		match XmlCore.reader(input, namespaced) {
			Ok(inner) => Ok({ inner, scope: empty_scope, last_start: NotStarted })
			Err(error) => Err(widen(error))
		}
	}

	## An expanded source attribute, including namespace declarations.
	SourceAttribute : { name : Name, value : Str, span : XmlCore.SourceSpan }

	## Authored events with expanded names and ordered attribute source ranges.
	SourceEvent : [
		Start({ name : Name, attributes : List(SourceAttribute), span : XmlCore.SourceSpan, empty : Bool }),
		End(XmlCore.SourceSpan),
		Text({ value : Str, span : XmlCore.SourceSpan }),
		CData({ value : Str, span : XmlCore.SourceSpan }),
		Comment({ value : Str, span : XmlCore.SourceSpan }),
		ProcessingInstruction({ target : Str, data : Str, span : XmlCore.SourceSpan }),
		Declaration(XmlCore.SourceSpan),
		Gap(XmlCore.SourceSpan),
	]

	## Fold validated lexical source events while resolving namespace scope.
	fold_source : Str, XmlCore.ReaderProps, state, (state, SourceEvent -> state) -> Try(state, ReadError)
	fold_source = |input, props, initial, on_event| {
		namespaced = { max_depth: props.max_depth, max_elements: props.max_elements, max_attributes: props.max_attributes, namespaces: True }
		folded = XmlCore.fold_source(
			input,
			namespaced,
			{ bound: { entries: [], active: Box.box(Dict.empty()), default_index: none }, marks: [], value: initial },
			|state, event| {
				match event {
					Start(tag) => {
						mark = state.bound.entries.len()
						resolved = resolve_source_start(state.bound, tag.name, tag.attributes, tag.attribute_spans)?
						value = on_event(state.value, Start({ name: resolved.name, attributes: resolved.attributes, span: tag.span, empty: tag.empty }))
						bound = if (tag.empty and resolved.bound.entries.len() > mark) source_unbind_to(resolved.bound, mark) else resolved.bound
						marks = if (tag.empty) state.marks else state.marks.append(mark)
						Ok({ bound, marks, value })
					}
					End(span) => {
						mark = state.marks.last() ?? 0
						bound = if (state.bound.entries.len() > mark) source_unbind_to(state.bound, mark) else state.bound
						Ok({ bound, marks: state.marks.drop_last(1), value: on_event(state.value, End(span)) })
					}
					Text(text) => Ok({ ..state, value: on_event(state.value, Text(text)) })
					CData(text) => Ok({ ..state, value: on_event(state.value, CData(text)) })
					Comment(comment) => Ok({ ..state, value: on_event(state.value, Comment(comment)) })
					ProcessingInstruction(pi) => Ok({ ..state, value: on_event(state.value, ProcessingInstruction(pi)) })
					Declaration(span) => Ok({ ..state, value: on_event(state.value, Declaration(span)) })
					Gap(span) => Ok({ ..state, value: on_event(state.value, Gap(span)) })
				}
			},
		)
		match folded {
			Folded(state) => Ok(state.value)
			Failed(error) => Err(widen(error))
			Rejected(problem, at) => Err(InvalidNamespace(Diagnostic.{ problem: own_problem(problem), location: at, path: [] }))
		}
	}

	## Parse one complete namespaced document within the limits of `props`.
	##
	## ```roc
	## expect Xml.Namespaced.parse_str("<p:a/>", { limits: Bounded({}) }) == Err(InvalidNamespace(Parser.Diagnostic.{ problem: UndeclaredPrefix("p"), location: Text({ offset: 0, line: 1, column: 1 }), path: [] }))
	## ```
	parse : Str, XmlCore.ReaderProps -> Try(XmlNsCore, ReadError)
	parse = |input, props| {
		opened = XmlNsCore.reader(input, props)?
		declaration = opened.metadata().declaration
		# Explicit dispatch avoids roc-lang/roc#13204; restore receiver syntax after its fix.
		match XmlNsCore.Reader.next(opened) {
			Event(Start(_), after_start) =>
				match after_start.element() {
					Element(root, rest) =>
						match rest.next() {
							Done => Ok({ declaration, root })
							Failed(error) => Err(error)
							_ => Err(InvalidXml(Diagnostic.{ problem: UnexpectedEventAfterRoot, location: LineColumn({ line: 1, column: 1 }), path: [] }))
						}

					Failed(error) => Err(error)
					NotAfterStart => Err(InvalidXml(Diagnostic.{ problem: MissingRootElement, location: LineColumn({ line: 1, column: 1 }), path: [] }))
				}

			Failed(error) => Err(error)
			_ => Err(InvalidXml(Diagnostic.{ problem: MissingRootElement, location: LineColumn({ line: 1, column: 1 }), path: [] }))
		}
	}

	## Parse one complete namespaced document, with no limits. Use
	## [XmlNsCore.parse] for untrusted input.
	##
	## ```roc
	## expect {
	##     doc = Xml.Namespaced.parse_str("<a xmlns='urn:a' xmlns:b='urn:b'><b:c/></a>", {})?
	##     doc.root.children_named(Uri("urn:b"), "c").len() == 1
	## }
	## ```
	parse_str : Str -> Try(XmlNsCore, [InvalidXml(XmlCore.Error), InvalidNamespace(NamespaceProblem)])
	parse_str = |input| {
		size = input.count_utf8_bytes()
		match XmlNsCore.parse(input, { max_depth: size, max_elements: size, max_attributes: size }) {
			Ok(doc) => Ok(doc)
			Err(InvalidXml(error)) => Err(InvalidXml(error))
			Err(InvalidNamespace(problem)) => Err(InvalidNamespace(problem))

		}
	}

	## Attribute order when writing a namespace-resolved element.
	AttributeOrder : [AsGiven, SortedBy((Name, Name -> [Before, Same, After]))]

	## How [Xml.Namespaced.encode] writes a document.
	##
	## - `declaration`: `Plain` writes `<?xml version="1.0" encoding="UTF-8"?>`
	##   and a line feed, `Standalone` also declares `standalone="yes"`, and
	##   `Omitted` writes no declaration.
	## - `prefixes`: `AsRead` writes each element's own `bindings` and each
	##   name's own prefix. `Table(entries)` writes each name with its
	##   namespace's prefix from the table, ignoring the tree's prefixes and
	##   bindings, and declares on the root, in table order, every namespace
	##   the document uses. An empty prefix makes a namespace the default for
	##   elements, declared with `xmlns="u"` on the first element that needs it
	##   (the root, when it is in that namespace), and `xmlns=""` or `xmlns="u"`
	##   is written wherever the default must change. The `xml` namespace is
	##   always written with `xml`.
	## - `attribute_order`: `AsGiven` keeps each element's attributes in order,
	##   and `SortedBy(compare)` sorts them.
	WriteProps := {
		declaration : [Plain, Standalone, Omitted] ?? Plain,
		prefixes : [AsRead, Table(List({ prefix : Str, namespace : Str }))] ?? AsRead,
		attribute_order : AttributeOrder ?? AsGiven,
	}

	## Why a tree cannot be written as namespace-well-formed XML 1.0.
	##
	## - `InvalidName(name)`: a prefix or local name that is not an NCName, or
	##   a binding of a reserved prefix, a table that gives one prefix two
	##   namespaces, or `Prefix(p)` bound to `NoNamespace`.
	## - `InvalidChar(code)`: a character XML 1.0 does not allow.
	## - `UnboundNamespace(namespace)`: a name whose prefix is not bound to its
	##   namespace where it is used, or a namespace missing from the table.
	##   `""` stands for no namespace, when a default namespace is in scope.
	## - `DuplicateAttribute(name)`: two attributes with the same namespace
	##   and local name.
	EncodeProblem : [InvalidName(Str), InvalidChar(U32), UnboundNamespace(Str), DuplicateAttribute(Str)]

	## Encode a document as XML 1.0 UTF-8 bytes. The output is a function of the
	## tree and `props` alone, and [Xml.Namespaced.parse_str] reads it back as the
	## same tree, up to prefixes and bindings with `Table`.
	##
	## Text escapes `&` and `<`, `>` after `]]`, and a carriage return as
	## `&#xD;`. Attribute values are double-quoted and also escape `"`, tab
	## and line feed, so they survive attribute value normalisation. A
	## failure names the problem and the path of written element names from
	## the root to the element it is in.
	##
	## ```roc
	## expect {
	##     doc = Xml.Namespaced.parse_str("<p:a xmlns:p='urn:p' k='1 &amp; 2'>x &lt; y</p:a>", {})?
	##     doc.encode({ declaration: Omitted }).map_ok(|bytes| Str.from_utf8(bytes) ?? crash "XML encoding produced invalid UTF-8") == Ok("<p:a xmlns:p=\"urn:p\" k=\"1 &amp; 2\">x &lt; y</p:a>")
	## }
	##
	## expect {
	##     doc = Xml.Namespaced.parse_str("<a xmlns='urn:w'><b/></a>", {})?
	##     doc.encode({ declaration: Standalone, prefixes: Table([{ prefix: "w", namespace: "urn:w" }]) }).map_ok(|bytes| Str.from_utf8(bytes) ?? crash "XML encoding produced invalid UTF-8") == Ok("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n<w:a xmlns:w=\"urn:w\"><w:b/></w:a>")
	## }
	## ```
	encode : XmlNsCore, WriteProps -> Try(List(U8), EncodeError)
	encode = |doc, props| {
		start =
			match props.declaration {
				Plain => "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n".to_utf8()
				Standalone => "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n".to_utf8()
				Omitted => []
			}
		order = props.attribute_order
		written =
			match props.prefixes {
				AsRead => render_as_read(start, doc.root, order)
				Table(entries) => render_with_table(start, doc.root, order, entries)
			}
		written
	}

	## The namespace the `xml` prefix is always bound to.
	xml_namespace : Str
	xml_namespace = "http://www.w3.org/XML/1998/namespace"

	## The namespace of `xmlns` declarations, which no prefix may be bound to.
	xmlns_namespace : Str
	xmlns_namespace = "http://www.w3.org/2000/xmlns/"
	# Internal stable namespace context over already XML-validated start tags
	# and their authored spans. A later declaration requests the complete fold.
	StableSourceScope := { bound : SourceBound }.{
		begin : Str, List(XmlCore.Attribute), List(XmlCore.SourceSpan) -> Try({ scope : StableSourceScope, name : XmlNsCore.Name, attributes : List(XmlNsCore.SourceAttribute) }, [Fallback])
		begin = |written, attributes, spans| {
			resolved = resolve_source_start({ entries: [], active: Box.box(Dict.empty()), default_index: none }, written, attributes, spans).map_err(|_| Fallback)?
			Ok({ scope: StableSourceScope.{ bound: resolved.bound }, name: resolved.name, attributes: resolved.attributes })
		}
		resolve_tag : StableSourceScope, Str, List(XmlCore.Attribute), List(XmlCore.SourceSpan) -> Try({ name : XmlNsCore.Name, attributes : List(XmlNsCore.SourceAttribute) }, [Fallback])
		resolve_tag = |scope, written, attributes, spans| {
			if has_declaration(attributes) {
				return Err(Fallback)
			}
			resolve_source_names(scope.bound, written, attributes, spans).map_err(|_| Fallback)
		}
		read_tag : StableSourceScope, Str, List(U8), U64, U64, U64 -> Try({ name : XmlNsCore.Name, attributes : List(XmlNsCore.SourceAttribute), empty : Bool, pos : U64, name_end : U64 }, [Fallback])
		read_tag = |scope, source, bytes, start, maximum, prefix| {
			match XmlCore.SourceLex.read_head(source, bytes, start)? {
				Complete(tag) => {
					resolved_element = source_element_name(scope.bound, tag.name).map_err(|_| Fallback)?
					Ok({ name: resolved_element, attributes: [], empty: tag.empty, pos: tag.pos, name_end: start + 1 + tag.name.count_utf8_bytes() })
				}
				Attributes(written) => stable_read_attributes(scope.bound, source, bytes, start, written, maximum, prefix)
			}
		}
	}

}

## The bindings in scope. `entries` holds every binding of the open
## elements in document order, `frames` where each open element's own
## bindings start, and `active` the index of the innermost binding of each
## prefix ("" for the default namespace). Each entry remembers the binding
## it shadows, so leaving an element restores the outer ones.
render_document : XmlNsCore, XmlNsCore.WriteProps -> Try(Str, EncodeError)
render_document = |doc, props| XmlNsCore.encode(doc, props).map_ok(|bytes| Str.from_utf8(bytes) ?? crash "Xml: validated encoding must produce UTF-8")

Scope : {
	entries : List({ prefix : Str, namespace : XmlNsCore.Namespace, previous : U64 }),
	active : Dict(Str, U64),
	frames : List(U64),
	names : List(XmlNsCore.Name),
}

Resolved : {
	scope : Scope,
	name : XmlNsCore.Name,
	bindings : List(XmlNsCore.Binding),
	attributes : List(XmlNsCore.Attribute),
}

empty_scope : Scope
empty_scope = { entries: [], active: Dict.empty(), frames: [], names: [] }

# No shadowed binding.
none : U64
none = 18_446_744_073_709_551_615

# Namespace failures retain complete identities without borrowing source buffers.
own_problem : XmlNsCore.Problem -> XmlNsCore.Problem
own_problem = |problem| match problem {
	UndeclaredPrefix(value) => UndeclaredPrefix(DiagnosticOwnership.own_text(value))
	ReservedPrefix(value) => ReservedPrefix(DiagnosticOwnership.own_text(value))
	ReservedNamespace(value) => ReservedNamespace(DiagnosticOwnership.own_text(value))
	EmptyNamespace(value) => EmptyNamespace(DiagnosticOwnership.own_text(value))
	NotAQName(value) => NotAQName(DiagnosticOwnership.own_text(value))
	DuplicateAttribute(name) => DuplicateAttribute({
		namespace: match name.namespace {
			Uri(value) => Uri(DiagnosticOwnership.own_text(value))
			NoNamespace => NoNamespace
		},
		local: DiagnosticOwnership.own_text(name.local),
		prefix: match name.prefix {
			Prefix(value) => Prefix(DiagnosticOwnership.own_text(value))
			Unprefixed => Unprefixed
		},
	})
}

widen : XmlCore.ReadError -> XmlNsCore.ReadError
widen = |error| {
	match error {
		InvalidXml(problem) => InvalidXml(problem)
	}
}

# Declares the element's bindings, then resolves its name and attributes.
resolve_start : Scope, Str, List(XmlCore.Attribute) -> Try(Resolved, XmlNsCore.Problem)
resolve_start = |scope, name, attributes| {
	var $entries = scope.entries
	var $active = scope.active
	frames = scope.frames.append($entries.len())
	var $bindings = []
	var $attribute_index = 0
	while $attribute_index < attributes.len() {
		attribute = attributes.get($attribute_index) ?? { name: "", value: "" }
		$attribute_index = $attribute_index + 1
		binding = namespace_declaration(attribute)?
		match binding {
			Ok(declared) => {
				key = match declared.prefix {
					Prefix(prefix) => prefix
					Default => ""
				}
				previous = $active.get(key) ?? none
				$active = $active.insert(key, $entries.len())
				$entries = $entries.append({ prefix: key, namespace: declared.namespace, previous })
				$bindings = $bindings.append(declared)
			}

			Err(NotADeclaration) => {}
		}
	}
	resolved = resolve_names($entries, $active, lookup_default($entries, $active), name, attributes, False).map_err(problem_of_names)?
	names = scope.names.append(resolved.name)
	Ok({ scope: { entries: $entries, active: $active, frames, names }, name: resolved.name, bindings: $bindings, attributes: resolved.attributes })
}

# Resolves an element's name and its attributes other than declarations,
# with the bindings in scope. The bindings are separate arguments that are
# only read, so a lookup touches no reference counts.
# With `stop`, a declaration among the attributes fails with `Declares`
# instead of being skipped, for a caller whose bindings cannot change.
resolve_names : List(Entry), Dict(Str, U64), XmlNsCore.Namespace, Str, List(XmlCore.Attribute), Bool -> Try({ name : XmlNsCore.Name, attributes : List(XmlNsCore.Attribute) }, [Declares, Invalid(XmlNsCore.Problem)])
resolve_names = |entries, active, default_namespace, name, attributes, stop| {
	# A declaration can bind the element's own prefix, so look for one first.
	if stop and has_declaration(attributes) {
		return Err(Declares)
	}
	resolved_name = resolve_element_name(entries, active, default_namespace, name).map_err(|problem| Invalid(problem))?
	resolve_attributes(entries, active, resolved_name, attributes, stop)
}

resolve_element_name : List(Entry), Dict(Str, U64), XmlNsCore.Namespace, Str -> Try(XmlNsCore.Name, XmlNsCore.Problem)
resolve_element_name = |entries, active, default_namespace, name| {
	element_name = split_qname(name)?
	resolve_checked_element_name(entries, active, default_namespace, element_name)
}

resolve_checked_element_name : List(Entry), Dict(Str, U64), XmlNsCore.Namespace, { prefix : Str, local : Str } -> Try(XmlNsCore.Name, XmlNsCore.Problem)
resolve_checked_element_name = |entries, active, default_namespace, element_name| {
	if element_name.prefix == "xmlns" {
		return Err(ReservedPrefix("xmlns"))
	}
	resolve(element_name, entries, active, default_namespace)
}

# In the declaration-free pass the caller has already ruled out declarations.
resolve_attributes : List(Entry), Dict(Str, U64), XmlNsCore.Name, List(XmlCore.Attribute), Bool -> Try({ name : XmlNsCore.Name, attributes : List(XmlNsCore.Attribute) }, [Declares, Invalid(XmlNsCore.Problem)])
resolve_attributes = |entries, active, resolved_name, attributes, stop| {
	if attributes.is_empty() {
		return Ok({ name: resolved_name, attributes: [] })
	}
	var $resolved = List.with_capacity(attributes.len())
	var $prefixed = 0
	var $attribute_index = 0
	while $attribute_index < attributes.len() {
		attribute = attributes.get($attribute_index) ?? { name: "", value: "" }
		$attribute_index = $attribute_index + 1
		# With `stop` there are none to skip.
		if stop or !is_declaration(attribute.name) {
			attribute_name = split_qname(attribute.name).map_err(|problem| Invalid(problem))?
			if attribute_name.prefix != "" {
				$prefixed = $prefixed + 1
			}
			$resolved = $resolved.append({ name: resolve(attribute_name, entries, active, NoNamespace).map_err(|problem| Invalid(problem))?, value: attribute.value })
		}
	}
	if $prefixed > 1 {
		check_unique($resolved).map_err(|problem| Invalid(problem))?
	}
	Ok({ name: resolved_name, attributes: $resolved })
}

HeadProjector(head) : XmlNsCore.Name, List(XmlNsCore.Binding), List(XmlNsCore.Attribute) -> head

FastHead(head, prepared) : prepared, List(Entry), Dict(Str, U64), XmlNsCore.Namespace, Str, List(XmlCore.Attribute), HeadProjector(head) -> Try(head, [Declares, Invalid(XmlNsCore.Problem)])

project_expanded_head : FastHead(head, {})
project_expanded_head = |{}, entries, active, default_namespace, name, attributes, project| {
	expanded = resolve_names(entries, active, default_namespace, name, attributes, True)?
	Ok(project(expanded.name, [], expanded.attributes))
}

PreparedHead(head, prepared) : prepared, [Unprefixed, Prefix(Str)], Str, List(XmlCore.Attribute) -> Try(head, [UseExpanded])

project_prepared_head : prepared, List(Entry), Dict(Str, U64), XmlNsCore.Namespace, Str, List(XmlCore.Attribute), HeadProjector(head), PreparedHead(head, prepared) -> Try(head, [Declares, Invalid(XmlNsCore.Problem)])
project_prepared_head = |prepared, entries, active, default_namespace, name, attributes, project, prepared_head| {
	if has_declaration(attributes) {
		return Err(Declares)
	}
	qname = split_qname(name).map_err(|problem| Invalid(problem))?
	if qname.prefix == "" and attributes.all(|attribute| !attribute.name.contains(":")) {
		match prepared_head(prepared, Unprefixed, qname.local, attributes) {
			Ok(head) => return Ok(head)
			Err(UseExpanded) => {}
		}
	}
	resolved = resolve_checked_element_name(entries, active, default_namespace, qname).map_err(|problem| Invalid(problem))?
	expanded = resolve_attributes(entries, active, resolved, attributes, True)?
	Ok(project(expanded.name, [], expanded.attributes))
}

PreparedScope(prepared) : { default : prepared, prefix : Str, written_prefix : Str, opening : prepared }

project_prepared_prefix_head : PreparedScope(prepared), List(Entry), Dict(Str, U64), XmlNsCore.Namespace, Str, List(XmlCore.Attribute), HeadProjector(head), PreparedHead(head, prepared) -> Try(head, [Declares, Invalid(XmlNsCore.Problem)])
project_prepared_prefix_head = |prepared, entries, active, default_namespace, name, attributes, project, prepared_head| {
	if has_declaration(attributes) {
		return Err(Declares)
	}
	qname = if name.starts_with(prepared.written_prefix) {
		local = name.drop_first_bytes(prepared.written_prefix.count_utf8_bytes()) ? |_| Invalid(NotAQName(name))
		if !valid_qualified_local(local) {
			return Err(Invalid(NotAQName(name)))
		}
		if attributes.all(|attribute| !attribute.name.contains(":")) {
			match prepared_head(prepared.opening, Prefix(prepared.prefix), local, attributes) {
				Ok(head) => return Ok(head)
				Err(UseExpanded) => {}
			}
		}
		{ prefix: prepared.prefix, local }
	} else {
		parsed = split_qname(name).map_err(|problem| Invalid(problem))?
		if parsed.prefix == "" and attributes.all(|attribute| !attribute.name.contains(":")) {
			match prepared_head(prepared.default, Unprefixed, parsed.local, attributes) {
				Ok(head) => return Ok(head)
				Err(UseExpanded) => {}
			}
		}
		parsed
	}
	resolved = resolve_checked_element_name(entries, active, default_namespace, qname).map_err(|problem| Invalid(problem))?
	expanded = resolve_attributes(entries, active, resolved, attributes, True)?
	Ok(project(expanded.name, [], expanded.attributes))
}

# The problem of a resolution that cannot stop at a declaration.
problem_of_names : [Declares, Invalid(XmlNsCore.Problem)] -> XmlNsCore.Problem
problem_of_names = |error| {
	match error {
		Invalid(problem) => problem
		Declares => crash "resolve_names stopped at a declaration it was told to skip"
	}
}

Entry : { prefix : Str, namespace : XmlNsCore.Namespace, previous : U64 }

has_declaration : List(XmlCore.Attribute) -> Bool
has_declaration = |attributes| {
	var $index = 0.U64
	while $index < attributes.len() {
		written = match attributes.get($index) {
			Ok({ name, .. }) => name
			_ => ""
		}
		if is_declaration(written) {
			return True
		}
		$index = $index + 1
	}
	False
}

# Drops the bindings from `mark` on, restoring the ones they shadowed.
unbind : List(Entry), Dict(Str, U64), U64 -> { entries : List(Entry), active : Dict(Str, U64) }
unbind = |entries, active, mark| {
	var $entries = entries
	var $active = active
	while $entries.len() > mark {
		match $entries.last() {
			Ok(entry) => {
				$active = if (entry.previous == none) $active.remove(entry.prefix) else $active.insert(entry.prefix, entry.previous)
			}

			Err(_) => {}
		}
		$entries = $entries.drop_last(1)
	}
	{ entries: $entries, active: $active }
}

# Leaves the innermost element: its bindings go out of scope, and the ones
# they shadowed are restored.
pop_scope : Scope -> Scope
pop_scope = |scope| {
	first = scope.frames.last() ?? 0
	frames = scope.frames.drop_last(1)
	names = scope.names.drop_last(1)
	var $entries = scope.entries
	var $active = scope.active
	while $entries.len() > first {
		match $entries.last() {
			Ok(entry) => {
				$active = if (entry.previous == none) $active.remove(entry.prefix) else $active.insert(entry.prefix, entry.previous)
			}

			Err(_) => {}
		}
		$entries = $entries.drop_last(1)
	}
	{ entries: $entries, active: $active, frames, names }
}

is_declaration : Str -> Bool
is_declaration = |name| name.starts_with("xmlns") and (name.count_utf8_bytes() == 5 or name.to_utf8().get(5) == Ok(':'))

# The binding an attribute declares, with the rules for reserved prefixes
# and namespaces (https://www.w3.org/TR/xml-names/#xmlReserved).
namespace_declaration : XmlCore.Attribute -> Try(Try(XmlNsCore.Binding, [NotADeclaration]), XmlNsCore.Problem)
namespace_declaration = |attribute| {
	value = attribute.value
	if attribute.name == "xmlns" {
		if value == XmlNsCore.xml_namespace or value == XmlNsCore.xmlns_namespace {
			return Err(ReservedNamespace(value))
		}
		return Ok(Ok({ prefix: Default, namespace: if (value == "") NoNamespace else Uri(value) }))
	}
	if !attribute.name.starts_with("xmlns:") {
		return Ok(Err(NotADeclaration))
	}
	qname = split_qname(attribute.name)?
	prefix = qname.local
	if prefix == "xmlns" {
		Err(ReservedPrefix("xmlns"))
	} else if prefix == "xml" {
		if (value == XmlNsCore.xml_namespace) Ok(Ok({ prefix: Prefix(prefix), namespace: Uri(value) })) else Err(ReservedPrefix("xml"))
	} else if value == XmlNsCore.xml_namespace or value == XmlNsCore.xmlns_namespace {
		Err(ReservedNamespace(value))
	} else if value == "" {
		Err(EmptyNamespace(prefix))
	} else {
		Ok(Ok({ prefix: Prefix(prefix), namespace: Uri(value) }))
	}
}

# A name split at its colon; `prefix` is "" for an unprefixed name. A QName
# has at most one colon, and both parts are NCNames
# (https://www.w3.org/TR/xml-names/#ns-qualnames). The input is already an
# XML Name, so each part only needs a check of its first character.
split_qname : Str -> Try({ prefix : Str, local : Str }, [NotAQName(Str)])
split_qname = |name| {
	# Keep the allocation-free path for the more common unprefixed name.
	if !name.contains(":") {
		return Ok({ prefix: "", local: name })
	}
	{ before: prefix, after: local } = name.split_first(":") ? |_| NotAQName(name)
	if prefix.is_empty() {
		return Err(NotAQName(name))
	}
	check_qname_local(name, prefix, local)
}

check_qname_local : Str, Str, Str -> Try({ prefix : Str, local : Str }, [NotAQName(Str)])
check_qname_local = |name, prefix, local| {
	if (valid_qualified_local(local)) Ok({ prefix, local }) else Err(NotAQName(name))
}

valid_qualified_local : Str -> Bool
valid_qualified_local = |local| {
	if local.is_empty() or local.contains(":") {
		return False
	}
	first = match local.iter_utf8().next() {
		One({ item, .. }) => item
		_ => return False
	}
	if (first < 0x80) ascii_ncname_start(first) else starts_ncname(local.to_utf8(), 0)
}

ascii_ncname_start : U8 -> Bool
ascii_ncname_start = |byte| !(byte >= '0' and byte <= '9') and byte != '-' and byte != '.'

# Whether the name character at `pos` may start an NCName: anything but a
# digit, '-', '.', U+00B7, a combining mark U+0300-U+036F, or U+203F-U+2040.
starts_ncname : List(U8), U64 -> Bool
starts_ncname = |bytes, pos| {
	byte = bytes.get(pos) ?? 0
	if byte < 0x80 {
		ascii_ncname_start(byte)
	} else {
		second = bytes.get(pos + 1) ?? 0
		third = bytes.get(pos + 2) ?? 0
		middle_dot = byte == 0xC2 and second == 0xB7
		combining = (byte == 0xCC) or (byte == 0xCD and second < 0xB0)
		tie = byte == 0xE2 and second == 0x80 and third == 0xBF or (byte == 0xE2 and second == 0x81 and third == 0x80)
		!middle_dot and !combining and !tie
	}
}

lookup_default : List(Entry), Dict(Str, U64) -> XmlNsCore.Namespace
lookup_default = |entries, active|
	match active.get("") {
		Ok(index) => entries.get(index).map_ok(|entry| entry.namespace) ?? NoNamespace
		Err(_) => NoNamespace
	}

resolve : { prefix : Str, local : Str }, List(Entry), Dict(Str, U64), XmlNsCore.Namespace -> Try(XmlNsCore.Name, XmlNsCore.Problem)
resolve = |qname, entries, active, default_namespace| {
	if qname.prefix == "" {
		return Ok({ namespace: default_namespace, local: qname.local, prefix: Unprefixed })
	}

	match active.get(qname.prefix) {
		Ok(index) =>
			match entries.get(index) {
				Ok(entry) => Ok({ namespace: entry.namespace, local: qname.local, prefix: Prefix(qname.prefix) })
				Err(_) => Err(UndeclaredPrefix(qname.prefix))
			}

		Err(_) =>
			if qname.prefix == "xml" {
				Ok({ namespace: Uri(XmlNsCore.xml_namespace), local: qname.local, prefix: Prefix("xml") })
			} else {
				Err(UndeclaredPrefix(qname.prefix))
			}
	}
}

# No two attributes may share a namespace and local name
# (https://www.w3.org/TR/xml-names/#uniqAttrs). Few attributes are compared
# pairwise; many are checked with a set, so the check stays linear.
check_unique : List(XmlNsCore.Attribute) -> Try({}, XmlNsCore.Problem)
check_unique = |attributes| {
	if attributes.len() <= 16 {
		var $index = 0
		while $index < attributes.len() {
			match attributes.get($index) {
				Ok(first) => {
					var $other = $index + 1
					while $other < attributes.len() {
						match attributes.get($other) {
							Ok(second) =>
								if first.name.local == second.name.local and first.name.namespace == second.name.namespace {
									return Err(DuplicateAttribute(second.name))
								}

							Err(_) => {}
						}
						$other = $other + 1
					}
				}

				Err(_) => {}
			}
			$index = $index + 1
		}
		Ok({})
	} else {
		var $seen = Set.empty()
		for attribute in attributes {
			# U+0000 is not an XML character, so it cannot occur in either part.
			key = match attribute.name.namespace {
				Uri(uri) => "${uri}\u(0)${attribute.name.local}"
				NoNamespace => "\u(0)${attribute.name.local}"
			}
			if $seen.contains(key) {
				return Err(DuplicateAttribute(attribute.name))
			}
			$seen = $seen.insert(key)
		}
		Ok({})
	}
}

ElementHead : { name : XmlNsCore.Name, bindings : List(XmlNsCore.Binding), attributes : List(XmlNsCore.Attribute) }

ProjectedElement(head, node) : { head : XmlNsCore.Name, List(XmlNsCore.Binding), List(XmlNsCore.Attribute) -> head, text : Str -> node, branch : head, List(node) -> node, leaf : head, node -> node }

# Builds the element whose start was the reader's most recent event with
# the same element builder as XmlCore.Reader.element_with, with the bindings
# as the context. Bindings are declared and
# restored only at elements that declare some. A stable subtree resolves its
# default namespace once, and only prefixed names need dictionary lookups.
build_element : XmlNsCore.Reader, ElementHead, ProjectedElement(head, node), (XmlNsCore.Namespace -> prepared), FastHead(head, prepared) -> [Element(node, XmlNsCore.Reader), Failed(XmlNsCore.ReadError), NotAfterStart]
build_element = |reader, start, projection, prepare, fast_head| {
	{ head: project, text, branch, leaf } = projection
	scope = reader.scope
	outer_frames = scope.frames.drop_last(1)
	outer_names = scope.names.drop_last(1)
	mark = scope.frames.last() ?? 0
	entries = scope.entries
	active = scope.active
	# Most subtrees declare nothing: an OOXML part declares every namespace
	# on its root. They are built with the bindings in force when the subtree
	# started and no context at all, which carrying the bindings through every
	# start and end would cost a fifth of the parse. The first declaration
	# stops that build, and the subtree is built again with the bindings as
	# the context, so a document pays at most one extra partial pass.
	default_namespace = if (start.name.prefix == Unprefixed) start.name.namespace else lookup_default(entries, active)
	prepared = prepare(default_namespace)
	fast = XmlCore.build_element_with_leaf(
		reader.inner,
		{
			context: {},
			first: project(start.name, start.bindings, start.attributes),
			start: |{}, name, attributes| {
				open = fast_head(prepared, entries, active, default_namespace, name, attributes, project)?
				Ok({ context: {}, open })
			},
			text,
			end: |{}, open, children| { context: {}, node: branch(open, children) },
			leaf: |{}, open, child| { context: {}, node: leaf(open, child) },
		},
	)
	match fast {
		Element(node, _, rest) => {
			# The element's own declarations go out of scope after it.
			bound = if (entries.len() > mark) unbind(entries, active, mark) else { entries, active }
			Element(node, { inner: rest, scope: { entries: bound.entries, active: bound.active, frames: outer_frames, names: outer_names }, last_start: NotStarted })
		}

		Rejected(Declares, _) => build_scoped(reader, start, projection)
		Rejected(Invalid(problem), at) => Failed(InvalidNamespace(Diagnostic.{ problem: own_problem(problem), location: at, path: [] }))
		Failed(error) => Failed(widen(error))
		NotAfterStart => NotAfterStart
	}
}

# `build_element` for a subtree that declares namespaces: the bindings in
# scope are the context, declared and restored as elements start and end.
build_scoped : XmlNsCore.Reader, ElementHead, ProjectedElement(head, node) -> [Element(node, XmlNsCore.Reader), Failed(XmlNsCore.ReadError), NotAfterStart]
build_scoped = |reader, start, projection| {
	{ head: project, text, branch, leaf } = projection
	scope = reader.scope
	outer_frames = scope.frames.drop_last(1)
	outer_names = scope.names.drop_last(1)
	mark = scope.frames.last() ?? 0
	built = XmlCore.build_element_with_leaf(
		reader.inner,
		{
			context: { entries: scope.entries, active: scope.active },
			first: { head: project(start.name, start.bindings, start.attributes), mark },
			start: |bound, name, attributes| {
				at_mark = bound.entries.len()
				if has_declaration(attributes) {
					declared = resolve_start({ entries: bound.entries, active: bound.active, frames: [], names: [] }, name, attributes)?
					Ok({ context: { entries: declared.scope.entries, active: declared.scope.active }, open: { head: project(declared.name, declared.bindings, declared.attributes), mark: at_mark } })
				} else {
					names = resolve_names(bound.entries, bound.active, lookup_default(bound.entries, bound.active), name, attributes, False).map_err(problem_of_names)?
					Ok({ context: bound, open: { head: project(names.name, [], names.attributes), mark: at_mark } })
				}
			},
			text,
			end: |bound, open, children| {
				node = branch(open.head, children)
				context = if (bound.entries.len() > open.mark) unbind(bound.entries, bound.active, open.mark) else bound
				{ context, node }
			},
			leaf: |bound, open, child| {
				node = leaf(open.head, child)
				context = if (bound.entries.len() > open.mark) unbind(bound.entries, bound.active, open.mark) else bound
				{ context, node }
			},
		},
	)
	match built {
		Element(node, bound, rest) => Element(node, { inner: rest, scope: { entries: bound.entries, active: bound.active, frames: outer_frames, names: outer_names }, last_start: NotStarted })
		Failed(error) => Failed(widen(error))
		Rejected(problem, at) => Failed(InvalidNamespace(Diagnostic.{ problem: own_problem(problem), location: at, path: [] }))
		NotAfterStart => NotAfterStart
	}
}

# Writing

EncodeError : [Unrenderable(Diagnostic(XmlNsCore.EncodeProblem))]

# Bindings in scope while writing: as `Scope`, without names and frames.
Bound : {
	entries : List({ prefix : Str, namespace : XmlNsCore.Namespace, previous : U64 }),
	active : Dict(Str, U64),
}

Work : [Enter(XmlNsCore.Node), Leave({ written : Str, mark : U64 })]

own_encode_problem : XmlNsCore.EncodeProblem -> XmlNsCore.EncodeProblem
own_encode_problem = |problem| match problem {
	InvalidName(value) => InvalidName(DiagnosticOwnership.own_text(value))
	UnboundNamespace(value) => UnboundNamespace(DiagnosticOwnership.own_text(value))
	DuplicateAttribute(value) => DuplicateAttribute(DiagnosticOwnership.own_text(value))
	InvalidChar(value) => InvalidChar(value)
}

unrenderable : XmlNsCore.EncodeProblem, List(Str) -> Try(_, EncodeError)
unrenderable = |problem, path| Err(Unrenderable(Diagnostic.{ problem: own_encode_problem(problem), location: Unavailable(GeneratedValue), path: DiagnosticOwnership.own_path((path).map(|part| Key(part))) }))

bind : Bound, Str, XmlNsCore.Namespace -> Bound
bind = |bound, key, namespace| {
	previous = bound.active.get(key) ?? none
	index = bound.entries.len()
	{ entries: bound.entries.append({ prefix: key, namespace, previous }), active: bound.active.insert(key, index) }
}

unbind_to : Bound, U64 -> Bound
unbind_to = |bound, len| {
	var $entries = bound.entries
	var $active = bound.active
	while $entries.len() > len {
		match $entries.last() {
			Ok(entry) => {
				$active = if (entry.previous == none) $active.remove(entry.prefix) else $active.insert(entry.prefix, entry.previous)
			}

			Err(_) => {}
		}
		$entries = $entries.drop_last(1)
	}
	{ entries: $entries, active: $active }
}

# The namespace bound to a prefix ("" for the default) where it is used.
bound_namespace : Bound, Str -> XmlNsCore.Namespace
bound_namespace = |bound, key| {
	match bound.active.get(key) {
		Ok(index) => bound.entries.get(index).map_ok(|entry| entry.namespace) ?? NoNamespace
		Err(_) => if (key == "xml") Uri(XmlNsCore.xml_namespace) else NoNamespace
	}
}

namespace_str : XmlNsCore.Namespace -> Str
namespace_str = |namespace| {
	match namespace {
		Uri(uri) => uri
		NoNamespace => ""
	}
}

ordered : List(XmlNsCore.Attribute), XmlNsCore.AttributeOrder -> List(XmlNsCore.Attribute)
ordered = |attributes, order| {
	match order {
		AsGiven => attributes
		SortedBy(compare) => attributes.sort_with(|a, b| compare(a.name, b.name))
	}
}

# Each element's own prefixes and bindings, checked against the scope.
render_as_read : List(U8), XmlNsCore.Node, XmlNsCore.AttributeOrder -> Try(List(U8), EncodeError)
render_as_read = |start, root, order| {
	var $out = start
	var $bound = { entries: [], active: Dict.empty() }
	var $path = []
	var $work = [Enter(root)]
	while !$work.is_empty() {
		item = $work.last() ?? Leave({ written: "", mark: 0 })
		$work = $work.drop_last(1)
		match item {
			Leave(leaving) => {
				$out = $out.append('<').append('/').concat(leaving.written.to_utf8()).append('>')
				$bound = unbind_to($bound, leaving.mark)
				$path = $path.drop_last(1)
			}

			Enter(Text(text)) => {
				$out = escape_text($out, text).map_err(|problem| Unrenderable(Diagnostic.{ problem: own_encode_problem(problem), location: Unavailable(GeneratedValue), path: DiagnosticOwnership.own_path(($path).map(|part| Key(part))) }))?
			}

			Enter(Element(element)) => {
				written = written_name(element.name.prefix, element.name.local)
				$path = $path.append(written)
				check_name(element.name.prefix, element.name.local, $path)?
				mark = $bound.entries.len()
				$out = $out.append('<').concat(written.to_utf8())
				for binding in element.bindings {
					declared = check_binding(binding, $path)?
					$bound = bind($bound, declared.key, binding.namespace)
					$out = write_attribute($out, declared.attribute, namespace_str(binding.namespace)).map_err(|problem| Unrenderable(Diagnostic.{ problem: own_encode_problem(problem), location: Unavailable(GeneratedValue), path: DiagnosticOwnership.own_path(($path).map(|part| Key(part))) }))?
				}
				key = match element.name.prefix {
					Prefix(prefix) => prefix
					Unprefixed => ""
				}
				if bound_namespace($bound, key) != element.name.namespace {
					return unrenderable(UnboundNamespace(namespace_str(element.name.namespace)), $path)
				}
				attributes = ordered(element.attributes, order)
				if attributes.len() > 1 {
					check_unique(attributes).map_err(|_| Unrenderable(Diagnostic.{ problem: own_encode_problem(DuplicateAttribute(written_name_of(attributes))), location: Unavailable(GeneratedValue), path: DiagnosticOwnership.own_path(($path).map(|part| Key(part))) }))?
				}
				for attribute in attributes {
					check_name(attribute.name.prefix, attribute.name.local, $path)?
					in_scope =
						match attribute.name.prefix {
							Prefix(prefix) => bound_namespace($bound, prefix) == attribute.name.namespace and attribute.name.namespace != NoNamespace
							Unprefixed => attribute.name.namespace == NoNamespace
						}
					if !in_scope {
						return unrenderable(UnboundNamespace(namespace_str(attribute.name.namespace)), $path)
					}
					$out = write_attribute($out, written_name(attribute.name.prefix, attribute.name.local), attribute.value).map_err(|problem| Unrenderable(Diagnostic.{ problem: own_encode_problem(problem), location: Unavailable(GeneratedValue), path: DiagnosticOwnership.own_path(($path).map(|part| Key(part))) }))?
				}
				if element.children.is_empty() {
					$out = $out.append('/').append('>')
					$bound = unbind_to($bound, mark)
					$path = $path.drop_last(1)
				} else {
					$out = $out.append('>')
					$work = $work.append(Leave({ written, mark }))
					var $index = element.children.len()
					while $index > 0 {
						$index = $index - 1
						match element.children.get($index) {
							Ok(child) => {
								$work = $work.append(Enter(child))
							}

							Err(_) => {}
						}
					}
				}
			}
		}
	}
	Ok($out)
}

# Prefixes from a table, declared on the root. `$default` is the default
# namespace in effect, changed with `xmlns` where an unprefixed element needs
# another; `$defaults` remembers it for each open element.
render_with_table : List(U8), XmlNsCore.Node, XmlNsCore.AttributeOrder, List({ prefix : Str, namespace : Str }) -> Try(List(U8), EncodeError)
render_with_table = |start, root, order, entries| {
	root_path = match root {
		Element(element) => [written_name(element.name.prefix, element.name.local)]
		Text(_) => []
	}
	var $prefix_of = Dict.empty()
	var $namespace_of = Dict.empty()
	for entry in entries {
		attribute = if (entry.prefix == "") "xmlns" else "xmlns:${entry.prefix}"
		reserved = entry.prefix == "xmlns" or entry.namespace == XmlNsCore.xmlns_namespace or ((entry.prefix == "xml") != (entry.namespace == XmlNsCore.xml_namespace)) or entry.namespace == ""
		if reserved or (entry.prefix != "" and !is_ncname(entry.prefix)) {
			return unrenderable(InvalidName(attribute), root_path)
		}
		match $namespace_of.get(entry.prefix) {
			Ok(other) =>
				if other != entry.namespace {
					return unrenderable(InvalidName(attribute), root_path)
				}

			Err(_) => {
				$namespace_of = $namespace_of.insert(entry.prefix, entry.namespace)
			}
		}
		if !$prefix_of.contains(entry.namespace) {
			$prefix_of = $prefix_of.insert(entry.namespace, entry.prefix)
		}
	}
	used = used_namespaces(root)
	var $out = start
	# The default namespace is declared where an element first needs it, as
	# the root may be in no namespace.
	var $declarations = []
	for entry in entries {
		if used.contains(entry.namespace) and $prefix_of.get(entry.namespace) == Ok(entry.prefix) and entry.prefix != "xml" and entry.prefix != "" {
			$declarations = $declarations.append({ name: "xmlns:${entry.prefix}", value: entry.namespace })
		}
	}
	var $default = NoNamespace
	var $defaults = []
	var $path = []
	var $work = [Enter(root)]
	var $first = True
	while !$work.is_empty() {
		item = $work.last() ?? Leave({ written: "", mark: 0 })
		$work = $work.drop_last(1)
		match item {
			Leave(leaving) => {
				$out = $out.append('<').append('/').concat(leaving.written.to_utf8()).append('>')
				$default = $defaults.last() ?? NoNamespace
				$defaults = $defaults.drop_last(1)
				$path = $path.drop_last(1)
			}

			Enter(Text(text)) => {
				$out = escape_text($out, text).map_err(|problem| Unrenderable(Diagnostic.{ problem: own_encode_problem(problem), location: Unavailable(GeneratedValue), path: DiagnosticOwnership.own_path(($path).map(|part| Key(part))) }))?
			}

			Enter(Element(element)) => {
				prefix = table_prefix($prefix_of, element.name.namespace, True)
				$path = $path.append(written_name(element.name.prefix, element.name.local))
				local_ok = is_ncname(element.name.local)
				if !local_ok {
					return unrenderable(InvalidName(element.name.local), $path)
				}
				written =
					match prefix {
						Ok("") => element.name.local
						Ok(p) => "${p}:${element.name.local}"
						Err(_) => return unrenderable(UnboundNamespace(namespace_str(element.name.namespace)), $path)
					}
				$out = $out.append('<').concat(written.to_utf8())
				outer_default = $default
				if prefix == Ok("") and $default != element.name.namespace {
					$out = write_attribute($out, "xmlns", namespace_str(element.name.namespace)).map_err(|problem| Unrenderable(Diagnostic.{ problem: own_encode_problem(problem), location: Unavailable(GeneratedValue), path: DiagnosticOwnership.own_path(($path).map(|part| Key(part))) }))?
					$default = element.name.namespace
				}
				if $first {
					for declared in $declarations {
						$out = write_attribute($out, declared.name, declared.value).map_err(|problem| Unrenderable(Diagnostic.{ problem: own_encode_problem(problem), location: Unavailable(GeneratedValue), path: DiagnosticOwnership.own_path(($path).map(|part| Key(part))) }))?
					}
					$first = False
				}
				attributes = ordered(element.attributes, order)
				if attributes.len() > 1 {
					check_unique(attributes).map_err(|_| Unrenderable(Diagnostic.{ problem: own_encode_problem(DuplicateAttribute(written_name_of(attributes))), location: Unavailable(GeneratedValue), path: DiagnosticOwnership.own_path(($path).map(|part| Key(part))) }))?
				}
				for attribute in attributes {
					if !is_ncname(attribute.name.local) {
						return unrenderable(InvalidName(attribute.name.local), $path)
					}
					attribute_name =
						match table_prefix($prefix_of, attribute.name.namespace, False) {
							Ok("") => attribute.name.local
							Ok(p) => "${p}:${attribute.name.local}"
							Err(_) => return unrenderable(UnboundNamespace(namespace_str(attribute.name.namespace)), $path)
						}
					$out = write_attribute($out, attribute_name, attribute.value).map_err(|problem| Unrenderable(Diagnostic.{ problem: own_encode_problem(problem), location: Unavailable(GeneratedValue), path: DiagnosticOwnership.own_path(($path).map(|part| Key(part))) }))?
				}
				if element.children.is_empty() {
					$out = $out.append('/').append('>')
					$default = outer_default
					$path = $path.drop_last(1)
				} else {
					$out = $out.append('>')
					$defaults = $defaults.append(outer_default)
					$work = $work.append(Leave({ written, mark: 0 }))
					var $index = element.children.len()
					while $index > 0 {
						$index = $index - 1
						match element.children.get($index) {
							Ok(child) => {
								$work = $work.append(Enter(child))
							}

							Err(_) => {}
						}
					}
				}
			}
		}
	}
	Ok($out)
}

# The prefix a namespace is written with: "" for an unprefixed element name
# (no namespace, or the table's default) or an attribute in no namespace.
table_prefix : Dict(Str, Str), XmlNsCore.Namespace, Bool -> Try(Str, [Unbound])
table_prefix = |prefix_of, namespace, is_element| {
	match namespace {
		NoNamespace => Ok("")
		Uri(uri) =>
			if uri == XmlNsCore.xml_namespace {
				Ok("xml")
			} else {
				match prefix_of.get(uri) {
					Ok("") => if (is_element) Ok("") else Err(Unbound)
					Ok(prefix) => Ok(prefix)
					Err(_) => Err(Unbound)
				}
			}
	}
}

# Every namespace an element or attribute name of the tree is in.
used_namespaces : XmlNsCore.Node -> Set(Str)
used_namespaces = |root| {
	var $used = Set.empty()
	var $pending = [root]
	while !$pending.is_empty() {
		match $pending.last() {
			Ok(Element(element)) => {
				$pending = $pending.drop_last(1)
				$used = match element.name.namespace {
					Uri(uri) => $used.insert(uri)
					NoNamespace => $used
				}
				for attribute in element.attributes {
					$used = match attribute.name.namespace {
						Uri(uri) => $used.insert(uri)
						NoNamespace => $used
					}
				}
				$pending = $pending.concat(element.children)
			}

			Ok(Text(_)) => {
				$pending = $pending.drop_last(1)
			}

			Err(_) => {
				$pending = []
			}
		}
	}
	$used
}

written_name : [Prefix(Str), Unprefixed], Str -> Str
written_name = |prefix, local| {
	match prefix {
		Prefix(p) => "${p}:${local}"
		Unprefixed => local
	}
}

# The written name of the second attribute that duplicates an earlier one.
written_name_of : List(XmlNsCore.Attribute) -> Str
written_name_of = |attributes| {
	match check_unique(attributes) {
		Err(DuplicateAttribute(duplicate)) => written_name(duplicate.prefix, duplicate.local)
		_ => ""
	}
}

check_name : [Prefix(Str), Unprefixed], Str, List(Str) -> Try({}, EncodeError)
check_name = |prefix, local, path| {
	match prefix {
		Prefix(p) if !is_ncname(p) => unrenderable(InvalidName(p), path)
		_ => if (is_ncname(local)) Ok({}) else unrenderable(InvalidName(local), path)
	}
}

# A binding's attribute name and scope key, with the reserved-prefix rules.
check_binding : XmlNsCore.Binding, List(Str) -> Try({ key : Str, attribute : Str }, EncodeError)
check_binding = |binding, path| {
	match binding.prefix {
		Default =>
			if binding.namespace == Uri(XmlNsCore.xml_namespace) or binding.namespace == Uri(XmlNsCore.xmlns_namespace) {
				unrenderable(InvalidName("xmlns"), path)
			} else {
				Ok({ key: "", attribute: "xmlns" })
			}

		Prefix(prefix) => {
			attribute = "xmlns:${prefix}"
			reserved = prefix == "xmlns" or binding.namespace == NoNamespace or binding.namespace == Uri(XmlNsCore.xmlns_namespace) or ((prefix == "xml") != (binding.namespace == Uri(XmlNsCore.xml_namespace)))
			if !is_ncname(prefix) or reserved {
				unrenderable(InvalidName(attribute), path)
			} else {
				Ok({ key: prefix, attribute })
			}
		}
	}
}

write_attribute : List(U8), Str, Str -> Try(List(U8), XmlNsCore.EncodeProblem)
write_attribute = |out, attribute_name, value| {
	escaped = escape_value(out.append(' ').concat(attribute_name.to_utf8()).append('=').append('"'), value)?
	Ok(escaped.append('"'))
}

# See https://www.w3.org/TR/xml/#syntax. Runs that need no escaping are
# copied whole.
escape_text : List(U8), Str -> Try(List(U8), XmlNsCore.EncodeProblem)
escape_text = |out, text| {
	bytes = text.to_utf8()
	var $out = out
	var $run = 0
	var $pos = 0
	while $pos < bytes.len() {
		byte = bytes.get($pos) ?? 0
		replacement =
			if byte == '&' {
				Ok("&amp;")
			} else if byte == '<' {
				Ok("&lt;")
			} else if byte == '>' and $pos >= 2 and bytes.get($pos - 1) == Ok(']') and bytes.get($pos - 2) == Ok(']') {
				Ok("&gt;")
			} else if byte == '\r' {
				Ok("&#xD;")
			} else {
				Err(Kept)
			}
		match replacement {
			Ok(escaped) => {
				$out = $out.concat(bytes.sublist({ start: $run, len: $pos - $run })).concat(escaped.to_utf8())
				$pos = $pos + 1
				$run = $pos
			}

			Err(Kept) => {
				$pos = check_scalar(bytes, $pos)?
			}
		}
	}
	Ok($out.concat(bytes.sublist({ start: $run, len: $pos - $run })))
}

# See https://www.w3.org/TR/xml/#AVNormalize: whitespace characters are
# written as references, so normalisation keeps them.
escape_value : List(U8), Str -> Try(List(U8), XmlNsCore.EncodeProblem)
escape_value = |out, value| {
	bytes = value.to_utf8()
	var $out = out
	var $run = 0
	var $pos = 0
	while $pos < bytes.len() {
		byte = bytes.get($pos) ?? 0
		replacement =
			if byte == '&' {
				Ok("&amp;")
			} else if byte == '<' {
				Ok("&lt;")
			} else if byte == '"' {
				Ok("&quot;")
			} else if byte == '\t' {
				Ok("&#x9;")
			} else if byte == '\n' {
				Ok("&#xA;")
			} else if byte == '\r' {
				Ok("&#xD;")
			} else {
				Err(Kept)
			}
		match replacement {
			Ok(escaped) => {
				$out = $out.concat(bytes.sublist({ start: $run, len: $pos - $run })).concat(escaped.to_utf8())
				$pos = $pos + 1
				$run = $pos
			}

			Err(Kept) => {
				$pos = check_scalar(bytes, $pos)?
			}
		}
	}
	Ok($out.concat(bytes.sublist({ start: $run, len: $pos - $run })))
}

# The position after the character at `pos` of valid UTF-8, if XML 1.0
# allows it (https://www.w3.org/TR/xml/#NT-Char).
check_scalar : List(U8), U64 -> Try(U64, XmlNsCore.EncodeProblem)
check_scalar = |bytes, pos| {
	scalar = scalar_at(bytes, pos)
	c = scalar.code
	allowed = c == 0x9 or c == 0xA or c == 0xD or (c >= 0x20 and c <= 0xD7FF) or (c >= 0xE000 and c <= 0xFFFD) or c >= 0x10000
	if (allowed) Ok(pos + scalar.len) else Err(InvalidChar(c))
}

# The scalar starting at `pos` of valid UTF-8.
scalar_at : List(U8), U64 -> { code : U32, len : U64 }
scalar_at = |bytes, pos| {
	b0 = U8.to_u32(bytes.get(pos) ?? 0)
	cont = |offset| U8.to_u32((bytes.get(pos + offset) ?? 0x80) - 0x80)
	if b0 < 0x80 {
		{ code: b0, len: 1 }
	} else if b0 < 0xE0 {
		{ code: (b0 - 0xC0) * 64 + cont(1), len: 2 }
	} else if b0 < 0xF0 {
		{ code: (b0 - 0xE0) * 4096 + cont(1) * 64 + cont(2), len: 3 }
	} else {
		{ code: (b0 - 0xF0) * 262144 + cont(1) * 4096 + cont(2) * 64 + cont(3), len: 4 }
	}
}

# See https://www.w3.org/TR/xml-names/#NT-NCName
is_ncname : Str -> Bool
is_ncname = |text| {
	bytes = text.to_utf8()
	if bytes.is_empty() {
		return False
	}
	var $pos = 0
	while $pos < bytes.len() {
		scalar = scalar_at(bytes, $pos)
		valid = if ($pos == 0) is_name_start(scalar.code) else is_name_start(scalar.code) or is_name_rest(scalar.code)
		if !valid {
			return False
		}
		$pos = $pos + scalar.len
	}
	True
}

# See https://www.w3.org/TR/xml/#NT-NameStartChar, without ':'.
is_name_start : U32 -> Bool
is_name_start = |c| {
	(c >= 'a' and c <= 'z')
		or (c >= 'A' and c <= 'Z')
		or c == '_'
		or (c >= 0xC0 and c <= 0xD6)
		or (c >= 0xD8 and c <= 0xF6)
		or (c >= 0xF8 and c <= 0x2FF)
		or (c >= 0x370 and c <= 0x37D)
		or (c >= 0x37F and c <= 0x1FFF)
		or (c >= 0x200C and c <= 0x200D)
		or (c >= 0x2070 and c <= 0x218F)
		or (c >= 0x2C00 and c <= 0x2FEF)
		or (c >= 0x3001 and c <= 0xD7FF)
		or (c >= 0xF900 and c <= 0xFDCF)
		or (c >= 0xFDF0 and c <= 0xFFFD)
		or (c >= 0x10000 and c <= 0xEFFFF)
}

# See https://www.w3.org/TR/xml/#NT-NameChar: the characters a name may have
# after its first.
is_name_rest : U32 -> Bool
is_name_rest = |c| c == '-' or c == '.' or (c >= '0' and c <= '9') or c == 0xB7 or (c >= 0x300 and c <= 0x36F) or (c >= 0x203F and c <= 0x2040)

problem_of : Str -> Try(XmlNsCore.Problem, [Parsed, OtherError])
problem_of = |input| {
	match XmlNsCore.parse_str(input) {
		Ok(_) => Err(Parsed)
		Err(InvalidNamespace(problem)) => Ok(problem.problem)
		Err(InvalidXml(_)) => Err(OtherError)
	}
}

root_of : Str -> Try(XmlNsCore.Node, [InvalidXml(XmlCore.Error), InvalidNamespace(XmlNsCore.NamespaceProblem)])
root_of = |input| XmlNsCore.parse_str(input).map_ok(|doc| doc.root)

example_name : Str, Str -> XmlNsCore.Name
example_name = |uri, local| { namespace: Uri(uri), local, prefix: Unprefixed }

# Scope: a binding covers its element and descendants, an inner binding
# shadows an outer one, and xmlns="" removes the default namespace.
expect {
	match root_of("<a xmlns='urn:1' xmlns:p='urn:p'><b xmlns='urn:2'><p:c/><d xmlns=''/></b><e/></a>") {
		Ok(Element(a)) =>
			match a.children {
				[Element(b), Element(e)] =>
					match b.children {
						[Element(c), Element(d)] =>
							a.name == example_name("urn:1", "a")
								and a.bindings == [{ prefix: Default, namespace: Uri("urn:1") }, { prefix: Prefix("p"), namespace: Uri("urn:p") }]
								and b.name == example_name("urn:2", "b")
								and c.name == { namespace: Uri("urn:p"), local: "c", prefix: Prefix("p") }
								and d.name == { namespace: NoNamespace, local: "d", prefix: Unprefixed }
								and d.bindings == [{ prefix: Default, namespace: NoNamespace }]
								and e.name == example_name("urn:1", "e")

						_ => False
					}

				_ => False
			}

		_ => False
	}
}

# A prefixed subtree root has its own namespace, distinct from the default
# namespace of its unprefixed descendants. Its unprefixed attributes still
# have no namespace.
expect {
	root = root_of("<p:r xmlns:p='urn:p' xmlns='urn:default'><child id='plain' p:id='prefixed'/><p:other/></p:r>")?
	child = root.children_named(Uri("urn:default"), "child").first()?
	other = root.children_named(Uri("urn:p"), "other").first()?
	root.name() == Ok({ namespace: Uri("urn:p"), local: "r", prefix: Prefix("p") })
		and child.attribute(NoNamespace, "id") == Ok("plain")
		and child.attribute(Uri("urn:p"), "id") == Ok("prefixed")
		and other.name() == Ok({ namespace: Uri("urn:p"), local: "other", prefix: Prefix("p") })
}

# A prefix goes out of scope after its element.
expect problem_of("<a><b xmlns:p='urn:p'><p:c/></b><p:d/></a>") == Ok(UndeclaredPrefix("p"))
expect problem_of("<a xmlns:p='urn:p'><p:b><p:c xmlns:p='urn:q'/></p:b></a>") == Err(Parsed)

# Unprefixed attributes are in no namespace, whatever the default.
expect {
	match root_of("<a xmlns='urn:d' xmlns:x='urn:x' id='1' x:id='2'/>") {
		Ok(Element(a)) => a.attributes == [{ name: { namespace: NoNamespace, local: "id", prefix: Unprefixed }, value: "1" }, { name: { namespace: Uri("urn:x"), local: "id", prefix: Prefix("x") }, value: "2" }]
		_ => False
	}
}

# The xml prefix is always bound, and may be declared only to its namespace.
expect root_of("<a xml:lang='en'/>").map_ok(|root| root.attribute(Uri(XmlNsCore.xml_namespace), "lang")) == Ok(Ok("en"))
expect problem_of("<a xmlns:xml='http://www.w3.org/XML/1998/namespace'/>") == Err(Parsed)
expect problem_of("<a xmlns:xml='urn:other'/>") == Ok(ReservedPrefix("xml"))
expect problem_of("<a xmlns:x='http://www.w3.org/XML/1998/namespace'/>") == Ok(ReservedNamespace("http://www.w3.org/XML/1998/namespace"))
expect problem_of("<a xmlns='http://www.w3.org/XML/1998/namespace'/>") == Ok(ReservedNamespace("http://www.w3.org/XML/1998/namespace"))

# The xmlns prefix and namespace are never declared, and xmlns is not an
# element prefix.
expect problem_of("<a xmlns:xmlns='urn:x'/>") == Ok(ReservedPrefix("xmlns"))
expect problem_of("<a xmlns:x='http://www.w3.org/2000/xmlns/'/>") == Ok(ReservedNamespace("http://www.w3.org/2000/xmlns/"))
expect problem_of("<xmlns:a/>") == Ok(ReservedPrefix("xmlns"))

# XML 1.0 does not allow undeclaring a prefix.
expect problem_of("<a xmlns:p=''/>") == Ok(EmptyNamespace("p"))

# Undeclared prefixes on elements and attributes, located at their tag.
expect XmlNsCore.parse_str("<a>\n  <p:b/></a>") == Err(InvalidNamespace(Diagnostic.{ problem: UndeclaredPrefix("p"), location: Text({ offset: 6, line: 2, column: 3 }), path: [] }))
expect problem_of("<a p:x='1'/>") == Ok(UndeclaredPrefix("p"))

# Duplicate expanded attribute names, including with many attributes.
expect problem_of("<a xmlns:a='urn:x' xmlns:b='urn:x' a:x='1' b:x='2'/>") == Ok(DuplicateAttribute({ namespace: Uri("urn:x"), local: "x", prefix: Prefix("b") }))
expect problem_of("<a xmlns:a='urn:x' xmlns:b='urn:y' a:x='1' b:x='2'/>") == Err(Parsed)
expect problem_of("<a xmlns:a='urn:x' x='1' a:x='2'/>") == Err(Parsed)
expect {
	many = Str.join_with(List.repeat(0, 40).map_with_index(|_, index| " a:n${index.to_str()}='v'"), "")
	problem_of("<e xmlns:a='urn:x' xmlns:b='urn:x'${many} b:n39='w'/>") == Ok(DuplicateAttribute({ namespace: Uri("urn:x"), local: "n39", prefix: Prefix("b") })) and problem_of("<e xmlns:a='urn:x'${many}/>") == Err(Parsed)
}

# Malformed names: more than one colon, an empty part, a part that is not
# an NCName, and a colon in a processing instruction target.
expect problem_of("<a:b:c/>") == Ok(NotAQName("a:b:c"))
expect problem_of("<:a/>") == Ok(NotAQName(":a"))
expect problem_of("<a: xmlns:a='urn:a'/>") == Ok(NotAQName("a:"))
expect problem_of("<a xmlns:a='urn:a'><a:1b/></a>") == Ok(NotAQName("a:1b"))
expect problem_of("<a xmlns:a='urn:a' a:-x='1'/>") == Ok(NotAQName("a:-x"))
expect problem_of("<a xmlns:a:b='urn:a'/>") == Ok(NotAQName("xmlns:a:b"))
expect problem_of("<a><?p:i?></a>") == Err(OtherError)

# Namespace names are compared as strings.
expect problem_of("<a xmlns:a='urn:X' xmlns:b='urn:x' a:x='1' b:x='2'/>") == Err(Parsed)

# Text, CDATA and references read as in XmlCore, and the tree has XmlCore's shape.
expect {
	input = "<?xml version='1.0'?><f:a xmlns:f='urn:f'>x &amp; <![CDATA[y]]><f:b k='v'/></f:a>"
	match (XmlNsCore.parse_str(input), XmlCore.parse_str(input)) {
		(Ok(doc), Ok(xml)) => doc.root.text() == xml.root.text() and doc.declaration == xml.declaration and doc.root.children_named(Uri("urn:f"), "b").len() == 1
		_ => False
	}
}

# The reader reports resolved names, and `element` builds the subtree with
# the bindings in scope.
expect {
	match XmlNsCore.reader("<a xmlns='urn:a'><b><c/></b></a>", {}) {
		Ok(reader) =>
			match reader.next() {
				Event(Start(a), after_a) =>
					match after_a.next() {
						Event(Start(b), after_b) =>
							match after_b.element() {
								Element(Element(subtree), rest) =>
									a.name == example_name("urn:a", "a")
										and b.name == example_name("urn:a", "b")
										and subtree.children == [Element({ name: example_name("urn:a", "c"), bindings: [], attributes: [], children: [] })]
										and (
											match rest.next() {
												Event(End(end), done) => end == example_name("urn:a", "a") and (
													match done.next() {
														Done => True
														_ => False
													}
												)
												_ => False
											}
										)

								_ => False
							}

						_ => False
					}

				_ => False
			}

		Err(_) => False
	}
}

# Limits apply as in XmlCore.
expect XmlNsCore.parse("<a><b/></a>", { max_depth: 1 }) == Err(InvalidXml(Diagnostic.{ problem: LimitExceeded({ resource: Depth, max: 1, observed: AtLeast(1 + 1) }), location: Text({ offset: 3, line: 1, column: 4 }), path: [] }))

# Doc examples.
expect {
	match XmlNsCore.parse_str("<feed xmlns='http://www.w3.org/2005/Atom'><title>News</title></feed>") {
		Ok(doc) => doc.root.children_named(Uri("http://www.w3.org/2005/Atom"), "title").map(|title| title.text()) == ["News"]
		Err(_) => False
	}
}
expect XmlNsCore.parse_str("<s:svg xmlns:s='http://www.w3.org/2000/svg'/>").map_ok(|doc| doc.root.name()) == Ok(Ok({ namespace: Uri("http://www.w3.org/2000/svg"), local: "svg", prefix: Prefix("s") }))
expect {
	match XmlNsCore.parse_str("<a xmlns:x='urn:x' x:id='1' id='2'/>") {
		Ok(doc) => doc.root.attribute(Uri("urn:x"), "id") == Ok("1") and doc.root.attribute(NoNamespace, "id") == Ok("2")
		Err(_) => False
	}
}
expect XmlNsCore.parse("<p:a/>", {}) == Err(InvalidNamespace(Diagnostic.{ problem: UndeclaredPrefix("p"), location: Text({ offset: 0, line: 1, column: 1 }), path: [] }))
expect {
	match XmlNsCore.parse_str("<a xmlns='urn:a' xmlns:b='urn:b'><b:c/></a>") {
		Ok(doc) => doc.root.children_named(Uri("urn:b"), "c").len() == 1
		Err(_) => False
	}
}

# Deep documents resolve without exhausting the call stack.
expect {
	depth = 20000
	input = Str.concat("<a xmlns='urn:a'>", Str.concat(Str.repeat("<p:a xmlns:p='urn:p'>", depth), Str.concat(Str.repeat("</p:a>", depth), "</a>")))
	XmlNsCore.parse_str(input).is_ok()
}

render_omitted : Str -> Try(Str, [Parse, Render(XmlNsCore.EncodeProblem)])
render_omitted = |input| {
	match XmlNsCore.parse_str(input) {
		Ok(doc) => render_document(doc, { declaration: Omitted }).map_err(|Unrenderable(failure)| Render(failure.problem))
		Err(_) => Err(Parse)
	}
}

example_element : XmlNsCore.Name, List(XmlNsCore.Binding), List(XmlNsCore.Attribute), List(XmlNsCore.Node) -> XmlNsCore.Node
example_element = |element_name, bindings, attributes, children| Element({ name: element_name, bindings, attributes, children })

plain : Str -> XmlNsCore.Name
plain = |local| { namespace: NoNamespace, local, prefix: Unprefixed }

render_tree : XmlNsCore.Node, XmlNsCore.WriteProps -> Try(Str, [Unrenderable(Diagnostic(XmlNsCore.EncodeProblem))])
render_tree = |root, props| render_document({ declaration: Err(Missing), root }, props)

# Escaping: `&` and `<` everywhere, `>` after `]]`, `"` and whitespace in
# attribute values, and a carriage return in text.
expect render_tree(example_element(plain("a"), [], [{ name: plain("k"), value: "<&\"'>\t\n\r" }], [Text("a<b&c]]>d>\r]>")]), { declaration: Omitted }) == Ok("<a k=\"&lt;&amp;&quot;'>&#x9;&#xA;&#xD;\">a&lt;b&amp;c]]&gt;d>&#xD;]></a>")
expect render_omitted("<a k='x&#9;y&#10;z'>&#13;é&#x1F600;</a>") == Ok("<a k=\"x&#x9;y&#xA;z\">&#xD;é😀</a>")

# Declarations.
expect render_tree(example_element(plain("a"), [], [], []), {}) == Ok("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<a/>")
expect render_tree(example_element(plain("a"), [], [], []), { declaration: Standalone }) == Ok("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n<a/>")

# AsRead writes the tree's own prefixes and bindings.
expect render_omitted("<r xmlns='urn:d' xmlns:p='urn:p'><p:a p:k='1' k='2'/><b xmlns=''/>t</r>") == Ok("<r xmlns=\"urn:d\" xmlns:p=\"urn:p\"><p:a p:k=\"1\" k=\"2\"/><b xmlns=\"\"/>t</r>")

# Characters and names XML 1.0 does not allow are refused, with a path.
expect render_tree(example_element(plain("a"), [], [], [example_element(plain("b"), [], [], [Text("x\u(1)")])]), { declaration: Omitted }) == Err(Unrenderable(Diagnostic.{ problem: InvalidChar(1), location: Unavailable(GeneratedValue), path: (["a", "b"]).map(|part| Key(part)) }))
expect render_tree(example_element(plain("a"), [], [{ name: plain("k"), value: "\u(FFFE)" }], []), {}) == Err(Unrenderable(Diagnostic.{ problem: InvalidChar(0xFFFE), location: Unavailable(GeneratedValue), path: (["a"]).map(|part| Key(part)) }))
expect render_tree(example_element(plain("1a"), [], [], []), {}) == Err(Unrenderable(Diagnostic.{ problem: InvalidName("1a"), location: Unavailable(GeneratedValue), path: (["1a"]).map(|part| Key(part)) }))
expect render_tree(example_element(plain("a:b"), [], [], []), {}) == Err(Unrenderable(Diagnostic.{ problem: InvalidName("a:b"), location: Unavailable(GeneratedValue), path: (["a:b"]).map(|part| Key(part)) }))
expect render_tree(example_element(plain("a"), [{ prefix: Prefix("xmlns"), namespace: Uri("urn:x") }], [], []), {}) == Err(Unrenderable(Diagnostic.{ problem: InvalidName("xmlns:xmlns"), location: Unavailable(GeneratedValue), path: (["a"]).map(|part| Key(part)) }))
expect render_tree(example_element(plain("a"), [{ prefix: Prefix("p"), namespace: NoNamespace }], [], []), {}) == Err(Unrenderable(Diagnostic.{ problem: InvalidName("xmlns:p"), location: Unavailable(GeneratedValue), path: (["a"]).map(|part| Key(part)) }))

# A prefix must be bound to its name's namespace where it is used.
expect render_tree(example_element({ namespace: Uri("urn:p"), local: "a", prefix: Prefix("p") }, [], [], []), {}) == Err(Unrenderable(Diagnostic.{ problem: UnboundNamespace("urn:p"), location: Unavailable(GeneratedValue), path: (["p:a"]).map(|part| Key(part)) }))
expect render_tree(example_element(plain("a"), [{ prefix: Default, namespace: Uri("urn:d") }], [], []), {}) == Err(Unrenderable(Diagnostic.{ problem: UnboundNamespace(""), location: Unavailable(GeneratedValue), path: (["a"]).map(|part| Key(part)) }))
expect render_tree(example_element(plain("a"), [{ prefix: Default, namespace: Uri("urn:d") }], [{ name: { namespace: Uri("urn:d"), local: "k", prefix: Unprefixed }, value: "" }], []), {}) == Err(Unrenderable(Diagnostic.{ problem: UnboundNamespace(""), location: Unavailable(GeneratedValue), path: (["a"]).map(|part| Key(part)) }))
expect render_tree(example_element(plain("a"), [], [{ name: { namespace: Uri(XmlNsCore.xml_namespace), local: "lang", prefix: Prefix("xml") }, value: "en" }], []), { declaration: Omitted }) == Ok("<a xml:lang=\"en\"/>")

# Duplicate expanded attribute names are refused.
expect render_tree(example_element(plain("a"), [{ prefix: Prefix("p"), namespace: Uri("urn:x") }, { prefix: Prefix("q"), namespace: Uri("urn:x") }], [{ name: { namespace: Uri("urn:x"), local: "k", prefix: Prefix("p") }, value: "" }, { name: { namespace: Uri("urn:x"), local: "k", prefix: Prefix("q") }, value: "" }], []), {}) == Err(Unrenderable(Diagnostic.{ problem: DuplicateAttribute("q:k"), location: Unavailable(GeneratedValue), path: (["a"]).map(|part| Key(part)) }))

# A table names every namespace once, on the root, in table order, with no
# unused declarations, and switches the default where needed.
expect {
	match XmlNsCore.parse_str("<x:doc xmlns:x='urn:w' xmlns:r='urn:r'><x:body><p xmlns='' r:id='1'/><x:p/></x:body></x:doc>") {
		Ok(doc) =>
			render_document(doc, { declaration: Omitted, prefixes: Table([{ prefix: "unused", namespace: "urn:unused" }, { prefix: "", namespace: "urn:w" }, { prefix: "rel", namespace: "urn:r" }]) })
				== Ok("<doc xmlns=\"urn:w\" xmlns:rel=\"urn:r\"><body><p xmlns=\"\" rel:id=\"1\"/><p/></body></doc>")

		Err(_) => False
	}
}
expect {
	match XmlNsCore.parse_str("<a xmlns='urn:a'/>") {
		Ok(doc) => render_document(doc, { prefixes: Table([]) }) == Err(Unrenderable(Diagnostic.{ problem: UnboundNamespace("urn:a"), location: Unavailable(GeneratedValue), path: (["a"]).map(|part| Key(part)) }))
		Err(_) => False
	}
}
expect {
	match XmlNsCore.parse_str("<a xmlns='urn:a'/>") {
		Ok(doc) => render_document(doc, { prefixes: Table([{ prefix: "p", namespace: "urn:a" }, { prefix: "p", namespace: "urn:b" }]) }) == Err(Unrenderable(Diagnostic.{ problem: InvalidName("xmlns:p"), location: Unavailable(GeneratedValue), path: (["a"]).map(|part| Key(part)) }))
		Err(_) => False
	}
}

# Attributes can be sorted.
by_first_byte : Str, Str -> [Before, Same, After]
by_first_byte = |a, b| {
	x = a.to_utf8().first() ?? 0
	y = b.to_utf8().first() ?? 0
	if (x < y) Before else if (x > y) After else Same
}
expect render_omitted("<a z='1' y='2' x='3'/>") == Ok("<a z=\"1\" y=\"2\" x=\"3\"/>")
expect {
	match XmlNsCore.parse_str("<a z='1' y='2' x='3'/>") {
		Ok(doc) => render_document(doc, { declaration: Omitted, attribute_order: SortedBy(|a, b| by_first_byte(a.local, b.local)) }) == Ok("<a x=\"3\" y=\"2\" z=\"1\"/>")
		Err(_) => False
	}
}

# Rendering a parsed document and parsing it again gives the same tree.
expect {
	inputs = [
		"<r xmlns='urn:d' xmlns:p='urn:p'><p:a p:k='1&#10;2' k='&quot;'/><b xmlns=''>x]]&gt;y&#13;</b>t<![CDATA[<c>]]></r>",
		"<?xml version='1.0' standalone='yes'?><w:document xmlns:w='urn:w' xml:space='preserve'><w:body><w:p><w:r><w:t>Hi</w:t></w:r></w:p></w:body></w:document>",
	]
	inputs.all(
		|input| {
			match XmlNsCore.parse_str(input) {
				Ok(doc) =>
					match render_document(doc, {}) {
						Ok(text) => XmlNsCore.parse_str(text).map_ok(|again| again.root) == Ok(doc.root) and render_document(doc, {}) == Ok(text)
						Err(_) => False
					}

				Err(_) => False
			}
		},
	)
}

# Deep trees are written without exhausting the call stack.
expect {
	depth = 20000
	input = Str.concat(Str.repeat("<a>", depth), Str.repeat("</a>", depth))
	render_omitted(input) == Ok(Str.concat(Str.repeat("<a>", depth - 1), Str.concat("<a/>", Str.repeat("</a>", depth - 1))))
}

# Doc examples: render.
expect render_omitted("<p:a xmlns:p='urn:p' k='1 &amp; 2'>x &lt; y</p:a>") == Ok("<p:a xmlns:p=\"urn:p\" k=\"1 &amp; 2\">x &lt; y</p:a>")
expect {
	match XmlNsCore.parse_str("<a xmlns='urn:w'><b/></a>") {
		Ok(doc) => render_document(doc, { declaration: Standalone, prefixes: Table([{ prefix: "w", namespace: "urn:w" }]) }) == Ok("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n<w:a xmlns:w=\"urn:w\"><w:b/></w:a>")
		Err(_) => False
	}
}

# With a table, a root in no namespace leaves the default to the first
# element in it.
expect render_tree(example_element(plain("r"), [], [], [example_element(example_name("urn:a", "a"), [], [], [example_element(example_name("urn:a", "b"), [], [], [])])]), { declaration: Omitted, prefixes: Table([{ prefix: "", namespace: "urn:a" }]) }) == Ok("<r><a xmlns=\"urn:a\"><b/></a></r>")

# Many bindings shadow and restore like a few do.
expect {
	outer = Str.join_with(List.repeat(0, 6).map_with_index(|_, index| " xmlns:p${index.to_str()}='urn:${index.to_str()}'"), "")
	inner = Str.join_with(List.repeat(0, 6).map_with_index(|_, index| " xmlns:q${index.to_str()}='urn:q${index.to_str()}'"), "")
	input = "<r${outer}><a${inner} xmlns:p3='urn:shadow'><p3:x q5:k='v'/></a><p3:y/><b xmlns:q0='urn:b'><q0:z/></b></r>"
	match XmlNsCore.parse_str(input) {
		Ok(doc) =>
			match doc.root {
				Element(r) =>
					match r.children {
						[Element(a), Element(y), Element(b)] =>
							match (a.children, b.children) {
								([Element(x)], [Element(z)]) =>
									x.name.namespace == Uri("urn:shadow")
										and x.attributes.map(|attribute| attribute.name.namespace) == [Uri("urn:q5")]
										and y.name.namespace == Uri("urn:3")
										and z.name.namespace == Uri("urn:b")

								_ => False
							}

						_ => False
					}

				Text(_) => False
			}

		Err(_) => False
	}
}
expect problem_of("<r xmlns:a='urn:a' xmlns:b='urn:b' xmlns:c='urn:c' xmlns:d='urn:d' xmlns:e='urn:e' xmlns:f='urn:f' xmlns:g='urn:g' xmlns:h='urn:h'><x xmlns:i='urn:i'/><i:y/></r>") == Ok(UndeclaredPrefix("i"))

# Keep the namespace dictionary behind one pointer in the event-fold state.
# Unprefixed names use the cached default and never open it.
SourceBound : { entries : List(Entry), active : Box(Dict(Str, U64)), default_index : U64 }

# The default binding changes only at namespace declarations and their ends.
# Keep its entry index so ordinary element names need no dictionary lookup.
source_unbind_to : SourceBound, U64 -> SourceBound
source_unbind_to = |bound, mark| {
	unbound = unbind_to({ entries: bound.entries, active: Box.unbox(bound.active) }, mark)
	default_index = unbound.active.get("") ?? none
	{ entries: unbound.entries, active: Box.box(unbound.active), default_index }
}

resolve_source_start : SourceBound, Str, List(XmlCore.Attribute), List(XmlCore.SourceSpan) -> Try({ bound : SourceBound, name : XmlNsCore.Name, attributes : List(XmlNsCore.SourceAttribute) }, XmlNsCore.Problem)
resolve_source_start = |bound, written, attributes, spans| {
	if attributes.is_empty() {
		name = source_element_name(bound, written)?
		return Ok({ bound, name, attributes: [] })
	}
	if has_declaration(attributes) {
		resolved = resolve_start({ entries: bound.entries, active: Box.unbox(bound.active), frames: [], names: [] }, written, attributes)?
		ordered_attributes = ordered_source_attributes(attributes, spans, resolved.attributes, resolved.bindings)
		default_index = resolved.scope.active.get("") ?? none
		Ok({ bound: { entries: resolved.scope.entries, active: Box.box(resolved.scope.active), default_index }, name: resolved.name, attributes: ordered_attributes })
	} else {
		resolved = resolve_source_names(bound, written, attributes, spans)?
		Ok({ bound, name: resolved.name, attributes: resolved.attributes })
	}
}

resolve_source_names : SourceBound, Str, List(XmlCore.Attribute), List(XmlCore.SourceSpan) -> Try({ name : XmlNsCore.Name, attributes : List(XmlNsCore.SourceAttribute) }, XmlNsCore.Problem)
resolve_source_names = |bound, written, attributes, spans| {
	resolved_name = source_element_name(bound, written)?
	if attributes.is_empty() {
		return Ok({ name: resolved_name, attributes: [] })
	}
	var $resolved = List.with_capacity(attributes.len())
	var $index = 0
	var $prefixed = 0
	while $index < attributes.len() {
		attribute = attributes.get($index) ?? { name: "", value: "" }
		span = spans.get($index) ?? { start: 0, end: 0 }
		$index = $index + 1
		resolved_attribute_name = source_attribute_name(bound, attribute.name)?
		if resolved_attribute_name.prefix != Unprefixed {
			$prefixed = $prefixed + 1
		}
		$resolved = $resolved.append({ name: resolved_attribute_name, value: attribute.value, span })
	}
	if $prefixed > 1 {
		check_unique($resolved.map(|attribute| { name: attribute.name, value: attribute.value }))?
	}
	Ok({ name: resolved_name, attributes: $resolved })
}

source_element_name : SourceBound, Str -> Try(XmlNsCore.Name, XmlNsCore.Problem)
source_element_name = |bound, written| {
	element_name = split_qname(written)?
	if element_name.prefix == "xmlns" {
		return Err(ReservedPrefix("xmlns"))
	}
	Ok(
		if element_name.prefix == "" {
			namespace = if bound.default_index == none {
				NoNamespace
			} else bound.entries.get(bound.default_index).map_ok(|entry| entry.namespace) ?? NoNamespace
			{ namespace, local: element_name.local, prefix: Unprefixed }
		} else resolve(element_name, bound.entries, Box.unbox(bound.active), NoNamespace)?,
	)
}

source_attribute_name : SourceBound, Str -> Try(XmlNsCore.Name, XmlNsCore.Problem)
source_attribute_name = |bound, written| {
	qname = split_qname(written)?
	if qname.prefix == "" {
		Ok({ namespace: NoNamespace, local: qname.local, prefix: Unprefixed })
	} else resolve(qname, bound.entries, Box.unbox(bound.active), NoNamespace)
}

stable_read_attributes : SourceBound, Str, List(U8), U64, { val : Str, pos : U64 }, U64, U64 -> Try({ name : XmlNsCore.Name, attributes : List(XmlNsCore.SourceAttribute), empty : Bool, pos : U64, name_end : U64 }, [Fallback])
stable_read_attributes = |bound, source, bytes, start, written, maximum, prefix| {
	parsed = XmlCore.SourceLex.read_attributes_with(source, bytes, written, maximum, { attributes: [], seen: Set.empty() }, |state, written_attribute, _| stable_attribute_name(bound, state, written_attribute), |state, resolved_attribute, value, span| stable_attribute_append(state, resolved_attribute, value, { start: span.start - prefix, end: span.end - prefix }))?
	resolved_element = source_element_name(bound, parsed.name).map_err(|_| Fallback)?
	Ok({ name: resolved_element, attributes: parsed.state.attributes, empty: parsed.empty, pos: parsed.pos, name_end: start + 1 + parsed.name.count_utf8_bytes() })
}

StableAttributes : { attributes : List(XmlNsCore.SourceAttribute), seen : Set(Str) }

stable_attribute_name : SourceBound, StableAttributes, Str -> Try(XmlNsCore.Name, [Fallback])
stable_attribute_name = |bound, state, written| {
	if is_declaration(written) {
		return Err(Fallback)
	}
	resolved_attribute = source_attribute_name(bound, written).map_err(|_| Fallback)?
	if state.attributes.len() <= 16 {
		var $index = 0.U64
		while $index < state.attributes.len() {
			prior = state.attributes.get($index) ?? crash "invalid stable attribute index"
			if prior.name.local == resolved_attribute.local and prior.name.namespace == resolved_attribute.namespace {
				return Err(Fallback)
			}
			$index = $index + 1
		}
	} else if state.seen.contains(stable_attribute_key(resolved_attribute)) {
		return Err(Fallback)
	}
	Ok(resolved_attribute)
}

stable_attribute_append : StableAttributes, XmlNsCore.Name, Str, XmlCore.SourceSpan -> StableAttributes
stable_attribute_append = |state, resolved_attribute, value, span| {
	attributes = state.attributes.append({ name: resolved_attribute, value, span })
	seen = if attributes.len() > 16 {
		if state.seen.is_empty() {
			Set.from_list(attributes.map(|attribute| stable_attribute_key(attribute.name)))
		} else state.seen.insert(stable_attribute_key(resolved_attribute))
	} else state.seen
	{ attributes, seen }
}

stable_attribute_key : XmlNsCore.Name -> Str
stable_attribute_key = |resolved_attribute| match resolved_attribute.namespace {
	Uri(uri) => "${uri}\u(0)${resolved_attribute.local}"
	NoNamespace => "\u(0)${resolved_attribute.local}"
}

ordered_source_attributes : List(XmlCore.Attribute), List(XmlCore.SourceSpan), List(XmlNsCore.Attribute), List(XmlNsCore.Binding) -> List(XmlNsCore.SourceAttribute)
ordered_source_attributes = |raw, spans, attributes, bindings| {
	var $ordered = List.with_capacity(raw.len())
	var $index = 0
	var $attribute_index = 0
	var $binding_index = 0
	while $index < raw.len() {
		attribute = raw.get($index) ?? { name: "", value: "" }
		span = spans.get($index) ?? { start: 0, end: 0 }
		$index = $index + 1
		if is_declaration(attribute.name) {
			match bindings.get($binding_index) {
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
					$ordered = $ordered.append({ name: { namespace: Uri(XmlNsCore.xmlns_namespace), local, prefix }, value, span })
				}
				Err(_) => {}
			}
		} else {
			match attributes.get($attribute_index) {
				Ok(resolved) => {
					$attribute_index = $attribute_index + 1
					$ordered = $ordered.append({ name: resolved.name, value: resolved.value, span })
				}
				Err(_) => {}
			}
		}
	}
	$ordered
}

expect {
	names = XmlNsCore.fold_source(
		"<a xmlns:p='urn:p' xmlns='urn:a' xmlns:q='urn:q'><b xmlns:p='urn:innerp' xmlns='urn:b'><p:c/><d xmlns=''><e xmlns='urn:e'/><f/></d><g/></b><p:h/><i/><q:j/></a>",
		{},
		[],
		|collected, event| match event {
			Start(tag) => collected.append((tag.name.local, tag.name.namespace))
			_ => collected
		},
	)?
	names == [("a", Uri("urn:a")), ("b", Uri("urn:b")), ("c", Uri("urn:innerp")), ("d", NoNamespace), ("e", Uri("urn:e")), ("f", NoNamespace), ("g", Uri("urn:b")), ("h", Uri("urn:p")), ("i", Uri("urn:a")), ("j", Uri("urn:q"))]
}

expect {
	names = XmlNsCore.fold_source(
		"<p:a xmlns:p='urn:p'><b/><p:c xmlns:p='urn:q'/><p:d/></p:a>",
		{},
		[],
		|collected, event| match event {
			Start(tag) => collected.append((tag.name.local, tag.name.namespace))
			_ => collected
		},
	)?
	names == [("a", Uri("urn:p")), ("b", NoNamespace), ("c", Uri("urn:q")), ("d", Uri("urn:p"))]
}

expect {
	attributes = XmlNsCore.fold_source(
		"<r xmlns='urn:d' xmlns:p='urn:p' plain='a' p:x='b' xml:lang='en'><p:s xmlns:p='urn:q' p:x='c'/><p:t p:x='d' plain='e'/></r>",
		{},
		[],
		|collected, event| match event {
			Start(tag) => collected.append(tag.attributes.keep_if(|attribute| attribute.name.namespace != Uri(XmlNsCore.xmlns_namespace)).map(|attribute| (attribute.name.local, attribute.name.namespace, attribute.value)))
			_ => collected
		},
	)?
	attributes == [[("plain", NoNamespace, "a"), ("x", Uri("urn:p"), "b"), ("lang", Uri(XmlNsCore.xml_namespace), "en")], [("x", Uri("urn:q"), "c")], [("x", Uri("urn:p"), "d"), ("plain", NoNamespace, "e")]]
}

expect {
	["<p:r/>", "<r p:x='1'/>", "<r xmlns:p='urn:p'><a xmlns:q='urn:q'/><q:b/></r>", "<r xmlns:p='urn:p' xmlns:q='urn:p' p:x='1' q:x='2'/>", "<r xmlns:xml='urn:bad'/>", "<r xmlns='urn:r'><a xmlns=''/><b/></r>"].all(
		|input| XmlNsCore.fold_source(input, {}, {}, |state, _| state) == XmlNsCore.parse(input, {}).map_ok(|_| {}),
	)
}

expect {
	input = "<é:根 xmlns:é='urn:é' é:属性='值'><é:子/></é:根>"
	doc = XmlNsCore.parse_str(input)?
	doc.root.name() == Ok({ namespace: Uri("urn:é"), local: "根", prefix: Prefix("é") }) and doc.root.attribute(Uri("urn:é"), "属性") == Ok("值") and doc.root.children_named(Uri("urn:é"), "子").len() == 1
}
expect problem_of("<a:·x xmlns:a='urn:a'/>") == Ok(NotAQName("a:·x"))

## Transparent private state lets ownership move through the opaque shared decoder.
NamespaceChunkState := { inner : XmlCore.NamespaceDecoder, scope : Scope, done : Bool }.{
	metadata : NamespaceChunkState -> XmlCore.Metadata
	metadata = |state| state.inner.metadata()
}

namespace_chunk_step : NamespaceChunkState, List(U8), Streaming.InputEnd -> Streaming.Step(NamespaceChunkState, XmlNsCore.Event, XmlNsCore.StreamError)
namespace_chunk_step = |state, bytes, end| {
	if state.done {
		return { state, consumed: 0, outcome: Done }
	}
	next = state.inner.step({ bytes: bytes, end: end })
	updated = { ..state, inner: next.state }
	match next.outcome {
		Item(Start(tag)) => match resolve_start(state.scope, tag.name, tag.attributes) {
			Ok(resolved) => { state: { ..updated, scope: resolved.scope }, consumed: next.consumed, outcome: Item(Start({ name: resolved.name, bindings: resolved.bindings, attributes: resolved.attributes })) }
			Err(problem) => {
				{ state: { ..updated, done: True }, consumed: next.consumed, outcome: Failed(InvalidNamespace(Diagnostic.{ problem: own_problem(problem), location: next.state.metadata().location, path: [] })) }
			}
		}
		Item(End(_)) => {
			name = state.scope.names.last() ?? { namespace: NoNamespace, local: "", prefix: Unprefixed }
			{ state: { ..updated, scope: pop_scope(state.scope) }, consumed: next.consumed, outcome: Item(End(name)) }
		}
		Item(Text(text)) => { state: updated, consumed: next.consumed, outcome: Item(Text(text)) }
		NeedInput => { state: updated, consumed: next.consumed, outcome: NeedInput }
		Done => { state: { ..updated, done: True }, consumed: next.consumed, outcome: Done }
		Failed(InvalidXml(error)) | RecordError(InvalidXml(error)) => { state: { ..updated, done: True }, consumed: next.consumed, outcome: Failed(InvalidXml(error)) }
	}
}

namespace_chunk_test_read : List(List(U8)), XmlCore.StreamProps -> _
namespace_chunk_test_read = |chunks, props| XmlNsCore.decoder(props).collect(chunks.iter())

expect {
	bytes = "<r xmlns='urn:outer' xmlns:p='urn:p'><p:a p:x='1'><b xmlns='urn:inner'/></p:a><b/></r>".to_utf8()
	wanted = namespace_chunk_test_read([bytes], {})?
	var $same = namespace_chunk_test_read([[]].concat(bytes.map(|byte| [byte])).append([]), {}) == Ok(wanted)
	for split in (0.U64).to(bytes.len() + 1) {
		$same = $same and namespace_chunk_test_read([bytes.take_first(split), [], bytes.drop_first(split)], {}) == Ok(wanted)
	}
	names = wanted.keep_if(
		|event| match event {
			Start(_) => True
			_ => False
		},
	).map(
		|event| match event {
			Start(tag) => tag.name.namespace
			_ => NoNamespace
		},
	)
	$same and names == [Uri("urn:outer"), Uri("urn:p"), Uri("urn:inner"), Uri("urn:outer")]
}

expect [
	"<p:a/>",
	"<a p:x='1'/>",
	"<a xmlns:p=''/>",
	"<a xmlns:xml='wrong'/>",
	"<a xmlns:p='http://www.w3.org/XML/1998/namespace'/>",
	"<a xmlns='http://www.w3.org/2000/xmlns/'/>",
	"<a xmlns:p='u' xmlns:q='u' p:x='1' q:x='2'/>",
	"<a:b:c/>",
	"<a><?p:bad?></a>",
].all(
	|source| {
		bytes = source.to_utf8()
		namespace_chunk_test_read([bytes], {}).is_err()
			and namespace_chunk_test_read([bytes], {}) == namespace_chunk_test_read(bytes.map(|byte| [byte]), {})
	},
)

expect {
	bytes = "<a>\r\n<p:x/></a>".to_utf8()
	match namespace_chunk_test_read(bytes.map(|byte| [byte]), {}) {
		Err(InvalidNamespace(Diagnostic.{ problem: UndeclaredPrefix("p"), location: Text({ offset: 5, line: 2, column: 1 }), path: [] })) => True
		_ => False
	}
}

expect {
	bytes = "<a xmlns='u' x='1' xml:lang='en'><b xmlns=''/></a>".to_utf8()
	match namespace_chunk_test_read([bytes], {}) {
		Ok([Start(first), Start(second), End(_), End(_)]) =>
			first.name.namespace == Uri("u") and second.name.namespace == NoNamespace
				and first.attributes.map(|a| a.name.namespace) == [NoNamespace, Uri(XmlNsCore.xml_namespace)]
		_ => False
	}
}

expect XmlNsCore.parse_str("<r><p:a>text</wrong></r>") == Err(InvalidNamespace(Diagnostic.{ problem: UndeclaredPrefix("p"), location: Text({ offset: 3, line: 1, column: 4 }), path: [] }))

## Decoding ahead in a batch must keep each namespace error at its own tag.
expect {
	bytes = "<r>\r\n<a/><p:x/><z/></r>".to_utf8()
	expected = Err(InvalidNamespace(Diagnostic.{ problem: UndeclaredPrefix("p"), location: Text({ offset: 9, line: 2, column: 5 }), path: [] }))
	var $same = True
	for split in (0.U64).to(bytes.len() + 1) {
		$same = $same and namespace_chunk_test_read([bytes.take_first(split), bytes.drop_first(split)], {}) == expected
	}
	$same
}

expect {
	decoder = XmlNsCore.decoder({})
	next = decoder.step({ bytes: "<r xmlns='urn:r'/>".to_utf8(), end: More })
	next.state.metadata() == { location: Text({ offset: 0, line: 1, column: 1 }), declaration: Err(Missing) }
		and match next.outcome {
			Item(Start(tag)) => tag.name.namespace == Uri("urn:r")
			_ => False
		}
}

CompactTestNode := [CompactText(Str), CompactBranch(ElementHead, List(CompactTestNode)), CompactLeaf(ElementHead, Str)]

compact_test_projection : ProjectedElement(ElementHead, CompactTestNode)
compact_test_projection = {
	head: |name, bindings, attributes| { name, bindings, attributes },
	text: |value| CompactText(value),
	branch: |head, children| CompactBranch(head, children),
	leaf: |head, child| match child {
		CompactText(value) => CompactLeaf(head, value)
		_ => CompactBranch(head, [child])
	},
}

expand_test_node : CompactTestNode -> XmlNsCore.Node
expand_test_node = |node| match node {
	CompactText(value) => Text(value)
	CompactLeaf(head, value) => Element({ name: head.name, attributes: head.attributes, bindings: head.bindings, children: [Text(value)] })
	CompactBranch(head, children) => Element({ name: head.name, attributes: head.attributes, bindings: head.bindings, children: children.map(expand_test_node) })
}

compact_test_element : XmlNsCore.Reader -> [Element(CompactTestNode, XmlNsCore.Reader), Failed(XmlNsCore.ReadError), NotAfterStart]
compact_test_element = |reader| reader.element_with_prepared_leaf(compact_test_projection, |_| {}, |_, _, _, _| Err(UseExpanded))

## The projected subtree operation uses the same reader positions as element.
expect {
	initial = XmlNsCore.reader("<root/>", {})?
	before = match compact_test_element(initial) {
		NotAfterStart => True
		_ => False
	}
	before and match initial.next() {
		Event(Start(_), started) => match compact_test_element(started) {
			Element(_, after) => match compact_test_element(after) {
				NotAfterStart => True
				_ => False
			}
			_ => False
		}
		_ => False
	}
}

compact_test_root : Str, XmlCore.ReaderProps -> Try(XmlNsCore.Node, XmlNsCore.ReadError)
compact_test_root = |input, props| compact_test_root_with(input, props, compact_test_element)

compact_test_root_with : Str, XmlCore.ReaderProps, (XmlNsCore.Reader -> [Element(CompactTestNode, XmlNsCore.Reader), Failed(XmlNsCore.ReadError), NotAfterStart]) -> Try(XmlNsCore.Node, XmlNsCore.ReadError)
compact_test_root_with = |input, props, subtree| {
	opened = XmlNsCore.reader(input, props)?
	match XmlNsCore.Reader.next(opened) {
		Event(Start(_), started) =>
			match subtree(started) {
				Element(node, after) =>
					match XmlNsCore.Reader.next(after) {
						Done => Ok(expand_test_node(node))
						Failed(error) => Err(error)
						_ => crash "expected end of document"
					}
				Failed(error) => Err(error)
				NotAfterStart => crash "expected a subtree"
			}
		Failed(error) => Err(error)
		_ => crash "expected a start event"
	}
}

expect {
	inputs = [
		"<row/>",
		"<row>root text</row>",
		"<row><c><f>1+1</f><v>2</v></c><c/><c><v></v></c></row>",
		"<row xmlns='urn:r' xmlns:x='urn:x'><x:c attr='1'><x:v>é😀<!--z--><![CDATA[&]]>&amp;\r\n9</x:v></x:c></row>",
		"<row xmlns='urn:r' xmlns:p='urn:old'><c><p:v xmlns:p='urn:new'>new</p:v><p:v>old</p:v></c><q:c xmlns:q='urn:q'><q:v>q</q:v></q:c></row>",
		"<row><c>A<is><t xml:space='preserve'> B </t></is>C<empty/>D</c></row>",
		"<row xmlns:mc='http://schemas.openxmlformats.org/markup-compatibility/2006'><mc:AlternateContent><mc:Choice Requires='x'><c><v>9</v></c></mc:Choice><mc:Fallback><c><v>1</v></c></mc:Fallback></mc:AlternateContent></row>",
		"<row><c><v>value</f></c></row>",
		"<row><c><v>&missing;</v></c></row>",
		"<row><c><v>\u(1)</v></c></row>",
		"<row><c><v>\u(FFFE)</v></c></row>",
		"<row><c><p:v>value</p:v></c></row>",
		"<row><c xmlns:p='urn:p' xmlns:q='urn:p' p:r='A1' q:r='A2'><v>v</v></c></row>",
		"<row><c><v>unclosed",
	]
	props : List(XmlCore.ReaderProps)
	props = [{}, { max_depth: 2 }, { max_elements: 3 }, { max_attributes: 1 }]
	inputs.all(|input| props.all(|prop| compact_test_root(input, prop) == XmlNsCore.parse(input, prop).map_ok(|doc| doc.root)))
}

expect {
	input = "<sheet><row><c><v>1</v></c></row><row><c><f>broken</v></c></row></sheet>"
	root = XmlNsCore.reader(input, {})?
	match XmlNsCore.Reader.next(root) {
		Event(Start(_), child) => match XmlNsCore.Reader.next(child) {
			Event(Start(_), row) => match compact_test_element(row) {
				Element(CompactBranch(_, [CompactBranch(_, [CompactLeaf(_, "1")])]), rest) =>
					match XmlNsCore.Reader.next(rest) {
						Event(Start(_), bad) => match compact_test_element(bad) {
							Failed(_) => True
							_ => False
						}
						_ => False
					}
				_ => False
			}
			_ => False
		}
		_ => False
	}
}

expand_unqualified_test_attrs : List(XmlCore.Attribute) -> List(XmlNsCore.Attribute)
expand_unqualified_test_attrs = |attributes| attributes.map(|item| { name: { namespace: NoNamespace, local: item.name, prefix: Unprefixed }, value: item.value })

## Accepting a lexical head preserves expanded names, attribute order and
## normalized values. Declarations, qualified names, and malformed tags
## continue through the usual parser and preserve typed error priority.
expect {
	inputs = [
		"<row><c r='1' t='n' xmlnsfoo='kept'><v>5</v></c></row>",
		"<row xmlns='urn:r'><c r='é&#x20;y' s='0' t='&#x6e;'/><c/><v>5</v></row>",
		"<row xmlns:p='urn:p'><p:c r='plain'/><c p:r='qualified' r='plain'/></row>",
		"<p:row xmlns:p='urn:p'><p:0a/></p:row>",
		"<p:row xmlns:p='urn:p'><p:a:b/></p:row>",
		"<p:row xmlns:p='urn:p'><p:é p:r='qualified'/><p:c r='plain'/></p:row>",
		"<row xmlns:p='urn:p' xmlns:q='urn:p'><c p:r='one' q:r='two'/></row>",
		"<row xmlns:p='urn:p'><c p:r='one' q:r='two' xmlns:q='urn:p'/></row>",
		"<row><p:c p:r='first' xmlns:p='urn:p'/><c r='second'/></row>",
		"<row><p:c q:r='first' xmlns:q='urn:q'/></row>",
		"<row><p:c q:r='first' xmlns:q=''/></row>",
		"<row><c p:r='x' a='&bad;'/></row>",
		"<row><c p:r='x' a='1' a='2'/></row>",
		"<row><c xmlns:='urn:x' r='x'/></row>",
		"<row><c r='1' s='2'/><p:unknown/></row>",
	]
	props : List(XmlCore.ReaderProps)
	props = [{}, { max_depth: 1 }, { max_elements: 2 }, { max_attributes: 1 }]
	prepare = |namespace| namespace
	accept = |namespace, prefix, local, attributes|
		Ok({ name: { namespace, prefix, local }, bindings: [], attributes: expand_unqualified_test_attrs(attributes) })
	decline = |_, _, _, _| Err(UseExpanded)
	inputs.all(
		|input| props.all(
			|prop| {
				expected = XmlNsCore.parse(input, prop).map_ok(|doc| doc.root)
				compact_test_root_with(input, prop, |started| XmlNsCore.Reader.element_with_prepared_leaf(started, compact_test_projection, prepare, accept)) == expected
					and compact_test_root_with(input, prop, |started| XmlNsCore.Reader.element_with_prepared_leaf(started, compact_test_projection, prepare, decline)) == expected
			},
		),
	)
}

## An observable raw projection reaches only eligible nested starts.
expect {
	input = "<row r='root' xmlns='urn:r' xmlns:p='urn:p'><c r='a'/><p:c r='b'/><c p:r='c'/><c/></row>"
	prepare = |namespace| namespace
	project = |namespace, prefix, local, attrs| {
		attributes = expand_unqualified_test_attrs(attrs).map(|attribute| { ..attribute, value: "raw" })
		Ok({ name: { namespace, prefix, local }, bindings: [], attributes })
	}
	result = compact_test_root_with(input, {}, |started| XmlNsCore.Reader.element_with_prepared_leaf(started, compact_test_projection, prepare, project))?
	match result {
		Element(root) => match root.children {
			[Element(raw), Element(prefixed), Element(qualified), Element(no_attr)] =>
				root.attributes.map(|attribute| attribute.value) == ["root"]
					and raw.attributes.map(|attribute| attribute.value) == ["raw"]
					and prefixed.attributes.map(|attribute| attribute.value) == ["b"]
					and qualified.attributes.map(|attribute| attribute.value) == ["c"]
					and no_attr.attributes.is_empty()
			_ => False
		}
		_ => False
	}
}

## The prepared namespace is the default in scope, independently of the
## starting element's own namespace. Redeclarations still use scoped heads.
expect {
	inputs = [
		"<p:row xmlns:p='urn:prefix' xmlns='urn:default'><c r='1'/><p:c r='2'/><empty/></p:row>",
		"<p:row xmlns:p='urn:prefix'><c r='1'/><p:c r='2'/></p:row>",
		"<row xmlns:p='urn:prefix' xmlns='urn:default'><c/><p:c/><inner xmlns='urn:inner'><c r='1'/></inner><c r='2'/></row>",
		"<row xmlns='urn:default'><c/><inner xmlns=''><c r='1'/></inner><c r='2'/></row>",
		"<row xmlns='urn:default'><p:c p:r='1' xmlns:p='urn:p'/></row>",
		"<row xmlns='urn:default'><p:c p:r='1'/></row>",
		"<row><c xmlns:p='urn:p' xmlns:q='urn:p' p:r='a' q:r='b'/></row>",
		"<row><c p:r='a' a='&bad;'/></row>",
		"<row><c p:r='a' r='x' r='y'/></row>",
		"<row><xml:c xml:space='preserve'/></row>",
	]
	props : List(XmlCore.ReaderProps)
	props = [{}, { max_depth: 1 }, { max_elements: 2 }, { max_attributes: 1 }]
	prepare = |namespace| namespace
	accept = |namespace, prefix, local, attributes|
		Ok({ name: { namespace, prefix, local }, bindings: [], attributes: expand_unqualified_test_attrs(attributes) })
	decline = |_, _, _, _| Err(UseExpanded)
	inputs.all(
		|input| props.all(
			|prop| {
				expected = XmlNsCore.parse(input, prop).map_ok(|doc| doc.root)
				compact_test_root_with(input, prop, |started| XmlNsCore.Reader.element_with_prepared_leaf(started, compact_test_projection, prepare, accept)) == expected
					and compact_test_root_with(input, prop, |started| XmlNsCore.Reader.element_with_prepared_leaf(started, compact_test_projection, prepare, decline)) == expected
			},
		),
	)
}

## The declaration-free path uses preparation for empty and attributed
## unprefixed nested starts. Encountering a declaration discards that path.
expect {
	prepare = |namespace| if (namespace == Uri("urn:default")) "prepared" else "wrong default"
	project = |value, prefix, local, attrs| {
		name = { namespace: Uri("urn:default"), local, prefix }
		attributes = [{ name: { namespace: NoNamespace, local: "trace", prefix: Unprefixed }, value }].concat(expand_unqualified_test_attrs(attrs))
		Ok({ name, bindings: [], attributes })
	}
	run = |xml| compact_test_root_with(xml, {}, |started| XmlNsCore.Reader.element_with_prepared_leaf(started, compact_test_projection, prepare, project))
	fast = "<row xmlns:p='urn:prefix' xmlns='urn:default'><c/><c r='1'/><p:c r='2'/></row>"
	scoped = "<row xmlns:p='urn:prefix' xmlns='urn:default'><c/><c r='1'/><p:c xmlns='urn:inner' r='2'/></row>"
	match run(fast)? {
		Element(root) => match root.children {
			[Element(empty), Element(raw), Element(prefixed)] =>
				root.attributes.is_empty()
					and empty.attributes.map(|attribute| attribute.value) == ["prepared"]
					and raw.attributes.map(|attribute| attribute.value) == ["prepared", "1"]
					and prefixed.attributes.map(|attribute| attribute.value) == ["2"]
					and run(scoped) == XmlNsCore.parse(scoped, {}).map_ok(|doc| doc.root)
			_ => False
		}
		_ => False
	}
}

## Reusing the opening prefix preserves the actual name and falls back on
## aliases, qualified attributes, scope changes, and namespace errors.
expect {
	inputs = [
		"<p:row xmlns:p='urn:opening' xmlns:q='urn:opening' xmlns='urn:default'><p:c/><p:c r='2'/><q:c/><c/><p:c xml:space='preserve'/></p:row>",
		"<p:row xmlns:p='urn:opening'><p:c r='2'/><p:c xmlns:p='urn:inner' r='3'/><p:c r='4'/></p:row>",
		"<p:row xmlns:p='urn:opening'><q:c r='2'/></p:row>",
		"<p:row xmlns:p='urn:opening'><p:c q:r='2'/></p:row>",
		"<p:row xmlns:p='urn:opening'><p:c r='1' r='2'/></p:row>",
	]
	props : List(XmlCore.ReaderProps)
	props = [{}, { max_depth: 1 }, { max_elements: 2 }, { max_attributes: 1 }]
	prepare = |namespace| namespace
	accept = |namespace, prefix, local, attributes|
		Ok({ name: { namespace, prefix, local }, bindings: [], attributes: expand_unqualified_test_attrs(attributes) })
	decline = |_, _, _, _| Err(UseExpanded)
	inputs.all(
		|input| props.all(
			|prop| {
				expected = XmlNsCore.parse(input, prop).map_ok(|doc| doc.root)
				compact_test_root_with(input, prop, |started| XmlNsCore.Reader.element_with_prepared_leaf(started, compact_test_projection, prepare, accept)) == expected
					and compact_test_root_with(input, prop, |started| XmlNsCore.Reader.element_with_prepared_leaf(started, compact_test_projection, prepare, decline)) == expected
			},
		),
	)
}

## Only an exact match to the opening prefix reuses its preparation.
expect {
	prepare = |namespace| if (namespace == Uri("urn:opening")) "opening" else "default"
	project = |stage, prefix, local, _| {
		namespace = if (prefix == Unprefixed) Uri("urn:other") else Uri("urn:opening")
		name = { namespace, prefix, local }
		attributes = [{ name: { namespace: NoNamespace, local: "trace", prefix: Unprefixed }, value: stage }]
		Ok({ name, bindings: [], attributes })
	}
	input = "<p:row xmlns:p='urn:opening' xmlns:q='urn:opening' xmlns='urn:other'><p:c/><q:c/><c/></p:row>"
	result = compact_test_root_with(input, {}, |started| XmlNsCore.Reader.element_with_prepared_leaf(started, compact_test_projection, prepare, project))?
	match result {
		Element(root) => match root.children {
			[Element(opening), Element(alias), Element(default)] =>
				root.attributes.is_empty()
					and opening.name.prefix == Prefix("p")
					and opening.attributes.map(|attribute| attribute.value) == ["opening"]
					and alias.attributes.is_empty()
					and default.name.namespace == Uri("urn:other")
					and default.attributes.map(|attribute| attribute.value) == ["default"]
			_ => False
		}
		_ => False
	}
}

## QName projection keeps ASCII and non-ASCII local-start validation.
expect {
	valid = [("a", "", "a"), ("p:c", "p", "c"), ("p:_", "p", "_"), ("p:É", "p", "É"), ("préfixe:中", "préfixe", "中"), ("p:𐐀", "p", "𐐀"), ("p:a·", "p", "a·"), ("p:a\u(301)", "p", "a\u(301)")]
	invalid = [":", "a:", ":a", "p:c:d", "p:0a", "p:-", "p:.", "p:·a", "p:\u(300)a", "p:\u(36F)a", "p:\u(203F)a", "p:\u(2040)a"]
	valid.all(|(name, prefix, local)| split_qname(name) == Ok({ prefix, local }))
		and invalid.all(|name| split_qname(name) == Err(NotAQName(name)))
}

expect {
	source = "<a xmlns='urn:default' xmlns:p='urn:prefixed'><t>plain</t><p:t/><b xmlns=''><t/></b><t/></a>"
	bytes = source.to_utf8()
	starts = XmlNsCore.fold_source(
		source,
		{},
		[],
		|collected, event| match event {
			Start({ attributes: [], name, span, empty }) =>
				collected.append((name.namespace, name.local, name.prefix, Str.from_utf8_lossy(bytes.sublist({ start: span.start, len: span.end - span.start })), empty))
			_ => collected
		},
	)?
	starts == [(Uri("urn:default"), "t", Unprefixed, "<t>", False), (Uri("urn:prefixed"), "t", Prefix("p"), "<p:t/>", True), (NoNamespace, "t", Unprefixed, "<t/>", True), (Uri("urn:default"), "t", Unprefixed, "<t/>", True)]
}
