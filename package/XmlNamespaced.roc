import XmlCore
import XmlNsCore
import XmlParseProps
import Diagnostic

## Namespace-resolved XML documents and incremental reading.
XmlNamespaced := { declaration : Try(XmlCore.Declaration, [Missing]), root : XmlNsCore.Node }.{

	## Compare declarations and trees, including prefixes and bindings.
	is_eq : _

	## Hash the declaration and namespace-resolved tree.
	to_hash : _

	## An explicit namespace URI or no namespace.
	Namespace : XmlNsCore.Namespace

	## The resolved namespace, local name and original prefix.
	Name : XmlNsCore.Name

	## A default or prefixed namespace declaration on an element.
	Binding : XmlNsCore.Binding

	## A resolved attribute and decoded value. Namespace declarations are stored separately.
	Attribute : XmlNsCore.Attribute

	## A text node or element with its declarations, attributes and children.
	Node : XmlNsCore.Node

	## The namespace rule broken by a name, binding or duplicate attribute.
	Problem : XmlNsCore.Problem

	## A namespace failure and the location of the affected start tag.
	NamespaceProblem : XmlNsCore.NamespaceProblem

	## A well-formedness or namespace error in a complete input string.
	ReadError : XmlNsCore.ReadError

	## An XML or namespace failure in the original byte stream.
	StreamError : XmlNsCore.StreamError

	## A resolved start tag, end tag or decoded text.
	Event : XmlNsCore.Event

	## A pull reader that resolves prefixes as it enters and leaves elements.
	Reader : XmlNsCore.Reader

	## An expanded attribute and its authored byte range, including namespace declarations.
	SourceAttribute : XmlNsCore.SourceAttribute

	## A lexical event with expanded names and ordered attribute ranges.
	SourceEvent : XmlNsCore.SourceEvent

	## Opaque state carried by the namespace-aware XML decoder.
	DecoderState : XmlNsCore.DecoderState

	## A UTF-8 chunk decoder that emits namespace-resolved events.
	Decoder : XmlNsCore.Decoder

	## The reader's current location and optional XML declaration.
	Metadata : XmlCore.Metadata

	## Choose unbounded parsing or explicit reader limits.
	Props : XmlParseProps

	## Choose a declaration, prefixes and attribute order. Defaults preserve input prefixes and attribute order.
	WriteProps : XmlNsCore.WriteProps

	## A name, binding, character or duplicate attribute that prevents XML 1.0 output.
	EncodeProblem : XmlNsCore.EncodeProblem

	## Keep attribute order or sort stably by a string key such as `SortedBy(|name| name.local)`.
	AttributeOrder : XmlNsCore.AttributeOrder

	## Parse a complete document, resolving each name with its in-scope bindings.
	parse_str : Str, Props -> Try(XmlNamespaced, ReadError)
	parse_str = |source, props| {
		result = match props.limits {
			Unbounded => XmlNsCore.parse_str(source)
			Bounded(limits) => XmlNsCore.parse(source, limits)
		}
		result.map_ok(|doc| XmlNamespaced.{ declaration: doc.declaration, root: doc.root })
	}

	## Open a bounded reader before the root. Namespace checks always apply.
	reader : Str, XmlCore.ReaderProps -> Try(Reader, ReadError)
	reader = XmlNsCore.reader

	## Read byte chunks with the supplied text, token and context limits.
	decoder : XmlCore.StreamProps -> Decoder
	decoder = XmlNsCore.decoder

	## Fold lexical events with resolved names without constructing a tree.
	fold_source : _
	fold_source = XmlNsCore.fold_source

	## Write XML 1.0 as UTF-8 bytes, escaping attribute values and text.
	encode : XmlNamespaced, WriteProps -> Try(List(U8), [Unrenderable(Diagnostic(EncodeProblem))])
	encode = |doc, props| XmlNsCore.encode(XmlNsCore.{ declaration: doc.declaration, root: doc.root }, props)

	## The URI permanently bound to the `xml` prefix.
	xml_namespace : Str
	xml_namespace = XmlNsCore.xml_namespace

	## The reserved namespace URI for namespace declarations.
	xmlns_namespace : Str
	xmlns_namespace = XmlNsCore.xmlns_namespace
}
