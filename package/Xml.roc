import XmlNamespaced
import XmlParseProps
import Diagnostic
import XmlCore
import XmlNsCore
import Parser

## XML documents, readers and resolved namespace values.
Xml := { declaration : Try(XmlCore.Declaration, [Missing]), root : XmlCore.Node }.{

	## Compare the declaration and the complete ordered tree.
	is_eq : _

	## Hash the declaration and root for use in dictionaries and sets.
	to_hash : _

	## XML documents with namespace-resolved names.
	Namespaced : XmlNamespaced

	## Choose which declaration checks to apply during validation.
	Lints : XmlCore.Lints

	## Supply XML text, an optional source name and lint settings.
	ValidationProps : XmlCore.ValidationProps

	## An attribute name as written and its decoded value.
	Attribute : XmlCore.Attribute

	## The declared encoding. UTF-8 is recognised case-insensitively.
	TextEncoding : XmlCore.TextEncoding

	## The XML version and optional encoding declaration.
	Declaration : XmlCore.Declaration

	## The numeric major and minor parts of an XML version.
	Version : XmlCore.Version

	## An element with ordered attributes and children, or decoded character data.
	Node : XmlCore.Node

	## The malformed or unsupported construct, lint violation or exceeded resource limit.
	Problem : XmlCore.Problem

	## The part of an unfinished document that was being read at EOF.
	Construct : XmlCore.Construct

	## The XML problem and its source location and path when available.
	Error : XmlCore.Error

	## Set depth, element and per-element attribute limits for a reader.
	ReaderProps : XmlCore.ReaderProps

	## Whole-document parsing is unbounded by default. Supply `Bounded` to apply reader limits.
	Props : XmlParseProps

	## The resource whose bound the reader or decoder exceeded.
	Limit : XmlCore.Limit

	## An `InvalidXml` diagnostic returned when reading cannot continue.
	ReadError : XmlCore.ReadError

	## Set document limits and byte budgets for tokens, text fragments and retained context.
	StreamProps : XmlCore.StreamProps

	## A decoding failure with its position in the original byte stream.
	StreamError : XmlCore.StreamError

	## The current location and the optional XML declaration.
	Metadata : XmlCore.Metadata

	## Opaque state carried by the XML event decoder.
	DecoderState : XmlCore.DecoderState

	## An incremental reader that turns UTF-8 chunks into XML events.
	Decoder : XmlCore.Decoder

	## Read XML from byte chunks. Long text can span multiple events.
	decoder : _
	decoder = XmlCore.decoder

	## A half-open byte range in the authored document.
	SourceSpan : XmlCore.SourceSpan

	## A start tag and its attribute ranges. An empty tag has no matching source end event.
	SourceStart : XmlCore.SourceStart

	## A lexical event that preserves comments, CDATA boundaries and processing instructions.
	SourceEvent : XmlCore.SourceEvent

	## Fold lexical events without building a tree. Callback rejection reports the event's location.
	fold_source : _
	fold_source = XmlCore.fold_source

	## A start tag, decoded text or end tag. Empty elements emit both start and end.
	Event : XmlCore.Event

	## A pull reader over one complete source string. Call `next` until it returns `Done`.
	Reader : XmlCore.Reader

	## Open a bounded XML reader without constructing the full tree.
	reader : _
	reader = XmlCore.reader

	## Parse complete XML with explicit resource limits.
	parse_str : Str, Props -> Try(Xml, ReadError)
	parse_str = |source, props| {
		result = match props.limits {
			Unbounded => XmlCore.parse_str(source)
			Bounded(limits) => XmlCore.parse(source, limits)
		}
		result.map_ok(|doc| Xml.{ declaration: doc.declaration, root: doc.root })
	}

	## Construct an XML parser for composition.
	parser : {} -> Parser(Parser.Utf8.Bytes, Xml, Problem)
	parser = |_| XmlCore.parser.map(|doc| Xml.{ declaration: doc.declaration, root: doc.root })

	## Check source with quotation lint rules using typed native diagnostics.
	validate : ValidationProps -> Try(Xml, [InvalidXml(Error)])
	validate = |props| XmlCore.validate(props).map_ok(|doc| Xml.{ declaration: doc.declaration, root: doc.root })

	## Validate a quoted XML literal with the default lint settings.
	from_quote : Str -> Try(Xml, [BadQuotedBytes(Str)])
	from_quote = |source| XmlCore.from_quote(source).map_ok(|doc| Xml.{ declaration: doc.declaration, root: doc.root })
}
