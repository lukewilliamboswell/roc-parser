import MarkupDiagnosticOwnership
import MarkupValidation
import InitialNewline
import ExpandedName
import MarkupCore
import MarkupContext
import MarkupTemplate
import MarkupFacts
import XmlNsCore

## Shared markup identities, source trees, contexts and templates.
Markup :: [].{

	## A reusable parent context for checking child elements and text as you construct a tree.
	Context : MarkupContext.Context

	## Checked interpolation plans for text and whole attribute values.
	Template :: [].{

		## The static segments, parsed structure and allowed slots before binding.
		Plan : MarkupTemplate.Plan

		## A plan paired with one value of type `a` per slot.
		Bound(a) : MarkupTemplate.Bound(a)

		## The index, byte range, target and expected grammar of a single interpolation.
		Slot : MarkupTemplate.Slot
	}

	## Why a child or text value is invalid in the current parent context.
	ContextProblem : MarkupContext.Problem

	## Seed an authoring context with a parent name and optional attributes, syntax and scripting mode.
	ContextProps : MarkupContext.ContextProps

	## Supply a child name and any attributes that affect placement.
	ContextChildProps : MarkupContext.ContextChildProps

	## Choose XML or HTML rules for names and tree construction.
	Syntax : MarkupCore.Syntax

	## A half-open byte range in the original source.
	Span : MarkupCore.Span

	## One lexical region, including its kind and byte range.
	Token : MarkupCore.Token

	## The original bytes and the tokens that partition them.
	Source : MarkupCore.Source

	## The value constraint used to check an attribute or interpolation slot.
	ValueGrammar : MarkupCore.ValueGrammar

	## A named grammar for attribute values or text.
	ValueLanguage : MarkupCore.ValueLanguage

	## A tree repair that exact HTML parsing would forbid.
	StructureReason : MarkupCore.StructureReason

	## The constraint on an element's children or its enclosing parent.
	ChildGrammar : MarkupCore.ChildGrammar

	## Why a source, tree or template cannot be processed by this operation.
	UnsupportedReason : MarkupCore.UnsupportedReason

	## The element, text or fragment found where a particular document root was required.
	ActualRoot : MarkupCore.ActualRoot

	## The parser or template budget exceeded by the operation.
	Resource : MarkupCore.Resource

	## Why a hole cannot be placed at the given position.
	InterpolationProblem : MarkupCore.InterpolationProblem

	## The syntax, structure, validation, template or resource failure.
	Problem : MarkupCore.Problem

	## A markup problem with its source coordinates and logical path when available.
	Error : MarkupCore.Error

	## Configure validation and resource limits. XML syntax and strict recovery are the defaults.
	Props : MarkupCore.Props

	## Track whether the next HTML token can lose an initial line feed.
	InitialNewlineState : InitialNewline

	## Characters, a comment or another token presented to the initial line feed check.
	InitialNewlineToken : InitialNewline.Token

	## An expanded name with an explicit namespace, local spelling and optional prefix.
	Name : ExpandedName

	## The namespace, spelling and element or attribute context for constructing a name.
	NameProps : ExpandedName.QualifiedProps

	## The attribute to check against an element's vocabulary.
	AttributeProps : ExpandedName.AttributeProps

	## The scripting mode used to determine HTML text behaviour.
	NameTextProps : ExpandedName.TextProps

	## An expanded attribute name, decoded value and authored byte range.
	Attribute : MarkupCore.Attribute

	## The source span, implied insertion point or clone source of a tree node.
	Origin : MarkupCore.Origin

	## One tree entry with its attributes, child indices and origin.
	Node : MarkupCore.Node

	## An indexed node list and its document or fragment roots in order.
	Tree : MarkupCore.Tree

	## The original source, decoded tree and any recovery diagnostics.
	Parsed : MarkupCore.Parsed

	## Validate all names, attribute values and child models in a supplied tree.
	## Unavailable template values can only be skipped by internal slot parsing.
	validate_tree : Parsed, Props -> Try(Parsed, [InvalidMarkup(Error)])
	validate_tree = |parsed, props| MarkupValidation.check(parsed, props, []).map_err(MarkupDiagnosticOwnership.failure)

	## Parse one complete XML document while retaining the source and expanded names.
	parse_xml : _
	parse_xml = MarkupCore.parse_xml

	## Parse XML roots in a supplied default namespace. Local declarations take precedence.
	parse_xml_fragment : _
	parse_xml_fragment = MarkupCore.parse_xml_fragment

	## Whether the text consists entirely of ASCII markup whitespace, including form feed.
	whitespace : _
	whitespace = MarkupCore.whitespace

	## The namespace URI for HTML elements.
	html_namespace : Str
	html_namespace = MarkupCore.html_namespace

	## The namespace URI for SVG elements.
	svg_namespace : Str
	svg_namespace = MarkupCore.svg_namespace

	## The namespace URI for MathML elements.
	mathml_namespace : Str
	mathml_namespace = MarkupCore.mathml_namespace

	## Canonical element spellings for a built-in namespace.
	element_names : XmlNsCore.Namespace -> List(Str)
	element_names = MarkupFacts.element_names

	## Canonical spellings of the supported ARIA attributes.
	aria_attribute_names : List(Str)
	aria_attribute_names = MarkupFacts.aria_attribute_names
}

## Public validation checks every concrete attribute value.
expect {
	parsed = Markup.parse_xml_fragment("<path d='L0 0'/>", Markup.svg_namespace, {})?
	match Markup.validate_tree(parsed, {}) {
		Err(InvalidMarkup(error)) => match error.problem {
			InvalidValue(_) => True
			_ => False
		}
		Ok(_) => False
	}
}
