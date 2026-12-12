app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	parser: "../../package/main.roc",
}

import cli.Stdout
import parser.Svg
import parser.MathML
import parser.Html
import parser.Markup
# tag::literals[]
fraction : MathML.Fragment
fraction = "<mfrac><mn>1</mn><mn>2</mn></mfrac>"

panel : Html.Fragment
panel = "<section hidden='until-found'><p>Find this panel</p></section>"

cx = "42"

caption = "<path/> stays text"

drawing : Svg.Template(Str)
drawing =
	\\<svg viewBox="0 0 100 100">
	\\  <circle cx="${cx}" cy="50" r="4" />
	\\  <text>${caption}</text>
	\\</svg>

# end::literals[]

# The consumer stores resolved names and bound text separately.
ConsumerNode := [
	Element(
		{
			namespace : Str,
			local : Str,
			attributes : List({ local : Str, value : Str }),
			children : List(ConsumerNode),
		},
	),
	Text(Str),
]

# tag::lower[]
Target : [TextSlot({ node : U64 }), AttributeSlot({ node : U64, attribute : U64 })]

Drawing : { tree : Markup.Tree, replacements : Dict(Target, Str) }

resolve : Markup.Template.Bound(Str) -> Drawing
resolve = |bound| {
	plan = bound.metadata().plan.metadata()
	var $replacements = Dict.empty()
	for slot in plan.slots {
		value = bound.binding(slot.index) ?? crash "resolve: missing value in a checked template"
		$replacements = $replacements.insert(slot.target, value)
	}
	{ tree: plan.parsed.tree, replacements: $replacements }
}

lower : Drawing, U64 -> ConsumerNode
lower = |drawing_data, index| {
	node = drawing_data.tree.nodes.get(index) ?? crash "lower: invalid node index in a checked template"
	match node.kind {
		Text(text) => Text(drawing_data.replacements.get(TextSlot({ node: index })) ?? text)
		Element(name) => {
			attrs = node.attributes.map_with_index(
				|attr, attribute| {
					target = AttributeSlot({ node: index, attribute })
					{ local: attr.name.local, value: drawing_data.replacements.get(target) ?? attr.value }
				},
			)
			namespace = match name.namespace {
				Uri(uri) => uri
				NoNamespace => ""
			}
			Element({
				namespace,
				local: name.local,
				attributes: attrs,
				children: node.children.map(|child| lower(drawing_data, child)),
			})
		}
		_ => Text("")
	}
}

# end::lower[]

text_parts : ConsumerNode, List(Str) -> List(Str)
text_parts = |node, pieces| match node {
	Text(value) => pieces.append(value)
	Element(element) => element.children.fold(pieces, |acc, child| text_parts(child, acc))
}

main! = |_args| {
	data = resolve(drawing.bound)
	consumer = lower(data, data.tree.roots.first()?)
	svg = match consumer {
		Element(root) => root
		Text(_) => return Err(ExpectedSvg)
	}
	Stdout.line!("SVG: ${svg.local} in ${svg.namespace}")?
	circle = svg.children.find_first(
		|node| match node {
			Element({ local: "circle", .. }) => True
			_ => False
		},
	)?
	circle_info = match circle {
		Element(element) => element
		Text(_) => crash "main!: circle lookup returned text"
	}
	cx_attr = circle_info.attributes.find_first(|a| a.local == "cx")?
	Stdout.line!("Bound cx: ${cx_attr.value}")?
	Stdout.line!("Caption: ${Str.join_with(text_parts(consumer, []), "").trim()}")?
	Stdout.line!("MathML fraction: ${Str.inspect(fraction.single_element().is_ok())}")?
	Stdout.line!("HTML panel: ${Str.inspect(panel.single_element().is_ok())}")?
	Ok({})
}

## Values preserve the order and spelling of the two interpolations.
expect drawing.bound.metadata().values == ["42", "<path/> stays text"]

## The attribute and text substitutions target distinct positions.
expect resolve(drawing.bound).replacements.len() == 2

## Parsing preserves the exact bytes of the source fragment.
expect {
	original = "<path pathLength='2'/>\r\n"
	Svg.parse_fragment(original, {})?.parsed.source.bytes == original.to_utf8()
}
