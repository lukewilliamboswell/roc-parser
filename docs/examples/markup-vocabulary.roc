app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	parser: "../../package/main.roc",
}

import cli.Stdout
import parser.Html
import parser.Markup
# tag::names[]
svg_candidates = Markup.element_names(Uri(Markup.svg_namespace))

suggestion = svg_candidates.find_first(|name| name.with_ascii_lowercased() == "lineargradient") ?? "none"

aria_candidates = Markup.aria_attribute_names

# end::names[]

# tag::newline[]
html_name : Str -> Markup.Name
html_name = |local| { namespace: Uri(Markup.html_namespace), prefix: Unprefixed, local }

# These sample values contain no markup requiring escaping.
# Use the state after the tokens the serializer actually emitted.
protect_text = |state, value| if state.step(Characters(value)).action == Skipped {
	"\n${value}"
} else value

desired = "\nvalue"

pre_text = protect_text((html_name("pre")).initial_newline(), desired)

textarea_text = protect_text((html_name("textarea")).initial_newline(), desired)

after_comment = ((html_name("pre")).initial_newline()).step(Comment)

comment_text = protect_text(after_comment.state, desired)

empty_binding = ((html_name("pre")).initial_newline()).step(Characters(""))

# end::newline[]

text_content : Str -> Try(Str, [InvalidMarkup(Markup.Error)])
text_content = |source| Html.parse_fragment(source, {}).map_ok(
	|fragment| fragment.parsed.tree.nodes.fold(
		"",
		|text, node| match node.kind {
			Text(value) => "${text}${value}"
			_ => text
		},
	),
)

main! = |_args| {
	Stdout.line!("SVG candidate: ${suggestion}")?
	Stdout.line!("HTML candidates include selectedcontent: ${Str.inspect(Markup.element_names(Uri(Markup.html_namespace)).contains("selectedcontent"))}")?
	Stdout.line!("ARIA candidates include aria-label: ${Str.inspect(aria_candidates.contains("aria-label"))}")?
	Stdout.line!("pre LF protected: ${Str.inspect(text_content("<pre>${pre_text}</pre>") == Ok(desired))}")?
	Stdout.line!("textarea LF protected: ${Str.inspect(text_content("<textarea>${textarea_text}</textarea>") == Ok(desired))}")?
	Stdout.line!("pre comment keeps LF: ${Str.inspect(text_content("<pre><!-- marker -->${comment_text}</pre>") == Ok(desired))}")?
	Stdout.line!("Empty binding keeps LF pending: ${Str.inspect(empty_binding.state.is_pending())}")?
	Stdout.line!("RCDATA comment spelling is text: ${Str.inspect(text_content("<textarea><!-- marker -->\nvalue</textarea>") == Ok("<!-- marker -->\nvalue"))}")?
	Ok({})
}

## Preserve SVG capitalisation in suggestions.
expect suggestion == "linearGradient"

## Only pending line feeds need protection.
expect pre_text == "\n\nvalue" and textarea_text == "\n\nvalue" and comment_text == "\nvalue"

## Preserve the leading line feed in preformatted text.
expect text_content("<pre>${pre_text}</pre>")? == desired

## Preserve the leading line feed in a textarea.
expect text_content("<textarea>${textarea_text}</textarea>")? == desired

## A preceding comment consumes the initial newline state.
expect text_content("<pre><!-- marker -->${comment_text}</pre>")? == desired

## A textarea treats comment syntax as text.
expect text_content("<textarea><!-- marker -->\nvalue</textarea>")? == "<!-- marker -->\nvalue"

## Fragment context alone preserves the first line feed.
expect {
	Html.parse_fragment("\nvalue", { context_element: "textarea" }).map_ok(|fragment| fragment.parsed.tree.nodes.any(|node| node.kind == Text("\nvalue"))) == Ok(True)
}
