import parser.Parser
import star.Fuzz
import star.Star
import parser.Html
import MarkupCheck

## Arbitrary UTF-8 markup must terminate, retain its exact source, and return
## valid tree edges and bounded source locations. Named allocation observation
## supplies local performance evidence without accepting a baseline in CI.
test! : List(U8) => Fuzz.Outcome
test! = |bytes| {
	input = match Str.from_utf8(bytes) {
		Ok(text) => text
		Err(_) => return Fuzz.reject
	}
	measured = Star.measure!("parse", || Html.parse_fragment(input, { recovery: Browser, allow_unknown_elements: True, allow_unknown_attributes: True, check_values: False }))
	match measured.value {
		Ok(value) => MarkupCheck.check(value.parsed, input)
		Err(InvalidMarkup(error)) => {
			if source_position(error.location).line == 0 or source_position(error.location).column == 0 {
				crash "error location is not one-based"
			}
		}
	}
	# Authored spelling is independent of recovery and leaves canonical DOMs
	# untouched. Keep these checks outside the default allocation observation.
	options : Html.Props
	options = { recovery: Browser, allow_unknown_elements: True, allow_unknown_attributes: True, check_values: False }
	ordinary = Html.parse_source(input, { mode: Fragment, options })
	strict = Html.parse_source(input, { mode: Fragment, options: { ..options, strict_foreign_spelling: True } })
	match strict {
		Ok(parsed) => if ordinary != Ok(parsed) {
			crash "canonical foreign spelling changed the parsed source/tree"
		}
		Err(InvalidMarkup(error)) => match error.problem {
			NonCanonicalName(detail) => {
				if ordinary.is_err() or detail.span.start >= detail.span.end or detail.span.end > bytes.len() {
					crash "foreign spelling displaced syntax/limits or has an invalid name span"
				}
				authored = bytes.sublist({ start: detail.span.start, len: detail.span.end - detail.span.start })
				if authored != detail.authored.to_utf8() or detail.authored == detail.expected {
					crash "foreign spelling does not witness the exact authored name bytes"
				}
			}
			_ => if strict != ordinary {
				crash "foreign spelling changed syntax/resource rejection precedence"
			}
		}
	}
	Fuzz.keep
}

property_target = Fuzz.target_with!({ name: "html-raw", generator: Fuzz.raw_bytes, test!, show: |bytes| Str.inspect(Str.from_utf8(bytes)), examples: [] })

source_position : Parser.Location -> { line : U64, column : U64 }
source_position = |location| match location {
	Text(at) => { line: at.line, column: at.column }
	LineColumn(at) => at
	_ => crash "expected retained source coordinates"
}

HtmlRawProperty :: [].{
	target = property_target
}
