app [target] {
	parser: "../package/main.roc",
	star: platform "../../roc-fuzz/platform/main.roc",
}
import star.Star
import OfxRawProperty
import OfxStreamProperty
import OfxRoundtripProperty
import OfxMalformedProperty
import OfxCeilingsProperty
import QifRawProperty
import QifStreamProperty
import QifRoundtripProperty
import QifMalformedProperty
import QifCeilingsProperty
import StreamContractProperty
import StreamCeilingsProperty
import CsvProperty
import CsvRawProperty
import CsvRoundtripProperty
import CsvDecodeProperty
import CsvStreamRawProperty
import CsvStreamCeilingsProperty

target = Star.suite([
	OfxRawProperty.target,
	OfxStreamProperty.target,
	OfxRoundtripProperty.target,
	OfxMalformedProperty.target,
	OfxCeilingsProperty.target,
	QifRawProperty.target,
	QifStreamProperty.target,
	QifRoundtripProperty.target,
	QifMalformedProperty.target,
	QifCeilingsProperty.target,
	StreamContractProperty.target,
	StreamCeilingsProperty.target,
	CsvProperty.target,
	CsvRawProperty.target,
	CsvRoundtripProperty.target,
	CsvDecodeProperty.target,
	CsvStreamRawProperty.target,
	CsvStreamCeilingsProperty.target,
])
