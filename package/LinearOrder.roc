## Stable ordering for internal byte offsets, indices and integer keys.
LinearOrder :: [].{

	## Keep ties in input order. Most parser intervals already arrive in order.
	by_key : List(a), (a -> U64) -> List(a)
	by_key = |items, key| {
		first = items.first() ?? return items
		var $previous = 0.U64
		var $maximum = 0.U64
		var $ordered = True
		for item in items {
			value = key(item)
			if value < $previous {
				$ordered = False
			}
			if value > $maximum {
				$maximum = value
			}
			$previous = value
		}
		if $ordered {
			return items
		}

		# Least significant byte first. Each pass preserves the order of
		# smaller digits, and a U64 takes at most eight passes.
		var $result = items
		var $divisor = 1.U64
		while True {
			divisor = $divisor
			var $counts = List.repeat(0.U64, 256)
			for item in $result {
				digit = (key(item) // divisor) % 256
				$counts = $counts.update(digit, |count| count + 1) ?? crash "invalid radix digit"
			}
			var $offset = 0.U64
			var $positions = List.with_capacity(256)
			for count in $counts {
				$positions = $positions.append($offset)
				$offset = $offset + count
			}
			var $out = List.repeat(first, $result.len())
			for item in $result {
				digit = (key(item) // divisor) % 256
				index = $positions.get(digit) ?? crash "invalid radix digit"
				$out = $out.set(index, item) ?? crash "invalid radix offset"
				$positions = $positions.set(digit, index + 1) ?? crash "invalid radix digit"
			}
			$result = $out
			if $maximum // divisor < 256 {
				break
			}
			$divisor = divisor * 256
		}
		$result
	}
}

expect LinearOrder.by_key([], |n| n) == []
expect LinearOrder.by_key([0, 0, 19, U64.highest], |n| n) == [0, 0, 19, U64.highest]
expect {
	keys = [U64.highest, 256, 1, 0, 65536, 255, 4294967296, 256, 1, 65535, 0, U64.highest]
	input = keys.map_with_index(|key, index| { key, index })
	LinearOrder.by_key(input, |item| item.key).map(|item| item.index) == [3, 10, 2, 8, 5, 1, 7, 9, 4, 6, 0, 11]
}
