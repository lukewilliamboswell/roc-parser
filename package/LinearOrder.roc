## Stable radix ordering for byte sequences, offsets and integer keys.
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
		# Swap buffers after each pass. Once the first input is consumed, its
		# storage can hold the next permutation, even for large records.
		var $out = List.repeat(first, items.len())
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
			for item in $result {
				digit = (key(item) // divisor) % 256
				index = $positions.get(digit) ?? crash "invalid radix digit"
				$out = $out.set(index, item) ?? crash "invalid radix offset"
				$positions = $positions.set(digit, index + 1) ?? crash "invalid radix digit"
			}
			previous = $result
			$result = $out
			$out = previous
			if $maximum // divisor < 256 {
				break
			}
			$divisor = divisor * 256
		}
		$result
	}

	## Stable lexicographic order, including empty keys and embedded zero bytes.
	## Each partition examines only the next byte of the remaining keys.
	by_bytes : List(a), (a -> List(U8)) -> List(a)
	by_bytes = |items, key| {
		if items.len() < 2 {
			return items
		}
		keys = items.map(key)
		var $order = items.map_with_index(|_, index| index)
		var $scratch = List.repeat(0.U64, items.len())
		# Reuse the bucket tables for all partitions. Only occupied buckets
		# need a new write position and a reset before the next partition.
		var $counts = List.repeat(0.U64, 257)
		var $positions = List.repeat(0.U64, 257)
		var $pending = [{ start: 0.U64, end: items.len(), depth: 0.U64 }]
		while !$pending.is_empty() {
			{ start, end, depth } = $pending.last() ?? crash "missing radix range"
			$pending = $pending.drop_last(1)

			# Stop at the first distinguishing byte. Scanning ahead along
			# pairs of long keys could revisit their suffixes in later groups.
			var $shared = depth
			while True {
				first = next_digit(bytes_at(keys, $order, start), $shared)
				var $probe = start + 1
				while $probe < end and next_digit(bytes_at(keys, $order, $probe), $shared) == first {
					$probe = $probe + 1
				}
				if $probe != end or first == 0 {
					break
				}
				$shared = $shared + 1
			}

			# Bucket zero ends the key. Bytes 0 through 255 use buckets 1 through 256.
			var $low = 256.U64
			var $high = 0.U64
			var $cursor = start
			while $cursor < end {
				digit = next_digit(bytes_at(keys, $order, $cursor), $shared)
				$counts = $counts.update(digit, |count| count + 1) ?? crash "invalid byte bucket"
				$low = U64.min($low, digit)
				$high = U64.max($high, digit)
				$cursor = $cursor + 1
			}
			var $base = start
			var $bucket = $low
			while $bucket <= $high {
				count = $counts.get($bucket) ?? crash "invalid byte bucket"
				if count > 0 {
					if count > 1 and $bucket != 0 {
						$pending = $pending.append({ start: $base, end: $base + count, depth: $shared + 1 })
					}
					$positions = $positions.set($bucket, $base) ?? crash "invalid byte bucket"
					$counts = $counts.set($bucket, 0) ?? crash "invalid byte bucket"
					$base = $base + count
				}
				$bucket = $bucket + 1
			}

			$cursor = start
			while $cursor < end {
				original = $order.get($cursor) ?? crash "invalid item index"
				digit = next_digit(bytes_at(keys, $order, $cursor), $shared)
				position = $positions.get(digit) ?? crash "invalid byte bucket"
				$scratch = $scratch.set(position, original) ?? crash "invalid byte offset"
				$positions = $positions.set(digit, position + 1) ?? crash "invalid byte bucket"
				$cursor = $cursor + 1
			}
			$cursor = start
			while $cursor < end {
				sorted = $scratch.get($cursor) ?? crash "invalid byte offset"
				$order = $order.set($cursor, sorted) ?? crash "invalid item index"
				$cursor = $cursor + 1
			}
		}
		$order.map(|index| items.get(index) ?? crash "invalid item index")
	}

}

expect LinearOrder.by_key([], |n| n) == []
expect LinearOrder.by_key([0, 0, 19, U64.highest], |n| n) == [0, 0, 19, U64.highest]
expect {
	keys = [U64.highest, 256, 1, 0, 65536, 255, 4294967296, 256, 1, 65535, 0, U64.highest]
	input = keys.map_with_index(|key, index| { key, index })
	LinearOrder.by_key(input, |item| item.key).map(|item| item.index) == [3, 10, 2, 8, 5, 1, 7, 9, 4, 6, 0, 11]
}

bytes_at : List(List(U8)), List(U64), U64 -> List(U8)
bytes_at = |keys, order, position| {
	index = order.get(position) ?? crash "invalid permutation position"
	keys.get(index) ?? crash "invalid byte key"
}

next_digit : List(U8), U64 -> U64
next_digit = |bytes, depth| match bytes.get(depth) {
	Err(_) => 0
	Ok(byte) => byte.to_u64() + 1
}

expect LinearOrder.by_bytes([], Str.to_utf8) == []
expect LinearOrder.by_bytes([""], Str.to_utf8) == [""]
expect {
	keys = [[255.U8], [0], [0, 255], [0, 0], [], [128], [], [0], [0, 255, 1]]
	indexed = keys.map_with_index(|key, index| { key, index })
	LinearOrder.by_bytes(indexed, |item| item.key).map(|item| item.index) == [4, 6, 1, 7, 3, 2, 8, 5, 0]
}

expect {
	prefix = List.repeat(19.U8, 16_384)
	LinearOrder.by_bytes([prefix.append(255), prefix, prefix.append(0), prefix], |bytes| bytes) == [prefix, prefix, prefix.append(0), prefix.append(255)]
}

# The generation order is lexicographic. Reversing each distinct key pair
# as a unit keeps duplicate payloads in the expected stable order.
expect {
	var $keys = [[]]
	for first in [0.U8, 1, 127, 128, 254, 255] {
		$keys = $keys.append([first])
		for second in [0.U8, 7, 255] {
			$keys = $keys.append([first, second])
			for third in [0.U8, 15, 255] {
				$keys = $keys.append([first, second, third])
			}
		}
	}
	pairs = |key| [{ key, label: First }, { key, label: Second }]
	expected = $keys.map(pairs).join()
	keys = $keys
	shuffled = keys.map_with_index(|_, index| pairs(keys.get(keys.len() - index - 1) ?? [])).join()
	LinearOrder.by_bytes(shuffled, |item| item.key) == expected
}
