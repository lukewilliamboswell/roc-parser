## Size parser buffers from the density of entries already read.
InputCapacity :: [].{

	## Grow only full, established buffers. A short prefix can give a poor
	## estimate for uneven input, so request at most four times the current
	## capacity. Leave smaller increases to the usual geometric growth.
	grow : List(a), U64, U64, U64 -> List(a)
	grow = |items, consumed, total, limit| {
		count = items.len()
		if count < 32 or count != items.capacity() or consumed == 0 or consumed >= total or count >= limit {
			return items
		}
		remaining = (total - consumed).to_u128() * count.to_u128() // consumed.to_u128()
		extra = U64.min(limit - count, U128.min(remaining, 3 * count.to_u128()).to_u64_try() ?? U64.highest)
		if extra >= count {
			items.reserve(extra)
		} else items
	}

	## A wide subtree can leave a much larger scratch buffer than the
	## finished root needs. Keep modest spare capacity to avoid a copy.
	finish : List(a) -> List(a)
	finish = |items| if (items.capacity() - items.len() > items.len() // 4) items.release_excess_capacity() else items
}
