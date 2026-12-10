package ffi

func ParseDigitImpl[F any](left func(any) F, right func(any) F, text string) F {
	if len(text) == 1 && text[0] >= '0' && text[0] <= '9' {
		return right(int(text[0] - '0'))
	}
	return left("not a digit: " + text)
}

func LookupImpl[F any](nothing F, just func(any) F, index int, items []string) F {
	if index < 0 || index >= len(items) {
		return nothing
	}
	return just(items[index])
}

func FirstOfImpl[F any](first func(F) any, second func(F) any, pairs []F) string {
	if len(pairs) == 0 {
		return ""
	}
	return first(pairs[0]).(string)
}
