package parser

import "strings"

// suggest returns the candidate closest to word, for "did you mean" hints.
// A candidate that differs only in casing always matches. Otherwise the edit
// distance, counting a swap of two adjacent characters as one edit, must be
// at most 1 for words of up to five characters and at most 2 for longer
// ones. Ties go to the earlier candidate.
func suggest(word string, candidates []string) (string, bool) {
	for _, c := range candidates {
		if strings.EqualFold(word, c) {
			return c, true
		}
	}
	limit := 1
	if len(word) > 5 {
		limit = 2
	}
	best, bestDist := "", limit+1
	for _, c := range candidates {
		if d := editDistance(strings.ToLower(word), strings.ToLower(c)); d < bestDist {
			best, bestDist = c, d
		}
	}
	return best, bestDist <= limit
}

// editDistance returns the optimal string alignment distance between a and
// b, in bytes. Insertions, deletions, substitutions and adjacent
// transpositions each cost one.
func editDistance(a, b string) int {
	// Three rolling rows, the two previous ones are needed for transpositions.
	prev2 := make([]int, len(b)+1)
	prev := make([]int, len(b)+1)
	cur := make([]int, len(b)+1)
	for j := range prev {
		prev[j] = j
	}
	for i := 1; i <= len(a); i++ {
		cur[0] = i
		for j := 1; j <= len(b); j++ {
			cost := 1
			if a[i-1] == b[j-1] {
				cost = 0
			}
			cur[j] = min(prev[j]+1, cur[j-1]+1, prev[j-1]+cost)
			if i > 1 && j > 1 && a[i-1] == b[j-2] && a[i-2] == b[j-1] {
				cur[j] = min(cur[j], prev2[j-2]+1)
			}
		}
		prev2, prev, cur = prev, cur, prev2
	}
	return prev[len(b)]
}
