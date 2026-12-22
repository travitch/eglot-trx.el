// Copyright 2026 The Demo Authors.

// Package demo is a fixture of the eglot-trx tests.
package demo

import (
	"fmt"
	"strings"
)

// Person is someone to greet.
type Person struct {
	Name string
	Age  int
}

// Greet returns the greeting of p to name.
func (p *Person) Greet(name string) string {
	var b strings.Builder
	b.WriteString(fmt.Sprintf("%s greets %s", p.Name, name))
	return b.String()
}

// count counts up to limit, but no further than 3.
func count(limit int) int {
	n := 0
outer:
	for i := 0; i < limit; i++ {
		if i > 2 {
			break outer
		}
		n++
	}
	return n
}

// Use is documented at https://go.dev/doc/effective_go.
func Use() int {
	return count(10)
}
