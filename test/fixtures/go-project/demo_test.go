package demo

import "testing"

func TestGreet(t *testing.T) {
	p := &Person{Name: "Ann"}
	if got := p.Greet("Bob"); got != "Ann greets Bob" {
		t.Errorf("got %q", got)
	}
}

func BenchmarkGreet(b *testing.B) {
	p := &Person{Name: "Ann"}
	for range b.N {
		p.Greet("Bob")
	}
}

func helper() {}
