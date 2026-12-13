package source

import "testing"

func TestPosString(t *testing.T) {
	tests := []struct {
		p    Pos
		want string
	}{
		{Pos{}, ""},
		{Pos{File: "a.rc"}, "a.rc"},
		{Pos{File: "a.rc", Line: 3}, "a.rc:3"},
		{Pos{File: "a.rc", Line: 3, Col: 9}, "a.rc:3:9"},
	}
	for _, tt := range tests {
		if got := tt.p.String(); got != tt.want {
			t.Errorf("%#v.String() = %q, want %q", tt.p, got, tt.want)
		}
	}
}

func TestPosCompare(t *testing.T) {
	tests := []struct {
		a, b Pos
		want int
	}{
		{Pos{"a.rc", 1, 1}, Pos{"a.rc", 1, 1}, 0},
		{Pos{"a.rc", 9, 9}, Pos{"b.rc", 1, 1}, -1},
		{Pos{"a.rc", 2, 1}, Pos{"a.rc", 1, 9}, 1},
		{Pos{"a.rc", 1, 2}, Pos{"a.rc", 1, 3}, -1},
		{Pos{}, Pos{"a.rc", 1, 1}, -1},
	}
	for _, tt := range tests {
		if got := tt.a.Compare(tt.b); got != tt.want {
			t.Errorf("%v.Compare(%v) = %d, want %d", tt.a, tt.b, got, tt.want)
		}
	}
}
