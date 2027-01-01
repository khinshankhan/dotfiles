package main

import "regexp"

// rate is dollars per million tokens.
type rate struct{ input, output, read float64 }

// Checked 2027-01-01: https://platform.claude.com/docs/en/about-claude/pricing
var rates = map[string]rate{
	"claude-fable-5-2":  {8, 40, 0.20},
	"claude-fable-5-1":  {10, 50, 0.25},
	"claude-fable-5":    {10, 50, 1},
	"claude-opus-5-6":   {4, 20, 0.20},
	"claude-opus-5-5":   {4, 20, 0.20},
	"claude-opus-5":     {5, 25, 0.50},
	"claude-opus-4-8":   {5, 25, 0.50},
	"claude-sonnet-5-6": {2, 10, 0.10},
	"claude-sonnet-5-5": {2, 10, 0.10},
	"claude-sonnet-5":   {2, 10, 0.20},
	"claude-sonnet-4-6": {3, 15, 0.30},
	"claude-haiku-5-5":  {0.10, 0.50, 0.01},
	"claude-haiku-4-5":  {1, 5, 0.10},
}

// Haiku 5.5 costs more for the whole call once the prompt passes this size.
const haikuLongPrompt = 100_000

var haikuLong = rate{0.50, 2.50, 0.05}

// Times the normal price.
const (
	write5m = 1.25 // of input
	write1h = 2    // of input
	usOnly  = 1.1
	fast    = 2
)

// a date or a context size on the end of a model id
var modelSuffix = regexp.MustCompile(`(-\d{8})?(\[1m\])?$`)

// cost is dollars, split by what they paid for.
type cost struct{ write, read, output, input float64 }

func (c cost) total() float64 {
	return c.write + c.read + c.output + c.input
}

// price is the cost of one call; false means the model isn't in the table.
func price(model string, u usage) (cost, bool) {
	model = modelSuffix.ReplaceAllString(model, "")
	r, ok := rates[model]
	if !ok {
		return cost{}, false
	}
	if model == "claude-haiku-5-5" && u.context() > haikuLongPrompt {
		r = haikuLong
	}
	times := 1.0 / 1_000_000
	if u.Geo == "us" {
		times *= usOnly
	}
	if u.Speed == "fast" {
		times *= fast
	}
	hour := u.WriteTTL.Hour
	return cost{
		write:  (float64(hour)*write1h + float64(u.Write-hour)*write5m) * r.input * times,
		read:   float64(u.Read) * r.read * times,
		output: float64(u.Output) * r.output * times,
		input:  float64(u.Input) * r.input * times,
	}, true
}
