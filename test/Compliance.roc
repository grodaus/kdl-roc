# Every case in the kdl-org corpus, run through parse and print. `expect`
# evaluates at compile time and the corpus is recorded in the source, so the
# whole suite runs without a platform and without touching a file.

import kdl.Canonical
import kdl.Kdl
import kdl.Refusal
import Corpus

Compliance :: [].{
	Verdict : [Passed, Failed(Str)]

	# A case says one of two things: this input has that canonical form, or this
	# input is not KDL. Anything else the parser does is a failure.
	verdict : Corpus.Case -> Verdict
	verdict = |case| {
		match Kdl.parse(case.input) {
			Ok(document) => {
				match case.expected {
					Canonical(expected) => {
						printed = Canonical.print(document)
						if printed != expected {
							Failed("printed ${printed} where the corpus records ${expected}")
						} else {
							# The Pretty form spells the same Document and the corpus
							# records no expected text for it, so what judges it is
							# reading back as a Document with that same Canonical form.
							reasons = List.join_map(
								[Spaces(0), Spaces(2), Spaces(4), Tabs(1)],
								|indent| match Kdl.parse(Canonical.print_pretty(document, indent)) {
									Ok(reread) if Canonical.print(reread) == expected => []
									Ok(_) => ["the pretty form read back as another document"]
									Err(Refused(refusal)) => ["the pretty form does not parse: ${Refusal.to_str(refusal)}"]
								},
							)
							match reasons {
								[] => Passed
								[reason, ..] => Failed(reason)
							}
						}
					}
					Rejected => Failed("parsed a document the corpus refuses")
				}
			}
			Err(Refused(refusal)) => {
				match case.expected {
					Canonical(_) => Failed("refused a document the corpus accepts: ${Refusal.to_str(refusal)}")
					Rejected => Passed
				}
			}
		}
	}

	Failure : { name : Str, accepts : Bool, reason : Str }

	# Every name here is a file under tests/test_cases/input in the pinned kdl
	# checkout.
	failures : List(Failure)
	failures = List.join_map(
		Corpus.cases,
		|case| {
			match verdict(case) {
				Passed => []
				Failed(reason) => [{ name: case.name, accepts: case.expected != Rejected, reason: reason }]
			}
		},
	)

	# Scored in two halves: a parser that refuses everything already passes every
	# case the corpus refuses, so one total would read as progress it hasn't made.
	# `expect` prints the source of what it mentions, never the value, so the
	# score and the failing names only reach the terminal through `dbg`.
	report : Str
	report = {
		accepts = List.len(List.keep_if(Corpus.cases, |case| case.expected != Rejected))
		refuses = List.len(Corpus.cases) - accepts
		accepts_failed = List.len(List.keep_if(failures, |failure| failure.accepts))
		refuses_failed = List.len(failures) - accepts_failed
		lines = List.map(failures, |failure| "  ${failure.name}: ${failure.reason}")
		score = "${(accepts - accepts_failed).to_str()}/${accepts.to_str()} accepted, ${(refuses - refuses_failed).to_str()}/${refuses.to_str()} refused"
		"${score}\n${Str.join_with(lines, "\n")}"
	}
}

expect {
	dbg Compliance.report
	Compliance.failures == []
}
