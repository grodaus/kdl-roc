# Every case in the kdl-org corpus, run through parse and print. `expect`
# evaluates at compile time and the corpus is recorded in the source, so the
# whole suite runs without a platform and without touching a file.

import kdl.Kdl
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
                        printed = Kdl.print(document)
                        if printed == expected {
                            Passed
                        } else {
                            Failed("printed ${printed} where the corpus records ${expected}")
                        }
                    }
                    Rejected => Failed("parsed a document the corpus refuses")
                }
            }
            Err(Invalid(reason)) => {
                match case.expected {
                    Canonical(_) => Failed("refused a document the corpus accepts: ${reason}")
                    Rejected => Passed
                }
            }
        }
    }

    # The names of the cases kdl-roc gets wrong. The list is the report: a
    # failing expect prints it, and every name in it is a file under
    # tests/test_cases/input in the pinned kdl checkout.
    failing : List(Str)
    failing = {
        checked = List.map(Corpus.cases, |case| { name: case.name, verdict: verdict(case) })
        List.map(List.keep_if(checked, |one| one.verdict != Passed), |one| one.name)
    }
}

expect Compliance.failing == []
