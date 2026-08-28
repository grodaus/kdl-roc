# kdl-roc as a package: KDL in and KDL out, and nothing in between that needs an
# effect. A package cannot reach platform effects at all, which is the right
# boundary for a format — whoever holds the bytes decides where they came from.
#
# The parser works in UTF-8 bytes throughout, per langref `strings.md`. The one
# place a KDL parser cannot avoid a code point is the `\u{...}` escape and the
# printer's inverse, and that is all this dependency is for.
package
	[Canonical, Document, Kdl, Refusal]
	{
		unicode: "https://github.com/roc-lang/unicode/releases/download/4.0.0/3DGC3M4b2pxaRLg4i8cmxWkm2E2WbCPCLntQzf2mkbUV.tar.zst",
	}

import Canonical
import Document
import Kdl
import Refusal
