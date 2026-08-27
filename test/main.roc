# The compliance suite as its own package, so the recorded corpus stays out of
# what a consumer of kdl-roc downloads.
package [Compliance] { kdl: "../lib/main.roc" }

import Compliance
