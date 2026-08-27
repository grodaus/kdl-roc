# kdl-roc as a package: KDL in and KDL out, and nothing in between that needs an
# effect. A package cannot reach platform effects at all, which is the right
# boundary for a format — whoever holds the bytes decides where they came from.
package [Kdl] {}

import Kdl
