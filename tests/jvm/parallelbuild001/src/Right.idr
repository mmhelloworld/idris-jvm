module Right

import Base
import C
import D

export
right : Nat
-- The warning has to stay with this module
right = C.value + oldStep 3
