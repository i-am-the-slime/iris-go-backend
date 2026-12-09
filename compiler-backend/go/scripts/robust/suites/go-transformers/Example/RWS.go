// purescript-transformers 6.1.0's test foreign in Example.RWS (scripts/robust/suites.sh): the
// time in milliseconds, which the example prints differences of, so those lines differ per run.
package Example_RWS_ffi

import "time"

func T() float64 { return float64(time.Now().UnixMilli()) }
