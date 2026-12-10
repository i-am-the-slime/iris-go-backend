// purescript-js-date 8.0.0's test foreign Test.Main.myDate, `new Date()` as a Foreign
// (scripts/robust/suites.sh).
package Test_Main_ffi

import "github.com/i-am-the-slime/iris-go/jsdate"

var MyDate any = jsdate.Now()
