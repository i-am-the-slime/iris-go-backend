// purescript-argonaut-core 7.0.0's test foreigns in Test.Main (scripts/robust/suites.sh).
package Test_Main_ffi

import "github.com/i-am-the-slime/iris-go/argonaut"

// A nil Json is JSON null.
var ThisIsNull argonaut.Json
var ThisIsBoolean = argonaut.FromBoolean(true)
var ThisIsNumber = argonaut.FromNumber(12)
var ThisIsString = argonaut.FromString("foobar")
var ThisIsArray = argonaut.FromArray([]argonaut.Json{argonaut.FromString("foo"), argonaut.FromString("bar")})
var ThisIsObject = argonaut.JsonParser(func(message string) argonaut.Json { panic(message) }, func(json argonaut.Json) argonaut.Json { return json }, `{"foo":"bar"}`)

// The JS literal "\\\ffff" is a backslash, a form feed and "fff".
var ThisIsInvalidString = "\\\ffff"
