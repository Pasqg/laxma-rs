#!/usr/local/bin/laxma

import lib/core
import tests/asserts
import tests/test_bool_builtins
import tests/test_int_builtins
import tests/test_float_builtins
import tests/test_string_builtins
import tests/test_dispatch

fn main ->
    with
        bools = test_bool_builtins()
        ints = test_int_builtins()
        floats = test_float_builtins()
        strings = test_string_builtins()
        dispatches = test_dispatch()
        println("All tests were successful")
