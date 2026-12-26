import builtins/int_builtins
import builtins/float_builtins
import builtins/bool_builtins
import builtins/string_builtins

fn print x:'PrintT -> Void
fn println x:'PrintT -> Void
fn error message:'T -> Void

fn id x:'T -> x
fn . f:('Q)->'R g:('P)->'Q -> (x:'P)->f(g(x))
fn flip f:('C 'D)->'E -> (x:'D y:'C) -> f(y x)