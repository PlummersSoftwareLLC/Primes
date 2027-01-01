import std/io
import std/time
import std/field
import std/control
import std/args
import std/string

pub tor tick { deadline: i128, passes: i64 }
| live { deadline: i128, passes: i64 }
| expired i64

pub tor sieve { f: *std/field:Field<field>, bits: usize, stop: usize }
pub tor run { deadline: i128, bits: usize, stop: usize } -> i64
pub tor race { bits: usize, stop: usize }

tick = std/time:now(): n |> if(n < deadline)
| then => live { deadline, passes }
| else => expired passes

sieve = for(1..stop)
! each i |> std/field:test(f, i): pv |> if(pv == 0)
    | then |> std/field:mark-multiples(f, from: 2 * i * (i + 1), stride: 2 * i + 1, limit: bits - 1)

run = #L tick(deadline, passes: 0)
| live l |> std/field:new-heap(bits)
    | field f |> sieve(f, bits, stop) |> std/field:free(f) |> @L(l.deadline, passes: l.passes + 1)
    | err _ -> -1
| expired e -> e

race = std/time:now(): t0 |> run(deadline: t0 + 5000000000, bits, stop): n |> std/time:now(): t1 |> if(n > 0)
| then |> std/field:new-heap(bits)
    | field f |> sieve(f, bits, stop) |> std/field:count-zeros(f, lo: 1, hi: bits): c
        |> std/io:eprint.ln("prime count: {{ c + 1:d }}")
        |> std/io:print.ln("denstad_koru;{{ n:d }};{{ @as(f64, @floatFromInt(t1 - t0)) / 1000000000.0:f }};1;algorithm=base,faithful=yes,bits=1")
        |> std/field:free(f)
    | err _ |> std/io:eprint.ln("allocation failed")
| else |> std/io:eprint.ln("sieve failed")

std/args:get(index: 1)
| arg a |> std/string:parse-int(s: a)
    | ok n when n >= 3 and n <= 1000000000 |> race(bits: (@as(usize, @intCast(n)) + 1) / 2, stop: (@as(usize, @intFromFloat(@sqrt(@as(f64, @floatFromInt(n))))) + 1) / 2)
    | ok _ |> std/io:eprint.ln("limit out of range")
    | err _ |> std/io:eprint.ln("invalid limit")
| out-of-bounds |> std/io:eprint.ln("expected a limit")
