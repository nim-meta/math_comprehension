# This is just an example to get you started. You may wish to put all of your
# tests into a single file, or separate them into multiple `test1`, `test2`
# etc. files (better names are recommended, just make sure the name starts with
# the letter 't').
#
# To run these tests, simply execute `nimble test`.

import std/sequtils
import std/unittest

import math_comprehension

test "test":

  let l = comp [i | i ∈ [1, 2, 3], i > 1]
  check @l == @[2, 3]
  
  let s = comp {i | i `in` [1, 2, 3], i > 1}
  check s.len == 2
  check 2 in s
  check 3 in s

  let d = comp {i: i*2 | i ∈ [1, 2, 3], i > 1}
  check d.len == 2
  check d[2] == 4
  check d[3] == 6

  let g = comp (i | i ∈ [1, 2, 3], i > 1)
  check toSeq(g()) == @[2, 3]
  

