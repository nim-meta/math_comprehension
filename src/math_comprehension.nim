
#import std/macros
import ./math_comprehension/exprRewrite
export sets, tables

macro comp*(n: untyped): untyped =
  #echo treeRepr n
  var parser = newParser()
  result = parser.toPyExpr(n)
  # echo result.repr


