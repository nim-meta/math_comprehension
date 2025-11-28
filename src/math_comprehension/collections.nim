
import std/macros
import std/macrocache
export macrocache

import std/[sets, tables,]
export sets, tables

proc newSeq*[T](x: openArray[T]): seq[T] = @x

const CollectionSyms* = CacheSeq"CollectionSyms"
static:
  CollectionSyms.add bindSym"newSeq"
  CollectionSyms.add bindSym"initHashSet"
  CollectionSyms.add bindSym"initTable"
  #CollectionSyms.add bindSym"slice"

proc `[]`*(self: typeof CollectionSyms, i: NimNodeKind): NimNode =
  self[
    case i
    of nnkBracket: 0
    of nnkCurly: 1
    of nnkTableConstr: 2
    else: error"unreachable"
  ]

