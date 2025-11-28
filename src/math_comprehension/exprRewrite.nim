

import std/macros
import ./comprehension
import ./[collections, utils,]
export sets, tables

type
  Parser = ref object # current no use
  PyStr = string

proc newParser*: Parser = nil
using
  mparser: Parser
  e: NimNode
proc toStr(e): NimNode = e


proc toPyExpr*(mparser; e): NimNode{.raises: [].}


template asisIfEmpty(e) =
  if e.len == 0: return e

proc rewriteEachEle(mparser; e: NimNode; bracketNode = nnkBracket): NimNode =
  result = newNimNode bracketNode
  for i in e:
    result.add mparser.toPyExpr i

template tryRewriteCompensive(e: NimNode) =
  let compRes = rewriteCompensiveImpl(e, proc (ele: NimNode): NimNode{.raises: [].} = mparser.toPyExpr(ele))
  if compRes.rewriten:
    return compRes.res

template mapEleCall(mparser;
  initCall, e: NimNode;
  bracketNode = nnkBracket,
  ): NimNode =
  #[
   XXX: we infer element type specially for PyComplex,
     because if leaving Nim to do it,
     PyComplex (which `= PyTComplex[float]`)
   will be infered just as PyTComplex.
     what's more, such a type is even not compatible
     with original `PyTComplex` type (a.k.a. being regarded as a new type)
  ]#
  e.asisIfEmpty
  tryRewriteCompensive e
  let res = mparser.rewriteEachEle(e, bracketNode)
  let eleTyp = getTypeof res[0]
  newCall(
    nnkBracketExpr.newTree(
      initCall,
      eleTyp
    ), res
  )


proc toList(mparser; e): NimNode = mparser.mapEleCall(CollectionSyms[0], e)
proc toSet (mparser; e): NimNode = mparser.mapEleCall(CollectionSyms[1], e)
proc toDict(mparser; e): NimNode =
  e.asisIfEmpty

  tryRewriteCompensive e
  var eles = e.copyNimNode
  for i in e:
    var n = i.copyNimNode
    n.add i[0].toStr
    n.add mparser.toPyExpr i[1]
    eles.add n

  let
    ele = eles[0]
    eleVal = ele[1]
    eleValTyp = getTypeof eleVal

  newCall(
    nnkBracketExpr.newTree(
      CollectionSyms[2],
      bindSym"PyStr",
      eleValTyp
    ), eles
  )
proc toTuple(mparser; e): NimNode =
  tryRewriteCompensive e
  result = newNimNode nnkTupleConstr
  for i in e:
    result.add mparser.toPyExpr i

template toPyExprImpl(mparser; atm: NimNode; toListCb; equalMinusAs=nnkAsgn): NimNode =
  case atm.kind
  #[
  of nnkExprEqExpr:
    nnkExprEqExpr.newTree(atm[0], mparser.toPyExpr atm[1])
  of nnkBracketExpr:
    mparser.rewriteSliceInBracket atm
  of nnkCommand:
    mparser.rewriteStrLitCat atm
  of nnkCall:
    mparser.callToPyExpr atm
  of nnkPrefix:
    nnkPrefix.newTree atm[0], mparser.toPyExpr atm[1]
  of nnkPar:
    nnkPar.newTree mparser.toPyExpr atm[0]
  of nnkInfix:
    mparser.rewriteInfix atm, equalMinusAs

  of nnkTripleStrLit,
      nnkStrLit, nnkRStrLit:
    atm.toStr
  #of nnkCallStrLit:
  # NOTE: f"xxx" does perform `translateEscape`
  #  so we don't perform translation here
  ]#
  of nnkBracket:    mparser.toListCb atm
  of nnkCurly:      mparser.toSet    atm
  of nnkTableConstr:mparser.toDict   atm
  of nnkTupleConstr:mparser.toTuple  atm
  else:
    atm

proc toPyExpr*(mparser; e): NimNode = mparser.toPyExprImpl e, toList


