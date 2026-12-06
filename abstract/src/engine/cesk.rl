# CESK machine from src/machines/CESK.ml.
# Store entries are (address, value); environments map variables to Addr(address).
# A tracks the next address. The source machine's first allocation is 0,
# then it uses store length + 1 (2, 3, ...), which these rules preserve.
machine CESK
registers C, E, S, K, A

init C = $prog, E = [], S = [], K = Empty, A = 0
final C = Return(v), K = Empty

rule variable:
  C = Var(x), E = e, S = s
  => C = Return(lookup(lookup(x, e), s))

rule application:
  C = App(f, a), E = e, K = k
  => C = f, K = KAppArg(a, e, k)

rule lambda-argument:
  C = Abs(x, b), E = e, K = KAppArg(a, r, k)
  => C = a, E = r, K = KAppFun(x, b, e, k)

rule lambda-argument-closure-first-address:
  C = Abs(arg, body), E = e, S = s, K = KAppFun(x, b, r, k), A = 0
  => C = b, E = Pair(x, Addr(0)) :: r, S = Pair(Addr(0), Closure(arg, body, e)) :: s,
     K = k, A = 2

rule lambda-argument-closure-next-address:
  C = Abs(arg, body), E = e, S = s, K = KAppFun(x, b, r, k), A = a
  => C = b, E = Pair(x, Addr(a)) :: r, S = Pair(Addr(a), Closure(arg, body, e)) :: s,
     K = k, A = add(a, 1)

rule lambda:
  C = Abs(x, b), E = e
  => C = Return(Closure(x, b, e))

rule value:
  C = Val(v)
  => C = Return(v)

rule binary-operation:
  C = BinOp(op, left, right), E = e, K = k
  => C = left, K = KBinApp1(op, right, e, k)

rule conditional:
  C = If(condition, then, otherwise), E = e, K = k
  => C = condition, K = KIf(then, otherwise, e, k)

rule return-closure:
  C = Return(Closure(x, body, e)), K = k
  => C = body, E = e, K = k

rule return-binary-left:
  C = Return(v), K = KBinApp1(op, right, e, k)
  => C = right, E = e, K = KBinApp2(op, v, e, k)

rule return-binary-right:
  C = Return(v), K = KBinApp2(op, left, e, k)
  => C = Return(binop(op, left, v)), E = e, K = k

rule return-application-function:
  C = Return(v), K = KAppArg(a, e, k)
  => C = a, E = e, K = k

rule return-application-argument-first-address:
  C = Return(v), K = KAppFun(x, body, e, k), S = s, A = 0
  => C = body, E = Pair(x, Addr(0)) :: e, S = Pair(Addr(0), v) :: s,
     K = k, A = 2

rule return-application-argument-next-address:
  C = Return(v), K = KAppFun(x, body, e, k), S = s, A = a
  => C = body, E = Pair(x, Addr(a)) :: e, S = Pair(Addr(a), v) :: s,
     K = k, A = add(a, 1)

rule return-if-true:
  C = Return(true), K = KIf(then, otherwise, e, k)
  => C = then, E = e, K = k

rule return-if-false:
  C = Return(false), K = KIf(then, otherwise, e, k)
  => C = otherwise, E = e, K = k
