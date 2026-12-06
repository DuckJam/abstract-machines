machine SECD
registers S, E, C, D

init  S = [], E = [], C = [$prog], D = []
final S = [_], C = [], D = []

rule const:   C = Lit(n) :: c, S = s
           => C = c, S = n :: s

rule var:     C = Var(x) :: c, E = e, S = s
           => C = c, S = lookup(x, e) :: s

rule lambda:  C = Abs(x, b) :: c, E = e, S = s
           => C = c, S = Clos(x, b, e) :: s

rule app:     C = App(f, a) :: c
           => C = a :: f :: Ap :: c

rule apply:   C = Ap :: c, S = Clos(x, b, e2) :: v :: s, E = e, D = d
           => C = [b], S = [], E = (x, v) :: e2, D = Frame(s, e, c) :: d

rule return:  C = [], S = v :: _, D = Frame(s, e, c) :: d
           => C = c, S = v :: s, E = e, D = d