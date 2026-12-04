#import "@preview/iversymbols:1.0.0"
#import "@preview/curryst:0.6.0"
#import "./formal-description.typ": ruleSet, eval, zilde

#let ruleFLTOP-helper(name,op,op2:"") = curryst.rule(
  name: [#name],
    eval($M_0$,$a_0$,$[]$),
    eval($M_1$,$a_1$,$[]$),
    eval($M_0#op M_1$,if op2 != "" {op2} else {$a_0#op a_1$},$[]$)
)
#let ruleBOOL-helper(name,op) = curryst.rule(
  name: [#name],
  label: [Where $a_2=cases(1 "if" a_0#op a_1,0 "otherwise")$],
    eval($M_0$,$a_0$,$[]$),
    eval($M_1$,$a_1$,$[]$),
    eval($M_0#op M_1$, $a_2$,$[]$)
)

=== Value construction rules

#ruleSet(
  curryst.rule(
    name: "FLT",
    eval($a$,$a$,$[]$)
  ),
  curryst.rule(
    name: "BOX",
    eval($lambda R.M$,$lambda R.M$, $[]$)
  ),
  curryst.rule(
    name: "BRX",
    eval($#math.mono("rec")_R M$,$#math.mono("rec")_R M$,$[]$)
  ),
  curryst.rule(
    name: "ZIN",
    eval($zilde$,$zilde$,$zilde$)
  ), 
  curryst.rule(
    name: [FIX],
    eval($M$,$V'$,$s$),
    eval(${M}$,${V'}$,$1:s$)
  ),
  curryst.rule(
    name: [CAT],
    eval($M_0$,$V'_0$,$h_0:t$),
    eval($M_1$,$V'_1$,$h_1:t$),
    eval($M_0,M_1$,$V'_0,V'_1$,$(h_0+h_1):t$),
  ),
)

=== Boolean rules

Instead of a separate boolean type, the floats $0$ and $1$ are used as
false and true (respectively). No $and$ and $or$ operators are needed, because "min" and "max" serve the same
purpose.
Note that there is no rank polymorphism procedure designed for any of these
floating point primitives. In practice, these will be wrapped with functions
by the parser like so: $lambda 0.lambda 0.hat(0)+hat(1)$.

The two clauses of the "if-then-else" construct are lazily
evaluated to ensure that recursive programs terminate properly.
#ruleSet(
  curryst.rule(
    name: "YES",
    eval($M_0$,$1$,$[]$),
    eval($M_1$,$V$,$s$),
    eval($#math.mono("if") M_0 #math.mono("then") M_1 #math.mono("else") M_2$,$V$,$s$)
  ),
  curryst.rule(
    name: "NAH",
    eval($M_0$,$0$,$[]$),
    eval($M_2$,$V$,$s$),
    eval($#math.mono("if") M_0 #math.mono("then") M_1 #math.mono("else") M_2$,$V$,$s$)
  ),
)
#ruleSet(
  curryst.rule(
    name: "NTF",
    eval($M$,$0$,$[]$),
    eval($¬M$,$1$,$[]$),
  ),
  curryst.rule(
    name: "NTT",
    eval($M$,$1$,$[]$),
    eval($¬M$,$0$,$[]$),
  ),
  ruleBOOL-helper("EQQ",$=$),
  ruleBOOL-helper("NEQ",$!=$),
  ruleBOOL-helper("LEQ",$<=$),
  ruleBOOL-helper("GEQ",$>=$),
  ruleBOOL-helper("LET",$<$),
  ruleBOOL-helper("GRT",$>$),
)

=== Arithmetic rules
#ruleSet(
// TODO: Rules for other float primitives
  ruleFLTOP-helper("ADD",$+$),
  ruleFLTOP-helper("SUB",$-$),
  ruleFLTOP-helper("MUL",$times$),
  ruleFLTOP-helper("DIV",$div$),
  ruleFLTOP-helper("MAX",$iversymbols.apl.max$,op2:$"max"(a_0,a_1)$),
  ruleFLTOP-helper("MIN",$iversymbols.apl.min$,op2:$"min"(a_0,a_1)$),
  curryst.rule(
    name: "FLR",
    eval($M$,$a$,$[]$),
    eval($floor.l M floor.r$,$floor.l a floor.r$,$[]$)
  ),
  curryst.rule(
    name: "CEL",
    eval($M$,$a$,$[]$),
    eval($ceil.l M ceil.r$,$ceil.l a ceil.r$,$[]$)
  ),
)

=== $zilde$ Rules

The following rules express that $zilde$ is the neutral element of
Concatenation and cannot be fixed.
#ruleSet(
  curryst.rule(
    name: "ZUF",
    eval($M$,$zilde$,$zilde$),
    eval(${M}$,$zilde$,$zilde$)
  ),
  curryst.rule(
    name: "ZEL",
    eval($M_0$,$zilde$,$zilde$),
    eval($M_1$,$V$,$s$),
    eval($M_0,M_1$,$V$,$s$)
  ),
  curryst.rule(
    name: "ZER",
    eval($M_0$,$V$,$s$),
    eval($M_1$,$zilde$,$zilde$),
    eval($M_0,M_1$,$V$,$s$)
  ),
)

