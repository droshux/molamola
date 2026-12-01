#import "@preview/curryst:0.6.0"
#import "@preview/iversymbols:1.0.0"

#let zilde = iversymbols.nars.zilde
#let ruleSet = (..args) => align(
  center,
  curryst.rule-set(..args.map(curryst.prooftree))
)


=== Abstract Syntax

Church style Lambda calculus using DeBrujin indices extended with floating points, the empty
array ($zilde$), a
Concatenation operator (,) and a Fixing operator ({}).

Variables are in DeBrujin index format and are of form: $I ::= hat(0) | hat(1) |
...$ and the floating point numbers have metavariables $a_0,a_1,...$ .

The abstract syntax tree has BNF:
$
R ::= zilde | NN\
M ::= I | lambda R. M | M space M | #math.mono("rec")_R M | zilde | {M} | M,M \ |
#math.mono("if") M #math.mono("then") M #math.mono("else") M \
|  a | a + a | a - a | a times a | a div a | floor.l a floor.r | ceil.l a ceil.r \ 
| a = a | a != a | a > a | a < a | a >= a | a <= a | ¬ a | a
iversymbols.apl.min a | a iversymbols.apl.max a
// TODO: More float operators to come, + is just a demo
$

The rank of a term is the number of dimensions a term has, with rank zero terms
being scalars, rank one terms being vectors and with rank $zilde$ terms being
equivalent to the empty array. A lambda term with rank zero is still a scalar,
even though it is not a number, similarly arrays could be made up of a mix of
lambda and non-lambda terms.
Lambda terms are annotated (Curry Style) with the Expected Rank of the term, for
example $lambda 1. M$ expects a to be applied to a vector and inside $hat(0)$ represents
a vector. A lambda term may be applied to a term of greater rank than expected
and the language will naturally extend the term. Similarly, the recursion
construct also has an expected rank. A recursion construct is needed, because
the rank annotations on lambda terms break the fixed point combinators (much in
the same way as type annotations). The algorithm to compute the expected rank
for more complex terms is given in the operational semantics section.

Ranks have a notion of equality and a notion of order, these behave exactly like
equality and order for natural numbers but extend to support $zilde$. This new
value is distinct from all the natural numbers and is the smallest possible rank.

For clarity: Juxtaposition has highest precedence, Juxtaposition and Concatenation are left associative and when
forming vectors from scalar literals the fixing operators are left out.
For example: $f space g space h space 1,2,3$ is read as $((f space g) space h) space (({1},{2}),{3})$. 

=== Operational Semantics

Values ($V$) are defined as follows, note that $zilde$ cannot be included as
part of an array:
$
V' ::= lambda R .M | #math.mono("rec")_R M | a | {V'} | V',V'\
V ::= V' | zilde
$

A special subset of values are considered "Applicable".
Applicable values are values that can be applied to other terms. They represent
arrays of functions and are entirely made up of lambda abstractions or recursion
constructs that all have the same annotation. 
A value is applicable if and only if it has an expected rank, and
the algorithm for determining the expected rank of a value (and thus whether or
not it is applicable) is as follows:
$
"er"(V'):\
(1)space&lambda R.M&=&R\
(2)space&#math.mono("rec")_R M&=&R\
(3)space&{V'}&=&"er"(V')\
(4)space&V'_0,V'_1&=&cases(
  "er"(V'_0) &space"if" "er"(V'_0)="er"(V'_1),
  "undefined"&space"otherwise"
)\
(5)space&a&=&"undefined"
$


Each evaluation judgement also judges the shape of the resulting value. Shapes
are either $zilde$ (the shape of the empty array) or lists of nonzero natural numbers.
$
S' ::= [] | NN^+:S'\
S ::= S' | zilde
$

The rank of a shape is defined as follows: 
- The rank of $zilde$ is $zilde$.
- The rank of any other shape is the number of elements in the shape.

#let eval(m,v,s) = $#m arrow.b.double chevron.l #v|#s chevron.r$
Evaluation judgements are of form #eval($M$,$V$,$S$)

To apply a scalar lambda value or a scalar recursive construct to a term, use
the following two rules:
#ruleSet(
  curryst.rule(
    name: "APL",
    eval($M_0$,$lambda "rank"\(s_0).M_2$,$[]$),
    eval($M_1$,$V_0$,$s_0$),
    eval($(M_2[V_0^arrow.t\/hat(0)])^arrow.b$,$V_1$,$s_1$),
    eval($M_0 space M_1$,$V_1$,$s_1$)
  ),
  curryst.rule(
    name:"APR",
    eval($M_0$, $#math.mono("rec")_("rank"\(s_0\)) M_2$,$[]$),
    eval($M_1$,$V_0$,$s_0$),
    eval($H$,$V_1$,$s_1$),
    eval($M_0 space M_1$,$V_1$,$s_1$)
  ),
)
// TODO: This might be wrong, it's supposed to be multiple substitution. 
Where $H=(M_2[(#math.mono("rec")_("rank"\(s_0\)) M_2)^(arrow.t
arrow.t)\/hat(0)" and "V_0^(arrow.t arrow.t)\/hat(1)])^(arrow.b arrow.b)$.
These two rules are equivalent to the normal rules for DeBrujin indexed lambda
calculus, but only apply when the rank of the argument matches the rank of the
annotation. Rank polymorphism will require the shape of the argument to be
known, so Call by Value semantics must be used.

Shapes have an important operation, the "Least common multiple" of two
non-$zilde$ shapes:
- Prepend ones onto the shorter shape until they are equivalent length.
- Construct a new shape where each element is the least common multiple of the
  corresponding elements from the two input shapes.

For example: the least common multiple of $4:7:[]$ and $3:[]$ is $4:21
: []$. The least common multiple is used in the following algorithm.

To apply array $M_0$ to array $M_1$ you need to perform the following process
($#math.mono("rpoly")\(M_0,M_1)$):
- The $M_0$ must be an Applicable Value (must have an expected rank).
- Let $s$ be the least common multiple of the shape of $M_0$, and the shape of
  $M_1$ *without the last $R$ dimensions*, where $R$ is the expected rank of
  $M_0$. For example if $M_0$ expects rank $2$ and has shape $1:2:3:[]$
  and $M_1$ has shape $4:5:6:7:[]$ then $s$ will be the least common multiple of
  $1:2:3:[]$ and $4:5:[]$ which is $1:4:15:[]$.
- Duplicate elements of $M_0$ so that it has shape $s$ (in this case $1:4:15:[]$.
- Duplicate elements of $M_1$ so that its shape has prefix $s$ but the last $R$
  dimensions remain unchanged (in this case $1:4:15:6:7:[]$).
- Now that each element of $M_0$ has a corresponding rank $R$ sub-array of $M_1$
  you apply each element of $M_0$ to the corresponding sub-array of $M_1$.

For example:
$
M_0 =& {lambda 1.{1},hat(0)},{lambda 1.{2},hat(0)} \
M_1 =& {{3},{4}},{{5},{6}},{{7},{8}}\
#math.mono("rpoly")\(chevron.l M_0|2:[] chevron.r,chevron.l M_1|3:2:[]
  chevron.r) =& {(lambda 1.{1},hat(0)) space {3},{4}},\
  &{(lambda 1.{2},hat(0)) space {5},{6}},\
  &{(lambda 1.{1},hat(0)) space {7},{8}},\
  &{(lambda 1.{2},hat(0)) space {3},{4}},\
  &{(lambda 1.{1},hat(0)) space {5},{6}},\
  &{(lambda 1.{2},hat(0)) space {7},{8}}
$

The $#math.mono("rpoly")$ procedure is only defined for non-$zilde$ arrays, so the
following rule is needed for applying terms to $zilde$:

Where $#math.mono("rpoly_z")$ is defined as: elements of $M$ applied to $zilde$,
for example:
$
#math.mono("rpoly_z")\({lambda #h(-1pt) zilde.{1},hat(0)},{lambda #h(-1pt) zilde.{2},hat(0)}) =&{(lambda #h(-1pt) zilde.
{1},hat(0)) zilde},{(lambda #h(-1pt) zilde.{2},hat(0)) zilde} 
$

The procedures $#math.mono("rpoly")$ and $#math.mono("rpoly_z")$ are used to
define application rules for non-scalar Applicable Values (values with rank
greater than zero and an expected rank):
#grid(
  columns:(1fr,2fr),
  gutter: 0.5em,
  [$
  "er"(V')=zilde\  "and"\ "rank"(s_0)>0
  $],
  curryst.prooftree(curryst.rule(
    name: "APZ",
    eval($M_0$,$V'$,$s_0$),
    eval($M_1$,$zilde$,$zilde$),
    eval($#math.mono("rpoly_z")\(V')$,$V$,$s_1$),
    eval($M_0 space M_1$,$V$,$s_1$)
  )),
  [$
  "er"(V')<"rank"(s_1) \ "or"\
  ("rank"(s_0)=0 "and" "er"(V')="rank"(s_1))
  $],
  ruleSet(curryst.prooftree(curryst.rule(
    name: "APP",
    eval($M_0$,$V'$,$s_0$),
    eval($M_1$,$V_0$,$s_1$),
    eval($#math.mono("rpoly")\(chevron.l V'|s_0 chevron.r,chevron.l V_0|s_1
    chevron.r)$,$V_1$,$s_2$), 
    eval($M_0 space M_1$,$V_1$,$s_2$)
  ))),
)
The rank polymorphism procdeures assume that values (applicable or otherwise)
are not ragged arrays. To ensure that this assumption is true, values are not 
constructed with a single rule but with a small set:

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

Ragged arrays are nessecary (eg: to store strings of different lenghts)
however they can be reconstructed using the BOX rule. For example 
$(lambda #h(-1pt) zilde .1),(lambda #h(-1pt) zilde .2,3),(lambda #h(-1pt) zilde .4,5,6)$ has shape $3:[]$.

There's no point having a recursive construct, if you cannot easily implement a
base case. So an "if then else" construct is needed. The two clauses are lazily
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
There is no separate boolean type, instead the floats $0$ and $1$ are used as
false and true (respectively). This means that the normal boolean operations are
floating point operators. 
No $and$ and $or$ operators are needed, because "min" and "max" serve the same
purpose.
Note that there is no rank polymorphism procedure designed for any of these
floating point primitives. In practice, these will be wrapped with functions
by the parser like so: $lambda 0.lambda 0.hat(0)+hat(1)$.
