#import "@preview/curryst:0.6.0"
#import "@preview/iversymbols:1.0.0"

#let zilde = iversymbols.nars.zilde
#let ruleSet = (..args) => align(
  center,
  curryst.rule-set(..args.map(curryst.prooftree))
)


=== Abstract Syntax

The abstract syntax is Lambda calculus using DeBrujin indices extended with: floating points, the empty
array ($zilde$), a Concatenation operator ($,$) and a Fixing operator (${}$).
Concatenation is (obviously) the concatenation of two arrays and "Fix" serves to
lift an array into the next dimension (eg: turning a length three vector into a
three by one matrix). Together, they serve as the constructors for arrays but
concatenation also serves as honest to goodness array concatenation.
DeBrujin indices are of form: $I ::= hat(0) | hat(1) |
...$ and the floating point numbers have metavariables $a_0,a_1,...$ .
The context free grammar of the abstract syntax tree is:
$
R ::= zilde | NN\
M ::= I | lambda R. M | M space M | #math.mono("rec")_R M | zilde | {M} | M,M \ |
#math.mono("if") M #math.mono("then") M #math.mono("else") M \
|  a | a + a | a - a | a times a | a div a | floor.l a floor.r | ceil.l a ceil.r \ 
| a = a | a != a | a > a | a < a | a >= a | a <= a | ¬ a | a
iversymbols.apl.min a | a iversymbols.apl.max a
$

A lambda term with rank zero is still a scalar,
even though it is not a number, similarly arrays could be made up of a mix of
lambda and non-lambda terms.
Lambda terms are annotated (Curry Style) with the Expected Rank of the term, for
example $lambda 1. M$ expects a to be applied to a vector, and inside: $hat(0)$ represents
a vector. Similarly, the recursion
construct also has an expected rank. A recursion construct is needed, because
the rank annotations on lambda terms break the fixed point combinators (much in
the same way as type annotations).  
The algorithm to compute the expected rank for more complex terms is given in 
the operational semantics section.

Ranks have a notion of equality and a notion of order, these behave exactly like
equality and order for natural numbers but extend to support $zilde$. This new
value is distinct from all the natural numbers and is the smallest possible rank.

=== Operational Semantics

Values ($V$) are defined as follows, note that $zilde$ cannot be included as
part of an array:
$
V' ::= lambda R .M | #math.mono("rec")_R M | a | {V'} | V',V' #h(1cm)
V ::= V' | zilde
$

A special subset of values are considered "Applicable".
Applicable values are values that can be applied to other terms. They represent
arrays of functions and are entirely made up of lambda abstractions or recursion
constructs that all have the same annotation. 
A value is applicable if and only if it has an expected rank, determined is as follows:
$
"er"(lambda R.M)=R &#h(2em) #math.mono("rec")_R M=R\
"er"({V'})="er"(V') &#h(2em) "er"(a)="undefined"\
"er"(V'_0,V'_1)=&cases(
  "er"(V'_0) &space"if" "er"(V'_0)="er"(V'_1),
  "undefined"&space"otherwise"
)\
$

Each evaluation judgement also judges the shape of the resulting value. Shapes
are either $zilde$ (the shape of the empty array) or lists of nonzero natural numbers.
The rank of a non-$zilde$ shape is the number of elements in the list and the
rank of $zilde$ is $zilde$.

#let eval(m,v,s) = $#m arrow.b.double chevron.l #v|#s chevron.r$
Evaluation judgements are of form #eval($M$,$V$,$S$)
Rank polymorphism will require the shape of the argument to be
known, so Call by Value semantics must be used.

To apply a scalar lambda value or a scalar recursive construct to a term, use
one of the following two rules:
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
annotation. Inside a recursive construct, index $hat(0)$
refers to the recursive call with index $hat(1)$ referencing the argument.


Shapes have an important operation necessary for rank polymorphism, the "Least common multiple" of two
non-$zilde$ shapes: prepend ones onto the shorter shape until they are
equivalent length, then construct a new shape where each element is the least common multiple of the
  corresponding elements from the two input shapes.
The least common multiple is used in the following algorithm.

To apply applicable array $M_0$ to array $M_1$ you need to perform the following process
($#math.mono("rpoly")\(M_0,M_1)$):
- Let $s$ be the least common multiple of the shape of $M_0$, and the shape of
  $M_1$ *without the last $R$ dimensions*, where $R$ is the expected rank of
  $M_0$.
- Duplicate elements of $M_0$ so that it has shape $s$.
- Duplicate elements of $M_1$ so that its shape has prefix $s$ but the last $R$
  dimensions remain unchanged.
- Now that each element of $M_0$ has a corresponding rank $R$ sub-array of $M_1$
  you apply each element of $M_0$ to the corresponding sub-array of $M_1$.

The $#math.mono("rpoly")$ procedure is only defined for non-$zilde$ arrays, so
a $#math.mono("rpoly_z")$ procedure is needed for applying terms to $zilde$, 
defined as: elements of $M$ applied to $zilde$:

The procedures $#math.mono("rpoly")$ and $#math.mono("rpoly_z")$ are used to
define the rank polymorphism rules.

If $"er"(V')=zilde$ and $"rank"(s_0)>0$:
#curryst.prooftree(curryst.rule(
    name: "APZ",
    eval($M_0$,$V'$,$s_0$),
    eval($M_1$,$zilde$,$zilde$),
    eval($#math.mono("rpoly_z")\(V')$,$V$,$s_1$),
    eval($M_0 space M_1$,$V$,$s_1$)
  ))
If $"er"(V')<"rank"(s_1)$:
#curryst.prooftree(curryst.rule(
    name: "APP",
    eval($M_0$,$V'$,$s_0$),
    eval($M_1$,$V_0$,$s_1$),
    eval($#math.mono("rpoly")\(chevron.l V'|s_0 chevron.r,chevron.l V_0|s_1
    chevron.r)$,$V_1$,$s_2$), 
    eval($M_0 space M_1$,$V_1$,$s_2$)
  ))

The rank polymorphism procedures assume that values (applicable or otherwise)
are not ragged arrays.#footnote[Ragged arrays can be reconstructed using the BOX rule. For example 
$(lambda #h(-1pt) zilde .1),(lambda #h(-1pt) zilde .2,3),(lambda #h(-1pt) zilde .4,5,6)$. 
] To ensure that this assumption is true, values are not 
constructed with a single rule but with a small set. These rules can be found in
Appendix 1.

