
= PLPDI Mini-Project HXL407 2026

#let languageName = "Molamola"
https://git.cs.bham.ac.uk/hxl407/plpdi-mini-project 79896d742e0e6e66cde037c46fe1e966ac67f481

== Informal Description

#languageName is a untyped lambda calculus fused with an "Array Programming
Language". Array programming, descending from Keneth Iverson's APL, is one of the
lesser known programming paradigms; defined by: high dimensional arrays as the
primary data structure, rank polymorphism and a tendency to be terse.
These features allow programmers to express unique solutions to problems and
build algorithms in concise and clear ways (assuming you already know the
meaning of the glyphs).  #languageName is my
attempt to combine the expressive powers of these two paradigms into an unholy
"Frankenstein-ian" creature.

=== Rank polymorphism

In the array language sphere
the "Rank" of an array is simply the number of dimensions (eg: Vectors are rank
1, Scalars are Rank 0, etc), so "Rank polymorphism" is the idea that
computations implicitly extend to higher dimensional data. For example, a
function `greyscale` that operates on length 3 vectors representing RGB values
and returns a scalar, could also be applied to a `1024x2048x3` array
representing an RGB image and return a `1024x2048` array. The
`greyscale` function expects a vector input so when applied to a higher
dimensional object it is applied to each vector that makes up the image and the
results are combined. `5 + 1 2 3 4 5` #math.arrow.r.double `6 7 8 9 10`

=== Quirks of #languageName

Unlike most other array programming languages, #languageName allows you to
create arrays of functions, opening up potential for MIMD (multiple instruction
multiple data) based algorithms. This is a natural consequence of partial
function application on arrays, as partially applying a multi-argument function
to each element of an array should naturally result in an array of unique
functions. It is also worth noting that the shape alignment rules are less strict than
other array languages. As long
as the arguments have the appropriate ranks, their shapes will be made to
conform. Leading to behaviour like:
`0 1 + 2 3 4` #math.arrow.r.double `0 1 0 1 0 1 + 2 3 4 2 3 4`

== Formal Description

#include "./formal-description.typ"

== Implementation Details

To evaluate a file: `cabal run exes -- run myfile.txt`. Examples can be found in the `examples/` directory.

The interpreter is written in Haskell,  using the Megaparsec library to build
the parser. I chose to use this library as I was already familiar with it from a
previous project. The parser converts source code into an initial abstract
syntax tree (confusingly referred to as the "Concrete Syntax Tree (CST)" in the
interpreter's source code) that matches closely with the naïve CFG for the
language. Then the Concrete Syntax Tree is transformed into the abstract syntax
tree that matches the syntax laid out above. This transformation stage is where
a few syntactic sugar conveniences are added. Finally the abstract syntax tree
is evaluated using a recursive interpreter based off the big step operational
semantics described above. For a more detailed introduction to the concrete syntax, see Appendix 2.

The alignment of my formal semantics and interpreter implementation is evidenced
by a suite of property tests built using the QuickCheck library. These tests can
be run using `cabal run exes -- test`. Note that due to my implementation's poor
performance of the `rpoly` procedure on large arrays, these tests have a
tendency to time out. I attempted to remedy this by using the Parallel library
but I suspect I have just changed the source of the performance issues to
excessive multithreading overhead.
Floating point numbers use the standard `Float` haskell type.

== Reflection

No generative AI has been used in this project and all the work here is my own.
However, the concept for this language is inspired by
the Remora programming language. The
key distinctions are that Remora is statically typed (with a dependent type
system), wheras #languageName has no type system and #languageName has a very
different way of constructing arrays.

== Appendix 1: Additional rules

#include "./appendix_1.typ"


== Appendix 2: A brief rundown of the concrete syntax

#include "./appendix_2.typ"
