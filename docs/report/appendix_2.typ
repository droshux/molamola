#import "./formal-description.typ": zilde
Arrays are constructed using Fix (`[...]`) and "Tie" (`_`).
Tie is transformed into the concatenation operator described above with some
additional conveniences:
- Tie of two scalars is a vector: `1_2` transforms to ${1},{2}$
- If the rank of one argument is one less than the rank of the other, then the lower
  ranked argument is fixed. This allows `1_(2_3)` to transform into
  ${1},{2},{3}$ (meaning that tie is associative, just like concatenation).
Note that the ranks are determined at transformation time, if one of the
argument ranks cannot be determined at this point no convenience is used.
Arguments to tie do not have to be float literals: although tie has the highest
precedence so you may need to use brackets. You can however, use unary
operators within tie, importantly the "Negate" unary operator (`1_-2_3`) as 
_floating point literals are positive_.

The next highest precedence is function applicaton, function application is left
associative and has no operator (just juxtaposition). `ab1_2_3` reads as "apply
a to b, then apply the result to `1_2_3`".

The third highest precedence is binary and unary operators, these are right
associative (as is standard for array languages) meaning that `1-2+3` evaluates
to `-4`. Users unfamiliar with array languages may be caught out by using `%`
for divide (inspired by J) and the dual use of `;`/`:` as max/min in binary
("dyadic" in the array lingo) context and floor/ceiling in unary ("monadic" in
the array lingo) context. These binary/unary operators are automatically wrapped
in lambdas (with expected rank zero) in the transformation step if the
transformer is not certain they are only applied to scalars.

Special attention should be paid to the `,` binary operator: this is an infix
function application operator that (like other operators) associates right
(`a,bc` is equivalent to `a(bc)`). Haskell users will recognise this as the `$`
operator, and plays the same role of reducing parenthesis clutter. 

The lowest precedence construct is the ternary: `?abc` which evaluates to `b` if
`a` is one and `c` if `a` is zero. To avoid ambiguity, the three arguments have
the same limitations as tie.

Finally, `.` is the symbol for the empty array ($zilde$).

If you've noticed an unwillingness to use `/`, that is because I am saving it
for a potential future primitive reduction operator.

=== Writing functions

Functions are anonymous only, written using curly brackets surrounding
information about the expected rank and a function body. Single lowercase
letters refer to the arguments to the function (notably not acting as indices). 
For example: `{1 0|a+b}` transforms to $lambda 1.lambda 0.hat(1)+hat(0)$. If no
expected rank info is provided for a variable, it is assumed to expect scalars
(eg: `{b}` is `{0 0|b}` transforming to $lambda 0.lambda 0.hat(0)$). If your
function requires more than 26 arguments, you are doing something very silly.

What happens if the function body references no variables? The function is
assumed to take one argument, of expected rank $zilde$. So `{5}` transforms to
$lambda #h(-1pt) zilde.5$. This makes the syntax for ragged arrays particularly adorable:
`{1}_{2_3}_{4_5}`, simply replace the square brackets with curly ones.

To reference variables of an outer function from an inner function, use one or
more apostrophes ("primes") after the letter, with each prime reaching up
additional layer. For example `{{a+b'}} 5 6` reduces to `{a+6}`.

To write recursive functions: you can use `@` to reference the function itself,
and of course you can use primes to reference containing functions.
Try playing around with applying `{{@'}_{@'}}` to `.` over and over again to see
some interesting results.
