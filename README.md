# Beta reduction graph renderer for untyped lambda calculus

Outputs beta-reduction digraph for the term given in stdin or file.

Supports abbreviations defined like `I = /x.x`.

```
cabal install

# Church numerals example
lambda-red-graph -c -f examples/church-num.lam > /tmp/church-num.dot && \
    dot /tmp/church-num.dot -Tsvg -o /tmp/church-num.svg && \
    xdg-open /tmp/church-num.svg

# Turing's fixedpoint combinator example
lambda-red-graph -n 30 -c -f examples/turing-comb.lam > /tmp/turing-comb.dot && \
    dot /tmp/turing-comb.dot -Tsvg -o /tmp/turing-comb.svg && \
    xdg-open /tmp/turing-comb.svg
```

