# skal

An interactive shell where commands pass Clojure data instead of text, like
Nushell with Clojure as the language.

    ls | where :size gt 10kb | sort-desc :size | select :name :size
    ps | top 5 :mem
    (->> (ps) (map :name) frequencies (sort-by val >) (take 3))
    git status

## Install

Needs Linux and [babashka](https://github.com/babashka/babashka#installation)
1.13.229 or newer.

    git clone https://github.com/doueng/skal ~/src/skal
    ln -s ~/src/skal/bin/skal ~/.local/bin/skal
    skal

## Example

    λ ls src/skal | stats :size
    key     value
    ──────  ───────
    count   33
    sum     233546
    mean    7077.15
    min     1181
    median  5917
    max     31265

A line starting with `(` is Clojure; anything else is a command, and a
`(form)` stage gets the data flowing in as its last argument. A bare keyword
is a stage too: `ls | :name` gives the names, and `ls | :name :size` keeps
those two columns, like `select :name :size`.

## Learn more

The guide, with examples and how it works: https://doueng.github.io/skal/

The prompt leads with λ; `(set-prompt-symbol! "$")` in
`~/.config/skal/init.clj` picks another symbol, and `set-prompt!` replaces
the prompt.

Type `help` at the prompt. `./check.sh` runs the tests. The timing gates
(the microbenchmarks against bench/baseline.json, skal.width's 1 us budget and
bench/bench.clj against fish and nu, held to bench/budgets.edn) fail on a
machine loaded by other work, so they are not in it: run `./check.sh --perf`
by hand on a quiet machine.

## Licence

MIT, see [LICENSE](LICENSE).
