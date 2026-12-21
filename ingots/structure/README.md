# structure

Containers, scan, and the number-theoretic transform in Fe, after Elliott,
"Generic Functional Parallel Algorithms: Scan and FFT" (ICFP 2017). The
transform runs on native and WebAssembly targets over small prime fields and
checks cleanly on `Target::Gpu` without bare `u64`. The negative-wrap product
used by lattice schemes is built on it.

## Meaning

Every container is a representable functor: a value of `S<A>` is a function
from a finite index set `Ix(S)` to `A`, with one shape and no empty case.

| Container | Index set | Size |
|---|---|---|
| `Par1` | `{0}` | 1 |
| `Pair` | `{0, 1}` | 2 |
| `Prod<L, R>` | `Ix(L) + Ix(R)` | `\|L\| + \|R\|` |
| `Comp<G, F>` | `Ix(G) x Ix(F)` | `\|G\| * \|F\|` |
| `RPow<H, N>` | `Ix(H)^N`, outermost factor first | `\|H\|^N` |
| `LPow<H, N>` | `Ix(H)^N`, innermost factor first | `\|H\|^N` |
| `Bush<N>` | `Ix(Bush<N-1>)^2`, `Ix(Bush<0>) = {0, 1}` | `2^(2^N)` |

`RPow`, `LPow`, and `Bush` are computed by compile-time type functions over
`Par1`, `Pair`, and `Comp`. User-defined unary structs can derive the container
and transform traits through `ByRepr` (`with (ByRepr)` for shape-preserving
traits, `with (ByRepr<Out>)` for `Fft` and `CircuitFft`). Positions have a flat
order (row-major, outer container first), which `from_array`, `to_array`, and
`Index::at` use. The transform of a container of shape `S` has shape `Out(S)`,
with `Out(Comp<G, F>) = Comp<Out(F), Out(G)>`; the output is in natural order
with no bit reversal.

## Layout

| Module | Contents |
|---|---|
| `field` | `Field` (with `uses E`), `NttField` (with `uses NttE`), `Exponent`, `pow_by`, `pow_size` |
| `field32` | `Fp16`, `Mont31<P, G>`, `BabyBear31` over `std::root::WideningMul`, pure-`u32` `babybear_root` |
| `field64` | `Fp<P, G>`, `F17`, `BabyBear`, `pow`, `from_u64s` (gated off `Target::Gpu`) |
| `exchange` | Canonical exchange helpers |
| `monoid` | `Monoid<A>` (with `uses E`), `Sum`, `Product`, `Count` |
| `blocks` | `Par1`, `Pair`, `Prod`, `Comp`, `Ap` |
| `shapes` | `RPow`, `LPow`, `Bush` |
| `container` | `Shape`, `MapUnder`, `Zip`, `Repeat`, `Transpose`, `LScan`, `Container`, `Index` |
| `fft` | `Fft`, `CircuitFft`, `powers`, `inverse`, `negacyclic_mul` |
| `circuit` | `TraceStep`, `Wire` |
| `schedule` | `PairRecord`, `Schedule`, `fft_schedule`, `lower_schedule` |
| `stage` | `RadixTree`, `Layer`, `stages`, `phase`, `destinations` |
| `flat` | `iota`, `from_array`, `to_array`, `dft`, `negacyclic_direct`, `check_shape`: conversions and oracles |
| `byrepr` | `ByRepr<O = NoOut>` representation-directed derive provider |

## Tests

Each test ingot under `tests/` depends on `structure`:

    fe test --backend native ingots/structure/tests/laws
    fe test --backend native ingots/structure/tests/byrepr
    fe test --backend native ingots/structure/tests/rpow      # also lpow, bush, babybear, round_trip, nega, field

`tests/gpu_check` verifies that the pure-`u32` core (`BabyBear31`, `Mont31`,
`babybear_root`, `Prod`, `Fft`, `LScan`, `ByRepr`) checks cleanly under
`Target::Gpu` without requiring `std::root::U64`.

## Workarounds

- `MapUnder`: until closures can borrow non-copyable views, `Comp<G, F>` maps
  through `map_under` instead of a capturing closure.
- `Ap<X, K>`: stands for `X<K>` where `X` is a computed or associated container.
- `inverse` and `negacyclic_mul` state `<<S as Fft>::Out as Fft>::Out: Container`
  explicitly while depth-two associated bounds remain explicit.
- Size agreement (`S::SIZE == N`) is checked by a run-time `assert` in `from_array`.
