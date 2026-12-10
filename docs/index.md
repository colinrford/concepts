# lam.concepts

Experimental concepts for use in [LAM](https://github.com/colinrford/lam), shipped as the
C++23 module `lam.concepts`.

!!! warning "Work in progress"
    This is public but very much a work in progress. These are probably not the
    concepts you are looking for (yet!).

## Naming

All concepts are declared with a `_c` suffix to distinguish them from types. Many also carry
`_weak`: concepts are limited in what they can check (syntax, not values), and with time the
aim is to remove the `_weak` appendage.

Everything public lives in `lam::concepts::experimental`.

## What's here

| Area | Contents |
| --- | --- |
| [Algebraic structures](reference/algebraic.md) | group, ring and field element concepts |
| [Algebraic traits](reference/algebraic-traits.md) | `algebraic_traits<Op>` and its detection helpers |
| [Linear algebra](reference/linear-algebra.md) | module, vector space, vector, matrix, linear map, representation |

## License

Licensed under any of the following, at the consumer's choice:

- Apache 2.0 with LLVM Exception
- MIT License (MIT)
- Boost Software License 1.0 (BSL-1.0)
