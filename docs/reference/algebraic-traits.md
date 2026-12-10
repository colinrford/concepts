# Algebraic traits

A type-level typeclass pattern. `algebraic_traits<Op>` associates algebraic metadata with a
binary operation `Op`. Modules specialize it for concrete operations (for example
`std::plus<void>`, `std::multiplies<void>`) to declare:

| Member | Meaning |
| --- | --- |
| identity type | \(\mathrm{Op}(e, x) = x\) |
| annihilator type | \(\mathrm{Op}(z, x) = z\) |
| commutativity | \(\mathrm{Op}(a, b) = \mathrm{Op}(b, a)\) |
| associativity | \(\mathrm{Op}(\mathrm{Op}(a, b), c) = \mathrm{Op}(a, \mathrm{Op}(b, c))\) |

## `algebraic_traits` { #algebraic_traits }

The primary template. Unspecialized means the operation has no declared structure.

```cpp
export template<typename Op>
struct algebraic_traits
{
  static constexpr bool specialized = false;
};
```

## Detection helpers { #detection-helpers }

```cpp
export template<typename Op>
constexpr bool has_identity_v = internals::has_identity_trait<Op>::value;

export template<typename Op>
constexpr bool has_annihilator_v = internals::has_annihilator_trait<Op>::value;
```

`has_identity_v<Op>` is `true` when `algebraic_traits<Op>::identity_type` names a type;
`has_annihilator_v<Op>` is `true` when `algebraic_traits<Op>::annihilator_type` does.
