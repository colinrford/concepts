# Algebraic structures

Operator-overloaded, weak syntactic requirements modelling group, ring and field
elements. They check that expressions are well-formed and have the right types; they do
**not** check values (associativity, distributivity, identities, and so on).

## Building blocks

These live in `internals` and are not exported, but the exported concepts are built from them.

### `has_additive_identity_c_weak` { #has_additive_identity_c_weak }

```cpp
template<typename T>
concept has_additive_identity_c_weak =
requires {
  { T(0) } -> std::same_as<T>;
} || requires {
  { T::zero() } -> std::same_as<T>;
};
```

### `has_multiplicative_identity_c_weak` { #has_multiplicative_identity_c_weak }

```cpp
template<typename T>
concept has_multiplicative_identity_c_weak =
requires {
  { T(1) } -> std::same_as<T>;
} || requires {
  { T::one() } -> std::same_as<T>;
};
```

### `has_multiplicative_inverse_c_weak` { #has_multiplicative_inverse_c_weak }

For a true multiplicative group, you only need an identity (`1` or `one()`), an inverse
\(g^{-1}\), and closure under multiplication. Division is derived:
\(g / h = g \cdot h^{-1}\).

```cpp
template<typename G>
concept has_multiplicative_inverse_c_weak =
  requires(G g) {
    { inv(g) } -> std::same_as<G>;
  } or requires(G g) {
    { g.inverse() } -> std::same_as<G>;
  } or requires(G g) {
    { G(1) / g } -> std::same_as<G>;
  } or requires(G g) {
    { G::one() / g } -> std::same_as<G>;
  };
```

### `has_division_c_weak` { #has_division_c_weak }

For fields, division (except by zero) is always defined. Division is derived from the
inverse, \(g / h = g \cdot h^{-1}\), but for practical use explicit division syntax may be
wanted.

```cpp
template<typename K>
concept has_division_c_weak =
  requires(K a, K b) {
    { a / b } -> std::same_as<K>;
  } or requires(K a, K b) {
    { div(a, b) } -> std::same_as<K>;
  } or requires(K a, K b) {
    { a.divide(b) } -> std::same_as<K>;
  };
```

## Exported concepts

### `additive_group_element_c_weak` { #additive_group_element_c_weak }

```cpp
template<typename G>
concept additive_group_element_c_weak = has_additive_identity_c_weak<G> and
requires(G g, G h, G k)
{
  { -g } -> std::same_as<decltype(g)>;
  { g + h } -> std::same_as<decltype(h + g)>;
  { g - h } -> std::same_as<decltype(h - g)>;
  { (g + h) + k } -> std::same_as<decltype(g + (h + k))>;
};
```

### `multiplicative_group_element_c_weak` { #multiplicative_group_element_c_weak }

```cpp
template<typename G>
concept multiplicative_group_element_c_weak =
  has_multiplicative_identity_c_weak<G> and
  has_multiplicative_inverse_c_weak<G> and
  requires(G g, G h, G k)
  {
    { g * h } -> std::same_as<decltype(h * g)>;
    { (g * h) * k } -> std::same_as<decltype(g * (h * k))>;
  };
```

### `group_element_c_weak` { #group_element_c_weak }

Satisfied by either an additive or a multiplicative group element.

```cpp
template<typename G>
concept group_element_c_weak = additive_group_element_c_weak<G>
                            or multiplicative_group_element_c_weak<G>;
```

### `ring_element_c_weak` { #ring_element_c_weak }

```cpp
template<typename R>
concept ring_element_c_weak = additive_group_element_c_weak<R>
                           and has_multiplicative_identity_c_weak<R>
                           and requires(R r, R s, R t)
{
  { r * s } -> std::same_as<decltype(s * r)>;
  { (r * s) * t } -> std::same_as<decltype(r * (s * t))>;
  { r * (s + t) } -> std::same_as<decltype(r * s + r * t)>;
  { (r + s) * t } -> std::same_as<decltype(r * t + s * t)>;
};
```

### `field_element_c_weak` { #field_element_c_weak }

```cpp
template<typename K>
concept field_element_c_weak = ring_element_c_weak<K>
                            and multiplicative_group_element_c_weak<K>
                            and has_division_c_weak<K>;
```
