# Linear algebra

Module, vector space and matrix concepts, moved here from `lam.linearalgebra`.

## `left_module_element_c_weak` { #left_module_element_c_weak }

Models a left module \(M\) over a scalar ring \(R\). Scalar multiplication:
\(r \cdot m \to M\).

```cpp
template<typename M, typename R>
concept left_module_element_c_weak = additive_group_element_c_weak<M> and
                                     ring_element_c_weak<R> and requires(M m, R r) {
                                       { r * m } -> std::same_as<M>;
                                     };
```

## `right_module_element_c_weak` { #right_module_element_c_weak }

Models a right module \(M\) over a scalar ring \(R\). Scalar multiplication:
\(m \cdot r \to M\).

```cpp
template<typename M, typename R>
concept right_module_element_c_weak = additive_group_element_c_weak<M> and
                                      ring_element_c_weak<R> and requires(M m, R r) {
                                        { m * r } -> std::same_as<M>;
                                      };
```

## `module_element_c_weak` { #module_element_c_weak }

Models a module \(M\) that supports both left and right scalar multiplication (often
effectively a bimodule where the left and right actions are compatible, or a module over a
commutative ring where left and right are the same).

```cpp
template<typename M, typename R>
concept module_element_c_weak = left_module_element_c_weak<M, R> and right_module_element_c_weak<M, R>;
```

## `vectorspace_element_c_weak` { #vectorspace_element_c_weak }

Models a vector space \(V\) over a scalar field \(K\): it is a module over \(K\) (supporting
both left and right multiplication, per this library's conventions), and \(K\) is a field.

```cpp
template<typename V, typename K>
concept vectorspace_element_c_weak =
  module_element_c_weak<V, K> and field_element_c_weak<K>;
```

## `vector_c_weak` { #vector_c_weak }

Models a concrete vector container (like `lam::linalg::vector`).

```cpp
template<typename V>
concept vector_c_weak =
  requires {
    typename V::scalar_type;
    typename V::size_type;
  } and module_element_c_weak<V, typename V::scalar_type> and
  requires(V v, V::size_type i) {
    { v.size() } -> std::same_as<typename V::size_type>;
    { v[i] } -> std::convertible_to<typename V::scalar_type>;
  } and
  std::same_as<std::remove_cvref_t<decltype(std::declval<V>()[std::declval<typename V::size_type>()])>,
               typename V::scalar_type>;
```

## `linear_transformation_c_weak` { #linear_transformation_c_weak }

Models a linear transformation \(T : V \to W\): a map between two vector spaces that
preserves vector addition and scalar multiplication.

```cpp
template<typename F, typename V, typename W>
concept linear_transformation_c_weak =
  vectorspace_element_c_weak<V, typename V::scalar_type> &&
  vectorspace_element_c_weak<W, typename W::scalar_type> && requires(F f, V v) {
    { f(v) } -> std::convertible_to<W>;
  };
```

## `matrix_c_weak` { #matrix_c_weak }

Models a matrix (finitary linear transformation). Supports element access, row/column
dimensions, and row/column iterators.

```cpp
template<typename M, typename Scalar>
concept matrix_c_weak =
  vectorspace_element_c_weak<M, Scalar>
  && requires(M m, typename M::size_type i) {
       typename M::size_type;
       { m.rows() } -> std::integral;
       { m.cols() } -> std::integral;
       { m[i, i] } -> std::convertible_to<Scalar>;
       { m.row(i) };
       { m.col(i) };
     };
```

## `square_matrix_c_weak` { #square_matrix_c_weak }

Models a square matrix (rows == cols). Structural check: the type must have an
`is_square()` method.

```cpp
template<typename M, typename Scalar>
concept square_matrix_c_weak = matrix_c_weak<M, Scalar> && requires(M m) {
  { m.is_square() } -> std::same_as<bool>;
};
```

## `invertible_c_weak` { #invertible_c_weak }

Models an invertible matrix type. Structural check: the type must have `det()` and
`inverse()` methods. A runtime singularity check is still required.

```cpp
template<typename M, typename Scalar>
concept invertible_c_weak = square_matrix_c_weak<M, Scalar> && requires(M m) {
  { m.det() } -> std::convertible_to<Scalar>;
  { m.inverse() } -> matrix_c_weak<Scalar>;
};
```

## `representation_c_weak` { #representation_c_weak }

Models a representation of a group \(G\) on a vector space \(V\): a homomorphism
\(\rho : G \to \mathrm{GL}(V)\). For each \(g \in G\), \(\rho(g)\) is an invertible linear
transformation (automorphism) of \(V\).

```cpp
template<typename Rho, typename G, typename V>
concept representation_c_weak = requires(Rho rho, G g, V v) {
  { rho(g) } -> linear_transformation_c_weak<V, V>;
  { rho(g)(v) } -> std::same_as<V>;
};
```
