# Reference overview

All public concepts are in `lam::concepts::experimental`. Each one is an exported alias of
an implementation in `lam::concepts::experimental::internals`.

## Refinement

An arrow `A → B` means *B* requires *A*.

```mermaid
graph TD
  addid[has_additive_identity] --> agrp[additive_group_element]
  mulid[has_multiplicative_identity] --> mgrp[multiplicative_group_element]
  mulinv[has_multiplicative_inverse] --> mgrp
  agrp --> grp[group_element]
  mgrp --> grp
  agrp --> ring[ring_element]
  mulid --> ring
  ring --> field[field_element]
  mgrp --> field
  div[has_division] --> field

  agrp --> lmod[left_module_element]
  ring --> lmod
  agrp --> rmod[right_module_element]
  ring --> rmod
  lmod --> mod[module_element]
  rmod --> mod
  mod --> vs[vectorspace_element]
  field --> vs
  mod --> vec[vector]
  vs --> lin[linear_transformation]
  vs --> mat[matrix]
  mat --> sq[square_matrix]
  sq --> inv[invertible]
  lin --> rep[representation]
```

`group_element` takes either the additive or the multiplicative route. The `_c_weak`
suffixes are left off the diagram.

## Every exported name

| Name | Parameters | Page |
| --- | --- | --- |
| `additive_group_element_c_weak` | `G` | [Algebraic](algebraic.md#additive_group_element_c_weak) |
| `multiplicative_group_element_c_weak` | `G` | [Algebraic](algebraic.md#multiplicative_group_element_c_weak) |
| `group_element_c_weak` | `G` | [Algebraic](algebraic.md#group_element_c_weak) |
| `ring_element_c_weak` | `R` | [Algebraic](algebraic.md#ring_element_c_weak) |
| `field_element_c_weak` | `K` | [Algebraic](algebraic.md#field_element_c_weak) |
| `algebraic_traits` | `Op` | [Traits](algebraic-traits.md#algebraic_traits) |
| `has_identity_v` | `Op` | [Traits](algebraic-traits.md#detection-helpers) |
| `has_annihilator_v` | `Op` | [Traits](algebraic-traits.md#detection-helpers) |
| `left_module_element_c_weak` | `M, R` | [Linear algebra](linear-algebra.md#left_module_element_c_weak) |
| `right_module_element_c_weak` | `M, R` | [Linear algebra](linear-algebra.md#right_module_element_c_weak) |
| `module_element_c_weak` | `M, R` | [Linear algebra](linear-algebra.md#module_element_c_weak) |
| `vectorspace_element_c_weak` | `V, K` | [Linear algebra](linear-algebra.md#vectorspace_element_c_weak) |
| `vector_c_weak` | `V` | [Linear algebra](linear-algebra.md#vector_c_weak) |
| `linear_transformation_c_weak` | `F, V, W` | [Linear algebra](linear-algebra.md#linear_transformation_c_weak) |
| `matrix_c_weak` | `M, Scalar` | [Linear algebra](linear-algebra.md#matrix_c_weak) |
| `square_matrix_c_weak` | `M, Scalar` | [Linear algebra](linear-algebra.md#square_matrix_c_weak) |
| `invertible_c_weak` | `M, Scalar` | [Linear algebra](linear-algebra.md#invertible_c_weak) |
| `representation_c_weak` | `Rho, G, V` | [Linear algebra](linear-algebra.md#representation_c_weak) |
