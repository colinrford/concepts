# Getting started

`lam.concepts` is a named C++23 module that uses `import std;`. You need a compiler and
standard library with module support, CMake ≥ 3.31.6 (CMake 4.x recommended) and Ninja.
CI builds with Clang 23 + libc++, GCC 16 + libstdc++, and MSVC.

## Build and install

```sh
cmake -S . -B build -G Ninja -DCMAKE_BUILD_TYPE=Release
cmake --build build
ctest --test-dir build --output-on-failure
cmake --install build --prefix /usr/local
```

With libc++, point CMake at the standard library module manifest, for example
`-DCMAKE_CXX_STDLIB_MODULES_JSON=/usr/lib/llvm-23/lib/libc++.modules.json`.

The install lays out:

| What | Where (prefix `/usr/local`) |
| --- | --- |
| Library | `lib/liblam_concepts.a` |
| CMake package | `lib/cmake/lam_concepts/` |
| Module interface | `include/lam/concepts/` |

### Conan

```sh
conan create .
```

Then `requires = "lam_concepts/<version>"` in a consumer recipe.

## Use from CMake

```cmake
find_package(lam_concepts REQUIRED)
set_target_properties(lam_concepts::concepts PROPERTIES
  CXX_MODULE_STD ON CXX_EXTENSIONS OFF)

target_link_libraries(my_target PRIVATE lam_concepts::concepts)
```

Within the lam tree, `lam_find_dependency(lam_concepts)` from `cmake/LamModule.cmake` does both
steps.

## Use from C++

```cpp
import std;
import lam.concepts;

namespace lc = lam::concepts::experimental;

static_assert(lc::field_element_c_weak<double>);
static_assert(lc::ring_element_c_weak<int>);
```

## Build configuration

The module exports a `:config` partition that records how the library was built. CMake
writes it into the build directory from `concepts_config.cppm.in` during the build, and
rewrites it whenever the template changes or git `HEAD` moves, so `git_hash` stays current.
The `concepts_config_dump` test prints it:

```sh
./build/bin/concepts_config_dump
```
