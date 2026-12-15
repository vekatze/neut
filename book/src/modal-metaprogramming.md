# Modal Metaprogramming

Here, we'll see how to interact with the code type `'a`, which enables metaprogramming.

## Table of Contents

- [Stages and the Code Modality](#stages-and-the-code-modality)
- [Top-Level Meta Functions](#top-level-meta-functions)
- [Compile-Time Primitives](#compile-time-primitives)
- [Templates](#templates)
- [More Tools for Code](#more-tools-for-code)

## Stages and the Code Modality

Neut provides primitives that can only be used at compile time. By using them, we can perform special computations that are not available in ordinary runtime code.

To describe such compile-time parts of a program, Neut has the code type `'a` and the concept of _stages_. They can be understood in much the same way as `^a` and layers.

### Creating and Using Code

Given a term `e: a`, we can construct a term `quote {e}: 'a` as follows:

```neut
// stage n + 1
quote {
  // stage n
  e
}
```

Conversely, given a term `e: 'a`, we can construct a term `unquote {e}: a` as follows:

```neut
// stage n
unquote {
  // stage n + 1
  e
}
```

Every term in Neut has an integer called a stage. A variable defined at stage n can only be used at the same stage. For example, the following code is invalid because the variable `x` is defined at stage 0 but used at stage -1:

```neut
define bar() -> 'int {
  // here is stage 0 (The body of a `define` starts at stage 0)
  let x = 42; // ← `x` is defined at stage 0
  quote {
    // here is stage -1
    x // ← Error: `x` is used at stage -1 (≠ 0)
  }
}
```

You can use `quote` and `unquote` as follows:

```neut
define use-code-1() -> int {
  // stage 0
  unquote {
    // stage 1
    quote {
      // stage 0
      10
    }
  }
}

define use-code-2(x: 'int) -> 'int {
  // stage 0
  quote {
    // stage -1
    unquote {
      // stage 0
      x
    }
  }
}
```

`quote` can take attributes:

```neut
define use-code-3() -> actual 'int {
  quote actual {42}
}

define use-code-4() -> actual 'int {
  // the return type determines the attributes
  quote inferred {42} // == quote actual {42}
}
```

## Top-Level Meta Functions

`define-meta` defines a function at stage 1. It should look like the following:

```neut
define-meta duplicate(x: 'int) -> 'pair(int, int) {
  // stage 1
  quote {
    // stage 0
    let y = unquote {x};
    Pair(y, y)
  }
}
```

The following syntax sugar is available for calling a meta function:

```neut
define use-duplicate() -> pair(int, int) {
  duplicate::(10)
}

// ↓

define use-duplicate() -> pair(int, int) {
  unquote {duplicate(quote inferred {10})}
}
```

## Compile-Time Primitives

Neut provides some compile-time primitives that can only be used at stage 1 or above, including:

- `magic inspect-type(a)`, which inspects the type `a` and returns a structured value
- `magic compile-error(message)`, which reports a compile-time error

Using these primitives, we can write, for example, functions that behave differently depending on the given types, which would be hard to achieve in ordinary runtime code.

See [Compile-Time Primitives](./terms.md#compile-time-primitives) in Terms for the full list.

## Templates

`template` is a variant of `define` that generates specialized code at compile time:

```neut
template make-pair<a>(!x: a) -> pair(a, a) {
  // stage 0
  Pair(x, x)
}

define use-make-pair() -> unit {
  let v1 = make-pair(True);
  let v2 = make-pair(() => {Unit});
  do-something(v1, v2)
}

// ↓ compile

define make-pair-1(!x: bool) -> pair(bool, bool) {
  Pair(x, x)
}

define make-pair-2(!x: () -> unit) -> pair(() -> unit, () -> unit) {
  Pair(x, x)
}

define use-make-pair() -> unit {
  let v1 = make-pair-1(True);
  let v2 = make-pair-2(() => {Unit});
  do-something(v1, v2)
}
```

`template` is especially useful in combination with compile-time primitives. A typical use is a template that inspects a type at compile time and generates code by recursively handling its component types.

For example, consider the following code that doesn't use `template`:

```neut
// returns True if `x` equals `y`
define-meta eq-data<a>(x: '&a, y: '&a) -> 'bool {
  let t = magic inspect-type(a);
  match t {
  | Algebraic{..} =>
    // given an ADT value, compare every field of `x` and `y` using `eq-data`
    ..
  | Int64 =>
    quote {
      let x = magic cast(&a, int64, unquote {x});
      let y = magic cast(&a, int64, unquote {y});
      eq-int64(x, y)
    }
  | ..
  | _ =>
    magic compile-error("eq-data doesn't support the given type")
  }
}
```

This would diverge at compile time since generating code for a type such as `list(int)` requires generating code for the same type again.

`template` avoids this divergence by first specializing itself to its implicit arguments and memoizing the result. When the same implicit arguments appear again, the memoized instance is reused.

With `template`, `eq-data` can be written as follows:

```neut
template eq-data<a>(x: &a, y: &a) -> bool {
  unquote {
    let t = magic inspect-type(a);
    match t {
    | Algebraic{..} =>
      .. // compare every field of `x` and `y`
    | Int64 =>
      quote {
        let x = magic cast(&a, int64, x);
        let y = magic cast(&a, int64, y);
        eq-int64(x, y)
      }
    | ..
    | _ =>
      magic compile-error("eq-data doesn't support the given type")
    }
  }
}
```

This `eq-data` can be used as follows without diverging:

```neut
define use-eq(xs: &list(int), ys: &list(int)) -> bool {
  eq-data(xs, ys)
}
```

### Custom Instances

A `trope` groups custom instances of top-level templates:

```neut
template describe<a>(_: a) -> unit {
  print("<value>")
}

trope terse {
  template describe<bool>(_: bool) -> unit { // a := bool
    print("<bool>")
  }

  template describe<int>(_: int) -> unit { // a := int
    print("<int>")
  }

  ...
}
```

The `template` entries in a `trope` are used only where the `trope` is enabled by `invoke`:

```neut
define example() -> unit {
  describe(True); // -> "<value>"
  let _ = {
    invoke terse;
    describe(True) // -> "<bool>"
  };
  describe(True) // -> "<value>"
}
```

Inside `invoke`, a matching entry is used as the instance of the template.

When several entries match the same template and implicit arguments, the later entry takes priority.

## More Tools for Code

### Embedding Compile-Time Results into Code

Sometimes you want to embed a compile-time calculation result into code without changing the current stage. For this, Neut provides `promote`:

```neut
import {
  core::string {from-text},
}

define-meta make-message<a>() -> 'unit {
  let t = magic show-type(a);
  quote {
    print(from-text(unquote {promote {t}}))
  }
}
```

Here, `magic show-type(a)` runs at compile time. The generated code prints its result.
