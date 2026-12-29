# Packages

A package is the unit of imports and exports in Bosatsu.
A [library](library.html) can contain many packages. They can depend
on each other as long as those dependencies form no cycles.

## Source files and packages

Begin a file with the name of its package. Names are private by
default. Here `Animals/Favorites` exports the type `Animal`, its
constructor and the list `mammals`.

```bosatsu
package Animals/Favorites

export (Animal(), mammals)

struct Animal(name: String)
mammals = [Animal("elephant"), Animal("whale")]
```

In a second file, import the names you need. `Animals/Report`
uses both exports but only publishes `most_fav`.

```bosatsu
package Animals/Report

from Animals/Favorites import Animal, mammals
export most_fav
exposes ()

most_fav = match mammals:
  case [Animal(name), *_]: name
  case []: "who knows?"
```

Read the header to see how this package fits into the program.

- `from … import` lists the names it uses from other packages.
  [Predef](#the-bosatsu-predef) is available implicitly.
- `export` lists the names other packages can import from this one.
  Here the only one is `most_fav`.
- `exposes` lists the other packages, apart from Predef, whose types
  appear in the public interface. The empty list `()` tells you
  `Animals/Favorites` is an implementation detail.

## Public dependencies

`Animals/Report` uses `Animal` internally, but clients only see a
`String`. Now export the list itself. Its type, `List[Animal]`, makes
`Animals/Favorites` part of the public interface, so declare that
dependency with `exposes` after `export`.

```bosatsu
package Animals/Public

from Animals/Favorites import mammals
export favorites
exposes Animals/Favorites

favorites = mammals
```

Omitting `exposes` means `exposes ()`. The compiler checks the list
against the types of the exports, including inferred types. Remove
`exposes Animals/Favorites` above and `check` reports a
[missing declaration](compiler_errors.html#exposes-mismatch), even
though the name `Animal` never appears in the file. Listing a package
that the API doesn't use is also an error.

A client can import `favorites` and let the compiler infer its type
from the exposed interfaces. To write `Animal` in a type annotation
or pattern, import that name from `Animals/Favorites` too.
See [how to keep a dependency private across libraries](dependencies.html#decide-who-needs-the-dependency).

## The Bosatsu Predef

Every package has access to [`Bosatsu/Predef`](generated/core_alpha/Bosatsu/Predef.html).
It includes `Int`, `String`, `List`, `Option`, `Dict`, `Set` and their functions.
It also defines [`Test`](language_testing.html#testing), `Assertion` and `TestSuite`.

You can still import Predef names explicitly.

Group imports with parentheses and rename with `as`. Even an operator
is a function you can pass to a fold.

```bosatsu
package Shop/Totals

from Bosatsu/Predef import (foldl_List as foldl, add as operator +)
export total

def total(prices: List[Int]) -> Int:
  prices.foldl(0, operator +)
```

## Exporting constructors

Use `Type()` to export a type with its constructors. Export just `Type`
to let callers name the type while keeping its representation private.

```bosatsu
package Great/Types

export ClearOption(), OpaqueOption, fold_option, none_option, some_option

enum ClearOption:
  CNone, CSome(get)

enum OpaqueOption:
  ONone, OSome(get)

none_option = ONone
def some_option(a): OSome(a)

def fold_option(opt, if_none, if_some):
  match opt:
    case ONone: if_none
    case OSome(a): if_some(a)
```

A client can match on `CNone` or `CSome` directly. For `OpaqueOption`
it must use `none_option`, `some_option` and `fold_option`. You can
change how `OpaqueOption` is represented without changing client code.

## Value usage requirements

The compiler starts from three kinds of values and follows the
names each one uses, including indirect uses.

1. an exported value
1. the package main value (the last top-level value in the package)
1. the [package test entry](language_testing.html#test-discovery)
   - if no `Bosatsu/Prog::ProgTest` exists, the last top-level
     `Bosatsu/Predef::Test`
   - if one or more `ProgTest` values exist, the last top-level `ProgTest`

If a top-level value is not reachable from any of those starting points, compilation
fails with an unused-value error.

This rule is intentional. Unused names are often caused by typos, mistaken
refactors, or dead code that is no longer needed. Requiring explicit reachability
adds a small amount of friction that catches these issues early.

To discard a result explicitly, bind it to `_`.

```bosatsu
_ = some_expression
```
