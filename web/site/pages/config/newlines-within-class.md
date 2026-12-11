# `newlines-within-class`

$info$

This option sets the number of blank lines between declarations in class and instance bodies. When this option is set to `null` (the default), uses the same value as `newlines-between-decls`.

## Examples

```fourmolu-example-input
class Shape a where
  area :: a -> Double

  perimeter :: a -> Double

instance Shape Double where
  area r = pi * r * r

  perimeter r = 2 * pi * r
```
```fourmolu-example-tab
Same as newlines-between-decls
{ "newlines-between-decls": 2, "newlines-within-class": null }
```
```fourmolu-example-tab
With 1 newline
{ "newlines-between-decls": 2, "newlines-within-class": 1 }
```

For more examples, see the [test files](https://github.com/fourmolu/fourmolu/tree/main/data/fourmolu/newlines-within-class).

## See also

* [`newlines-between-decls`](/config/newlines-between-decls)
* [`respectful`](/config/respectful)
