# `guard-style`

$info$

This option determines where the `=` (or `->` in a `case` alternative or a multi-way `if`) goes when guards span several lines. With `trailing` (the default), it ends the line of the last guard and the body starts on the next line. With `leading`, it starts the line after the last guard, indented to where the body would start with `trailing`, followed by the body, which looks consistent with `comma-style: leading`. Guards that fit on one line are formatted the same way in both styles.

## Examples

```fourmolu-example-input
x :: Int -> (Int, Int)
x i
    | Just x <- const Nothing i
    , Just y <- Just i =
        (x, y)
```
```fourmolu-example-tab
Trailing
{ "guard-style": "trailing" }
```
```fourmolu-example-tab
Leading
{ "guard-style": "leading" }
```

For more examples, see the [test files](https://github.com/fourmolu/fourmolu/tree/main/data/fourmolu/guard-style).
