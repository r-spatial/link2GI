# Select "newest" OTB installation row index

Heuristic: parse a version-like token from binDir/baseDir path. If none
can be parsed, select by lexical path order.

## Usage

``` r
getrowotbVer(paths)
```

## Arguments

- paths:

  Character vector of binDir paths.

## Value

Integer row index (1..length(paths))
