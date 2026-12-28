# Search recursively for valid OTB installation(s) on Linux/macOS

Searches for executable OTB launchers, including standalone bundles
without a generic otbcli wrapper. Does not use GNU-specific find
options.

## Usage

``` r
searchOTBX(MP = "default", quiet = TRUE, maxdepth = 8L)
```

## Arguments

- MP:

  Search roots; NULL or default uses the same roots as findOTB().
  Otherwise, one or more mountpoints/roots.

- quiet:

  Logical.

- maxdepth:

  Maximum directory depth, enforced before descending.

## Value

data.frame with OTB installations (or FALSE).
