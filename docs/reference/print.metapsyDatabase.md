# Print `metapsyDatabase` objects

Prints the dataset stored in objects returned by
[`getData()`](getData.md) (if `include.metadata = TRUE`). By default,
all rows are printed.

## Usage

``` r
# S3 method for class 'metapsyDatabase'
print(x, first = NULL, last = NULL, ...)
```

## Arguments

- x:

  An object of class `metapsyDatabase`, imported using
  [`getData()`](getData.md).

- first:

  `numeric`. Print only this number of rows from the start of the
  dataset.

- last:

  `numeric`. Print only this number of rows from the end of the dataset.

- ...:

  Additional arguments (not used).

## Author

Mathias Harrer <mathias.h.harrer@gmail.com>, Paula Kuper
<paula.r.kuper@gmail.com>, Pim Cuijpers <p.cuijpers@vu.nl>
