# **Stop on the stats.ncaa.org terms-and-conditions page**

**Stop on the stats.ncaa.org terms-and-conditions page**

## Usage

``` r
.ncaa_abort_terms_wall(url, call = rlang::caller_env())
```

## Arguments

- url:

  The url that was requested.

- call:

  The calling environment, for the error message.

## Value

Never returns; signals an error of class `baseballr_ncaa_terms_error`
(and `baseballr_error`).
