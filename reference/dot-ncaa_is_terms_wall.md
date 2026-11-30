# **Detect the stats.ncaa.org terms-and-conditions page**

Since late 2026 `stats.ncaa.org` redirects data pages to `/stats_terms`,
a form a visitor must tick "I agree" on before statistics are served.

## Usage

``` r
.ncaa_is_terms_wall(final_url, body)
```

## Arguments

- final_url:

  The response url after redirects.

- body:

  A character scalar: the response body (HTML) as text.

## Value

`TRUE` when the response is the terms page, else `FALSE`.
