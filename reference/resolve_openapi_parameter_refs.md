# Inline reusable OpenAPI parameter references

The public API page currently passes only `paths` to Swagger UI. Inline
reusable parameter definitions so that those consumers still receive the
parameter metadata when they omit `components`.

## Usage

``` r
resolve_openapi_parameter_refs(api_spec)
```

## Arguments

- api_spec:

  list: OpenAPI specification

## Value

list: OpenAPI specification with parameter references resolved
