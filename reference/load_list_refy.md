# Load survey data from file list

Reads a list of survey files (e.g., .fst) and returns a named list of
data.tables, each with an id column. Used as the first step in the
pipeline after creating the file list.

## Usage

``` r
load_list_refy(input_list)
```

## Arguments

- input_list:

  Character vector of file paths (from create_full_list()).

## Value

Named list of data.tables, each with an id column.
