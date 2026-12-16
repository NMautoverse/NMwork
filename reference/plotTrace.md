# Plot parameter estimation iterations

Plot parameter estimation iterations

## Usage

``` r
plotTrace(
  file.mod,
  pars = NULL,
  label.by = "parameter",
  col.label = NULL,
  transform = FALSE,
  tableno = "all",
  data = NULL,
  return = "plot",
  ...
)
```

## Arguments

- file.mod:

  NONMEM model file, must be completed run

- pars:

  a parameter table to map NONMEM parameters to their labels

- label.by:

  a column in the parameter table which will be used for merging the
  parameter table and the parameter labels in the .ext file, as read by
  \`NMdata::NMreadExt()\`. usually this column is 'parameter' and has
  values such as 'THETA1', 'THETA2', .... , 'OMEGA(1,1)', 'OMEGA(2,2)',
  ... 'SIGMA(1,1)', etc.

- col.label:

  the column in the parameter table which we will use for labeling the
  plot panels.

- transform:

  If \`TRUE\`, apply the transformations in the \`trans\` column to the
  values before plotting. The \`trans\` column is taken from \`pars\` if
  available, otherwise from \`data\`.

- tableno:

  Passed to \`NMdata::NMreadExt()\`.

- data:

  Optional result of \`readTrace()\`. If provided, \`file.mod\`,
  \`tableno\` and \`...\` are not used, and \`pars\` is only used for
  \`transform\`.

- return:

  return "plot" (default) or "data" (formatted iterations in data.frame)

- ...:

  Passed to \`NMdata::NMreadExt()\`.

## See also

readTrace
