# Read and format parameter estimation iterations

Reads iterations from the \`.ext\` file of a Nonmem run and formats them
for plotting with \`plotTrace()\`. ISAMPLE pre-processing iterations are
removed, burn-in and SAEM iterations are identified, labels are added,
and fixed parameters are dropped.

## Usage

``` r
readTrace(
  file.mod,
  pars = NULL,
  label.by = "parameter",
  col.label = NULL,
  tableno = "all",
  ...
)
```

## Arguments

- file.mod:

  Nonmem model file. The \`.ext\` file is looked for next to it or in
  the latest \`\<model\>\_dirN\` sub-folder.

- pars:

  A parameter table used to label parameters (e.g. from
  \`createParameterTable()\`).

- label.by:

  Column used to merge \`pars\` with the iterations, usually
  "parameter".

- col.label:

  Column in \`pars\` to use as panel labels. Default is "label".

- tableno:

  Passed to \`NMdata::NMreadExt()\`.

- ...:

  Passed to \`NMdata::NMreadExt()\`.

## Value

A data.table of iterations with untransformed values. If \`pars\` has a
\`trans\` column, it is included so \`plotTrace()\` can transform the
values. The name of the label column is stored in the attribute
"col.label", which \`plotTrace()\` uses.
