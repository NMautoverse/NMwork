# Summarize a Nonmem run using PsN's sumo

Runs the PsN \`sumo\` command on a Nonmem output control stream and
returns the summary as text, or renders it to a pdf file.

## Usage

``` r
sumoPrint(file.lst, pdf = FALSE)
```

## Arguments

- file.lst:

  Path to the Nonmem output control stream. The file extension is
  replaced by \`.lst\`, so the input control stream (e.g. \`.mod\`) can
  be given as well.

- pdf:

  If \`FALSE\` (default) or \`NULL\`, the \`sumo\` output is returned as
  a character vector. If \`TRUE\`, the output is rendered to
  \`sumores.pdf\`. A character string is used as the name of the pdf
  file.

## Value

If \`pdf\` is \`FALSE\`, a character vector with the lines of the
\`sumo\` output. Otherwise, the path to the generated pdf file.

## Details

PsN must be installed, and \`sumo\` must be available on the system
path. Generating a pdf requires a working LaTeX installation (e.g. via
\`tinytex\`).

## Examples

``` r
if (FALSE) { # \dontrun{
res <- sumoPrint("models/run1.lst")
cat(res, sep = "\n")
} # }
```
