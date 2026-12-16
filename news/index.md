# Changelog

## NMwork 0.0.0.915

createPartamerTable gains support for abs in panel column. For thetas
missing panel, they will be called “other fixed effects”. If no thetas
have panel, they will all be called “Fixed Effects”.

NMplotBSV() updated with new ggplot2 syntax.

sumoPrint() is a new function that runs PsN’s `sumo` on a Nonmem output
control stream and returns the run summary as text. Optionally, the
summary is rendered to a pdf file.
