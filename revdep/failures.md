# tcpl ()

* GitHub: <https://github.com/USEPA/ctxR>
* Email: <mailto:feshuk.madison@epa.gov>

Run `revdepcheck::revdep_details(, "tcpl")` for more info

## Error before installation

### Devel

```

  There are binary versions available but the source versions are later:
              binary   source needs_compilation
bit64          4.8.0    4.8.6              TRUE
bitops         1.0-9    1.1-0              TRUE
bookdown        0.46     0.48             FALSE
bslib         0.10.0   0.12.0             FALSE
callr          3.7.6    3.8.0             FALSE
carrier      0.3.0.4    0.4.0             FALSE
chron         2.3-62   2.3-63              TRUE
...
package 'utf8' successfully unpacked and MD5 sums checked
package 'V8' successfully unpacked and MD5 sums checked
package 'vctrs' successfully unpacked and MD5 sums checked
package 'vdiffr' successfully unpacked and MD5 sums checked
package 'viridis' successfully unpacked and MD5 sums checked
package 'viridisLite' successfully unpacked and MD5 sums checked
package 'waldo' successfully unpacked and MD5 sums checked
package 'xfun' successfully unpacked and MD5 sums checked
package 'xml2' successfully unpacked and MD5 sums checked
package 'yaml' successfully unpacked and MD5 sums checked


Warning: unable to access index for repository https://bioconductor.org/packages/3.18/bioc/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/bioc/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/bioc/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/bioc/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/data/annotation/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/data/annotation/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/data/annotation/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/data/annotation/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/data/experiment/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/data/experiment/bin/windows/contrib/4.4/PACKAGES'
...
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/workflows/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/workflows/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/books/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/books/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/books/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/books/bin/windows/contrib/4.4/PACKAGES'
Package which is only available in source form, and may need
  compilation of C/C++/Fortran: 'rdtools'
installing the source packages 'bookdown', 'bslib', 'callr', 'carrier', 'cpp11', 'DBI', 'ggplot2', 'gridExtra', 'gt', 'httptest', 'httr', 'kableExtra', 'knitr', 'markdown', 'mirai', 'otel', 'pkgload', 'plotly', 'rmarkdown', 'rprojroot', 'rstudioapi', 'tinytex', 'withr'



```
### CRAN

```

  There are binary versions available but the source versions are later:
              binary   source needs_compilation
bit64          4.8.0    4.8.6              TRUE
bitops         1.0-9    1.1-0              TRUE
bookdown        0.46     0.48             FALSE
bslib         0.10.0   0.12.0             FALSE
callr          3.7.6    3.8.0             FALSE
carrier      0.3.0.4    0.4.0             FALSE
chron         2.3-62   2.3-63              TRUE
...
package 'utf8' successfully unpacked and MD5 sums checked
package 'V8' successfully unpacked and MD5 sums checked
package 'vctrs' successfully unpacked and MD5 sums checked
package 'vdiffr' successfully unpacked and MD5 sums checked
package 'viridis' successfully unpacked and MD5 sums checked
package 'viridisLite' successfully unpacked and MD5 sums checked
package 'waldo' successfully unpacked and MD5 sums checked
package 'xfun' successfully unpacked and MD5 sums checked
package 'xml2' successfully unpacked and MD5 sums checked
package 'yaml' successfully unpacked and MD5 sums checked


Warning: unable to access index for repository https://bioconductor.org/packages/3.18/bioc/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/bioc/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/bioc/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/bioc/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/data/annotation/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/data/annotation/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/data/annotation/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/data/annotation/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/data/experiment/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/data/experiment/bin/windows/contrib/4.4/PACKAGES'
...
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/workflows/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/workflows/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/books/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/books/bin/windows/contrib/4.4/PACKAGES'
Warning: unable to access index for repository https://bioconductor.org/packages/3.18/books/bin/windows/contrib/4.4:
  cannot open URL 'https://bioconductor.org/packages/3.18/books/bin/windows/contrib/4.4/PACKAGES'
Package which is only available in source form, and may need
  compilation of C/C++/Fortran: 'rdtools'
installing the source packages 'bookdown', 'bslib', 'callr', 'carrier', 'cpp11', 'DBI', 'ggplot2', 'gridExtra', 'gt', 'httptest', 'httr', 'kableExtra', 'knitr', 'markdown', 'mirai', 'otel', 'pkgload', 'plotly', 'rmarkdown', 'rprojroot', 'rstudioapi', 'tinytex', 'withr'



```
