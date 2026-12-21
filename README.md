# r4ss: R code for Stock Synthesis

[![release date](https://img.shields.io/github/last-commit/r4ss/r4ss)](https://github.com/r4ss/r4ss/commits/main)
[![call-r-cmd-check](https://github.com/r4ss/r4ss/actions/workflows/call-r-cmd-check.yml/badge.svg)](https://github.com/r4ss/r4ss/actions/workflows/call-r-cmd-check.yml)
[![coverage](https://img.shields.io/endpoint?url=https://raw.githubusercontent.com/r4ss/r4ss/refs/heads/badges/coverage-badge.json)](https://github.com/r4ss/r4ss/tree/badges)

Stock Synthesis is a fisheries stock assessment model written in ADMB by
Rick Methot. The Stock Synthesis software and many other associated
materials are available in the [Stock Synthesis GitHub repository](https://github.com/nmfs-ost/ss3-source-code) and other repositories under the [nmfs-ost organization](https://github.com/nmfs-ost).
The r4ss package is a collection of R functions for interacting with
Stock Synthesis. It is based on the original work of Ian Stewart begun
around 2005 and released as an open source R package in 2009. The
package has a long list of authors and has benefited from a large
community of users making suggestions and reporting issues.

*This code comes with no warranty or guarantee of accuracy. It merely
represents an ongoing attempt to integrate output plotting, statistics
and diagnostics. It is absolutely necessary that prior to use with a new
application, the user checks the output manually to verify that there
are no plotting or statistical bugs which could incorrectly represent
the output files being analyzed.*

## Installation

For reproducible assessments, install a tagged [r4ss release](https://github.com/r4ss/r4ss/releases)
instead of the moving `main` branch. The commands below use `v1.56.0` as an
example; substitute the tag used by your assessment. Record the matching
[SS3 release](https://github.com/nmfs-ost/ss3-source-code/releases), executable
checksum, R version, and package versions. Compatibility with future R,
dependencies, or Stock Synthesis builds is not guaranteed.

If dependency versions conflict, retry in a fresh R session with a separate
project library rather than deleting packages from your shared library.

```S
# option 1: install via {pak}
install.packages("pak")
pak::pkg_install("r4ss/r4ss@v1.56.0")

# option 2: install via {remotes}
install.packages("remotes")
remotes::install_github("r4ss/r4ss", ref = "v1.56.0")
```

Once you have installed the r4ss package, it can be loaded using:

```S
library(r4ss)
```

Note that the r4ss is no longer hosted on CRAN and 
the files there just point to the GitHub location.

To get notifications about r4ss releases, you can follow messages on the [SS3
forum](https://groups.google.com/g/ss3-forum) and conversations on [GitHub
issues](<https://github.com/r4ss/r4ss/issues>).

The [r4ss website](https://r4ss.github.io/r4ss) includes a vignette providing an
[introduction to
r4ss](https://r4ss.github.io/r4ss/articles/r4ss-intro-vignette.html)
demonstrating the general workflow, as well as [example
results](https://r4ss.github.io/r4ss/BigSkate) from a 2019 Big Skate stock
assessment for the U.S. West Coast (which used SS3 version 3.30.13.02 and r4ss
version 1.39.0).

## Citing r4ss

Please cite r4ss as:

Ian G. Taylor, Kathryn L. Doering, Kelli F. Johnson, Chantel R. Wetzel,
Ian J. Stewart, 2021. Beyond visualizing catch-at-age models: Lessons
learned from the r4ss package about software to support stock
assessments, Fisheries Research, 239:105924.
<https://doi.org/10.1016/j.fishres.2021.105924>.

## Changes

See [NEWS.md](https://github.com/r4ss/r4ss/blob/main/NEWS.md) for a (not
very complete) log of changes to r4ss, starting with r4ss v1.24.0 from
2014. The list of commits at <https://github.com/r4ss/r4ss/commits/main>
provides a much more detailed list.

For maintenance comparisons, the extra-tests workflow pins
[SS3 v3.30.26](https://github.com/nmfs-ost/ss3-source-code/releases/tag/v3.30.26)
and [a test-model revision](https://github.com/nmfs-ost/ss3-test-models/tree/236171c9bc084a4e380731ca446fc9220f5c8a46/models).
This is a comparison baseline, not a certification of the final SS3/r4ss pair.
Before labeling a release as the final supported pair, record both tags and
the executable checksums, then compare model estimates and report outputs
on each platform you intend to list as verified.

## Contributing to r4ss

Interested in contributing to r4ss? We recognize contributions come in
many forms, including but not limited to code, reporting issues,
creating examples and/or documentation.

We strive to follow the [NMFS Fisheries Toolbox Contribution
Guide](https://github.com/nmfs-fish-tools/Resources/blob/master/CONTRIBUTING.md).
We also have included r4ss-specific code contribution information in the
[Git workflow page of the r4ss
wiki](https://github.com/r4ss/r4ss/wiki/Git-Workflow). Note that these
are guidelines, not rules, and we are open to collaborations in other
ways that may work better for you. Please feel free to reach out to us
by opening an issue in this repository or by emailing the maintainer
(call `maintainer("r4ss")` in R to view the current maintainer's name
and email address).

Note that by contributing, you are expect to uphold the [code of
conduct](#code-of-conduct).

## Reporting problems

Please report any issues with this package by posting a new github issue
at <https://github.com/r4ss/r4ss/issues>. You can also write to
Ian.Taylor@noaa.gov.

## Code of conduct

This project and everyone participating in it is governed by the [NMFS
Fisheries Toolbox Code of
Conduct](https://github.com/nmfs-fish-tools/Resources/blob/master/CODE_OF_CONDUCT.md).
By participating, you are expected to uphold this code. Please report
unacceptable behavior to
[fisheries.toolbox@noaa.gov](mailto:fisheries.toolbox@noaa.gov). Note
that the maintainers of r4ss do not have access to this email account,
so unacceptable behavior of maintainers can also be reported here.

The NMFS Fisheries Toolbox Code of Conduct is adapted from the
[Contributor Covenant][homepage], version 1.4, available at
<https://www.contributor-covenant.org/version/1/4/code-of-conduct.html>

[homepage]: <https://www.contributor-covenant.org>

For answers to common questions about this code of conduct, see
<https://www.contributor-covenant.org/faq>
