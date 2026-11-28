# Security policy

## Reporting a vulnerability

Please report a suspected vulnerability privately, through GitHub's
[private vulnerability reporting](https://github.com/Bombay-Boyz/tadka/security/advisories/new)
for this repository, rather than in a public issue. Include the smallest input
that shows the problem and the `tadka` and GHC versions. You can expect an
acknowledgement within a week.

## What counts

`tadka` prints text it did not write (source code, file names, messages) to
terminals and into JSON. These are treated as vulnerabilities:

- any input that makes a renderer write a terminal escape sequence it was not
  asked to, or reorder what a reader sees (for example through bidirectional
  formatting characters);
- any input that makes reporting a diagnostic use unbounded time or memory, when
  the input is a bounded value built with the documented API;
- an invalid span, source or configuration that makes a renderer throw instead
  of producing a report.

## What the library guarantees

- Control characters, bidirectional formatting characters, and line and
  paragraph separators in source text and messages never reach the terminal as
  they are; they are replaced one for one, so carets keep their columns.
- A source name is escaped visibly (`<U+001B>`), not dropped.
- Only `http` and `https` URLs are made clickable.
- The `related` walk is bounded by depth and by a total node count.
- A label that does not fit its source is reported as stale, not as an error.

## Supported versions

Fixes are made to the latest release.
