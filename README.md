# moi-charts

Animate bar, line and sparkline charts with a shared numeric scale.

This preview has an experimental API. Pin its full prerelease version.

Requires moi 0.34.0 or later in 0.x. Supports Windows x64, Android ARM64 and Android x86_64. Uses public moi libraries with no native plugins, permissions or external dependencies.

```sh
moi add moi-charts@0.1.0-preview.1
```

```scheme
(import (prefix (moi-charts) chart/))
(chart/bars '(4 7 3 8) panel #x229974 progress)
```

Call `bars`, `line` or `sparkline` inside a canvas painter. Supply a list of nonnegative finite numbers, a layout bounds rectangle, a canvas paint and animation progress. `series` normalizes heights to the largest value with a zero baseline. Supply progress 1 for reduced motion. The host app provides labels and accessibility summaries. This preview draws straight segments without axes, tooltips or negative scales.

## Development

Run the host checks with `scheme --libdirs "src;../moi/scheme" --script tests/check.ss` from this repository beside a moi checkout. On Unix use a colon between directories. Build a deterministic archive with `moi publish . --output out`. The [MIT license](LICENSE) covers this package.
