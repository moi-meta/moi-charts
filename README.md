# moi-charts

**0.1.0-preview.5** for moi 2.0.0-beta.1 · [API reference](https://moi-meta.github.io/moi/v2.0.0-beta.1/#moi-charts@0.1.0-preview.5) · [Registry](https://moi-meta.github.io/moi-registry/?package=moi-charts@0.1.0-preview.5) · [For moi 1.1](https://github.com/moi-meta/moi-charts/tree/v0.1.0-preview.4)

Animate bar, line and sparkline charts with a shared numeric scale.

This preview has an experimental API. Pin its full prerelease version.

This Scheme package uses public moi libraries. It adds no native plugin or permissions.

**Targets** Windows x64, Android ARM64 and Android x86-64

The [editor metadata](moi-editor.json) ships with this version. Run `moi deps .` in your project to load it in VS Code and Zed.

## Use in a project

Run from the directory containing `moi.json`.

```sh
moi add moi-charts@0.1.0-preview.5
```

```scheme
(import moi-charts:charts)

(defn draw-week [panel progress]
  (charts/bars '(4 7 3 8) panel #x229974 progress))
```

Call `bars`, `line` or `sparkline` inside a canvas painter. Supply a list of nonnegative finite numbers, a layout bounds rectangle, a canvas paint and animation progress. `series` normalizes heights to the largest value with a zero baseline. Supply progress 1 for reduced motion. The host app provides labels and accessibility summaries. This preview draws straight segments without axes, tooltips or negative scales.

See [Report](https://github.com/moi-meta/moi/blob/main/tests/ecosystem/main.moi) for a working example.

## Development

For the host checks, use [moi 2.0.0-beta.1](https://github.com/moi-meta/moi/blob/v2.0.0-beta.1/docs/testing.md#testing-an-app). Run `scheme --libdirs "src;../moi/scheme" --script tests/check.ss` from this repository beside a moi checkout. On Unix use a colon between directories. Build a deterministic archive with `moi publish . --output out`. The [MIT license](LICENSE) covers this package.

## Public API

Select a call for its parameters, return value, examples and source. For local help use `moi api list moi-charts`.

### `moi-charts`

`(import moi-charts:charts)`

| Call | Purpose |
| --- | --- |
| [`(charts/bars values area paint progress)`](https://moi-meta.github.io/moi/v2.0.0-beta.1/#moi-charts@0.1.0-preview.5/bars) | Paint nonnegative samples as bars inside layout bounds. Animate progress from 0 to 1. |
| [`(charts/line values area paint progress)`](https://moi-meta.github.io/moi/v2.0.0-beta.1/#moi-charts@0.1.0-preview.5/line) | Draw a line through normalized samples inside layout bounds. Supply at least two values. |
| [`(charts/series values progress)`](https://moi-meta.github.io/moi/v2.0.0-beta.1/#moi-charts@0.1.0-preview.5/series) | Scale nonnegative finite values by their maximum and progress from 0 to 1. |
| [`(charts/sparkline values area paint progress)`](https://moi-meta.github.io/moi/v2.0.0-beta.1/#moi-charts@0.1.0-preview.5/sparkline) | Draw a compact line chart. Progress animates the sample heights from 0 to 1. |

### `moi-charts/scale`

`(import moi-charts/scale:scale)`

| Call | Purpose |
| --- | --- |
| [`(scale/series values progress)`](https://moi-meta.github.io/moi/v2.0.0-beta.1/#moi-charts@0.1.0-preview.5/scale/series) | Scale nonnegative finite values by their maximum and progress from 0 to 1. |
