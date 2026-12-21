# moi-charts

Use [moi-charts 0.1.0-preview.3](https://github.com/moi-meta/moi-charts/tree/v0.1.0-preview.3) with [moi 0.85](https://github.com/moi-meta/moi/blob/v0.85.0/docs/sdk-upgrades.md). The catalog also admits 1.0.0-rc.1, 1.0.0-rc.2 and stable 1.0.x. For an older SDK, keep [0.1.0-preview.2](https://github.com/moi-meta/moi-charts/tree/v0.1.0-preview.2) and its original pins.

Animate bar, line and sparkline charts with a shared numeric scale.

This preview has an experimental API. Pin its full prerelease version.

This Scheme package uses public moi libraries. It adds no native plugin or permissions.

**Targets** Windows x64, Android ARM64 and Android x86-64

The [editor metadata](moi-editor.json) ships with this version. Run `moi deps .` in your project to load it in VS Code and Zed. For an older SDK, keep the [previous release](https://github.com/moi-meta/moi-charts/releases/tag/v0.1.0-preview.1).

## Use in a project

Run from the directory containing `moi.json`.

```sh
moi add moi-charts@0.1.0-preview.3
```

```scheme
(import moi-charts:charts)

(defn draw-week [panel progress]
  (charts/bars '(4 7 3 8) panel #x229974 progress))
```

Call `bars`, `line` or `sparkline` inside a canvas painter. Supply a list of nonnegative finite numbers, a layout bounds rectangle, a canvas paint and animation progress. `series` normalizes heights to the largest value with a zero baseline. Supply progress 1 for reduced motion. The host app provides labels and accessibility summaries. This preview draws straight segments without axes, tooltips or negative scales.

See [Report](https://github.com/moi-meta/moi/blob/main/tests/ecosystem/main.moi) for a working example.

## Development

For the host checks, use [moi 0.61.0 or later](https://github.com/moi-meta/moi/blob/main/docs/testing.md#testing-an-app). Run `scheme --libdirs "src;../moi/scheme" --script tests/check.ss` from this repository beside a moi checkout. On Unix use a colon between directories. Build a deterministic archive with `moi publish . --output out`. The [MIT license](LICENSE) covers this package.
