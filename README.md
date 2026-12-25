# moi-charts

**0.3.0** for [moi 2.5](https://github.com/moi-meta/moi/releases/tag/v2.5.0) · [API reference](https://moi-meta.github.io/moi/v2.5.0/#moi-charts@0.3.0) · [Registry](https://moi-meta.github.io/moi-registry/?package=moi-charts%400.3.0) · [Release notes](CHANGELOG.md)

Scrub a line to explore a week, compare stacked activity totals and follow a daily goal. The views share your model, take keyboard and touch input, and respect reduced motion. The package uses Scheme and the moi canvas. It adds no native plugin, network requests or permissions.

[![Motion activity dashboard in dark mode](gallery/tests/baselines/activity.png)](gallery/activity/dashboard.moi)

## Install

Use the [public catalog](https://moi-meta.github.io/moi-registry/) from your project. The snapshot shipped with SDK 2.5.0 predates this release.

```sh
moi add moi-charts@0.3.0 --registry https://moi-meta.github.io/moi-registry/registry-sdk2.json
```

Commit `moi.json`. Run `moi deps .` after cloning to restore the pin and its VS Code and Zed help. For a preview or 0.1.0 project use `moi update` with the same version and registry. The original painters keep their four arguments. Use `line` for the preview's zero-based sparkline behavior.

**Targets** Windows x64, Linux x64, macOS Apple silicon and Intel, Android ARM64 and x86-64. macOS follows the SDK's preview status.

## One selection, two views

Save this as `main.moi`. Drag across the line, tap a day or use Tab and the arrow keys. The slider hands the index to `pick`. Your reducer decides which views should follow it.

```scheme
(import
  moi/view
  moi-charts:charts)

(def days '("Mon" "Tue" "Wed" "Thu" "Fri"))
(def steps '(3410 7280 5490 8040 7120))

(defevent update [index event]
  (on :pick [i] => i)
  (else => index))

(defview page [index]
  (view/inset :page 16
    (view/column :report 12 :center
      (charts/trend :week "Steps" days steps index
        (fn [i] (list :pick i)))
      (charts/gauge :today "Steps" (list-ref steps index) 10000))))

(view/run 3 update page)
```

Each view has a preferred height of 192 logical units. Use `view/size` or `view/at` to fit a card. Leave at least 92 units of height for an interactive plot. Give each chart a stable key. The default palette suits a dark surface (`#x1a1d29`). The charts leave the card and outer padding to you.

## Stack several series

Each layer contains one finite, nonnegative amount per label. List layers from bottom to top. The highest total defines the scale. Select a column to read its total. The accessible description includes the category, total and individual amounts.

```scheme
(def training
  (list
    (charts/layer "Walk" #x81afff '(14 21 16 32 25))
    (charts/layer "Ride" #xff7880 '(17 28 10 16 15))
    (charts/layer "Run"  #x83f6a4 '(10 15 19 30 18))))

(defview minutes [index]
  (charts/stacked-bars :minutes "Training" days training index
    (fn [i] (list :pick i))))
```

Keep a layer's position and replace its amounts with zeros to animate it away. Up to 64 segments animate together, including interrupted updates. Larger tables switch immediately. A legend can use ordinary checkboxes. [Motion](gallery/activity/dashboard.moi) shows the whole interaction.

## Inspect a point or segment

Move the mouse over the plot or hold a finger down. The crosshair and tooltip follow the nearest sample along the horizontal axis without changing the model. A colored stack segment shows its own amount. The space between segments shows the total. A gauge previews the current amount and goal when you point at the ring.

```scheme
(defn preview [i day part amount]
  (format "~a · ~a · ~a min" day (or part "Total") amount))

(defn select [i day part amount]
  (list :inspect i part amount))

(def style
  (charts/inspection
    (charts/palette #x1a1d29 #xffffff #xa8adbd #xc6fa55 number->string)
    preview select))
```

Pass `style` as the last argument to `charts/stacked-bars`, `charts/columns` or `charts/trend`. The two callbacks receive the zero-based index, label, layer name (or `#f`) and raw numeric amount. Use distinct layer names. Keep the preview function pure and return a nonempty string. The second callback returns an application event or `#f`. It replaces the regular change callback on clicks and taps, so update your selected index in your reducer. Either callback may be `#f` for the default behavior.

Horizontal drags and keyboard steps continue through the index callback. A vertical swipe can scroll the parent without committing a tap. The selected sample remains the accessible value while previewing. A stack announces the total and all its layer values. On touch release or pointer exit, the tooltip returns to the selected value.

## Color and units

```scheme
(def light
  (charts/palette #xffffff #x161b29 #x536179 #x307028
    (fn [n] (format "~a min" n))))

(defview goal [minutes]
  (charts/gauge :goal "Training" minutes 60 light))
```

Pass a palette as the last argument to any chart view. Its arguments are surface, primary text, muted text, accent, formatter and an optional font asset path. Use colors with enough contrast for text on the surface and for the surface color on the accent. The formatter receives the actual amount for the selected sample, layer or goal. Return a short, nonempty string.

## API guide

Import `moi-charts:charts` for the views and drawing procedures.

| Call | Behavior |
| --- | --- |
| `(charts/trend key name labels values selected change [style])` | Smooth signed samples fitted to their range. The curve stays between adjacent values. Flat series use the center line. |
| `(charts/columns key name labels values selected change [style])` | Compare one nonnegative series against zero. The palette controls the column color and readout. |
| `(charts/stacked-bars key name labels layers selected change [style])` | Compare parts and totals on a zero baseline. Zero-height segments disappear. |
| `(charts/layer name color values)` | Name one series, assign its RGB color and snapshot its amounts. |
| `(charts/gauge key name value goal [style])` | Animated progress from zero to a positive target. The arc stops at 100% and the readout keeps the actual amount. |
| `(charts/palette surface ink muted accent formatter [font])` | Customize one chart or share a palette. |
| `(charts/inspection style tooltip activate)` | Customize preview labels and click or tap handling on a multi-sample chart. |

For all three interactive charts, `selected` is a zero-based index. Use 0 for an empty list. Empty and single-point charts are read-only. Multiple points expose a slider. The selection follows horizontal drags, keyboard steps, Home and End. Right-to-left layouts reverse the plot and input directions together. Vertical swipes still scroll the enclosing page. Callbacks return an app event. Avoid launching an expensive operation on every index change.

### Canvas painters

Call these inside a painter with `layout/bounds` and progress between 0 and 1. The host supplies accessible text for custom canvas art. Pass 1 for the settled state. Use `view/animated` to respect the system motion preference.

| Call | Behavior |
| --- | --- |
| `(charts/area values rect color progress [surface])` | Signed sparkline with a fading fill. Supply the solid card RGB for a vertex gradient, or omit it for transparency. |
| `(charts/sparkline values area paint progress)` | Compact signed trend with no axes. |
| `(charts/line values area paint progress)` | Straight segments over a nonnegative, zero-based scale. |
| `(charts/bars values area paint progress)` | Rounded nonnegative bars. |
| `(charts/series values progress)` | Zero-based normalized heights. All zeros stay at zero. |

Use `(import moi-charts/scale)` for pure host calculations. `scale/series` is the same procedure. `(scale/trace-points values selected)` returns normalized `(x height)` pairs. Pass an index or `#f`. Dense traces keep each bucket's extremes, the endpoints and the selected sample. Selection still addresses the original data.

## Try Motion

Clone this repository and run the [gallery](gallery/main.moi) with moi 2.5.0. Select a day, switch between the curve and columns on the distance card, toggle a legend item, change weeks and switch between light and dark. The gallery uses illustrative data and the [Outfit font license](gallery/assets/fonts/outfit-OFL.txt). Only the package code and metadata ship in the ZIP.

```sh
moi deps gallery
moi run gallery --target windows
```

Use `linux` or `macos` on those hosts. The [phone layout](gallery/tests/baselines/phone.png) stacks the charts vertically. See also the [light theme](gallery/tests/baselines/light.png).

## Verify a change

Run `scheme --libdirs src --script tests/benchmark.ss` inside this repository to measure host CPU and allocation for 7, 10,001 and 100,001 samples. From the Windows SDK checkout run `moi test --suite vectors` for the separate release rendering benchmark. The gallery [trend](gallery/tests/baselines/inspect-0.png) and [stack](gallery/tests/baselines/inspect-1.png) baselines replay pointer input and check the visual readout.

From the package root beside an SDK checkout run `scheme --libdirs "src;../moi/scheme" --script tests/check.ss`. On Unix separate the paths with a colon. From the SDK checkout run `moi test --suite package-probe --source ../moi-charts` for a fresh ZIP, input tests and a desktop release launch. Add `--target arm64-v8a` or `--target x86_64` for Android. The gallery's Windows software-renderer baselines use `moi test gallery --screenshots` from the package root with the pinned package.

[MIT license](LICENSE)
