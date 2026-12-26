# moi-charts

**1.2.0** for [moi 2.12](https://github.com/moi-meta/moi/releases/tag/v2.12.0) · [API reference](https://moi-meta.github.io/moi/v2.12.0/#moi-charts@1.2.0) · [Registry](https://moi-meta.github.io/moi-registry/?package=moi-charts%401.2.0) · [Release notes](CHANGELOG.md)

Explore nine [interactive guides](#interactive-guides), export reports from [Motion](gallery/main.moi) or [extend a chart](#inspect-and-extend-a-chart) with custom markers, axes and overlays. Open **Insights** in Motion to compare nutrition, fitness, pace, recovery, heart rate zones, training volume, interval ranges, session statistics and training balance. In **Run details**, pinch either plot to explore a run. Move both fingers to pan. Tap a heart rate reading to see energy at the same instant, or select a range and compare the two curves. The views share your model, take keyboard and touch input, and respect reduced motion. The package uses Scheme and the moi canvas. It adds no native plugin, network requests or permissions.

Open [Chart Studio](studio) to search 22 presets, edit values, replay a transition and copy the matching `main.moi`. Try **Pie** or **Bar** and adjust **Style → Hover & selection**.

[![Chart Studio workspace](studio/tests/baselines/workspace.png)](studio)

[![Sleep and recovery in Motion](gallery/tests/baselines/recovery.png)](gallery/activity/dashboard.moi)

## Install

Use the [public catalog](https://moi-meta.github.io/moi-registry/) from your project. Version 1.2 requires SDK 2.12.0 or later. Keep moi-charts 1.1.0 on SDK 2.7–2.11.

```sh
moi add moi-charts@1.2.0 --registry https://moi-meta.github.io/moi-registry/registry-sdk2.json
```

Commit `moi.json`. Run `moi deps .` after cloning to restore the pin and its VS Code and Zed help. For a preview or earlier project use `moi update` with the same version and registry. The original painters keep their four arguments. Use `line` for the preview's zero-based sparkline behavior.

**Targets** Windows x64, Linux x64, macOS Apple silicon and Intel, Android ARM64 and x86-64. macOS follows the SDK's preview status.

## Using 1.x

The public API consists of the documented exports of `moi-charts`, `moi-charts/scale` and `moi-charts/output`. See [all 106 entries](https://moi-meta.github.io/moi/v2.12.0/#moi-charts@1.2.0), including signatures, return values, examples and source links. In a project with restored dependencies, type a qualified call such as `charts/heatmap` in VS Code or Zed. Hover for its contract or use Go to Definition to follow the implementation.

- A patch can correct a bug within a documented contract. Minor versions may add exports, series, options and overloads. A breaking change to a supported signature, required argument, callback, event, documented return shape, coordinate convention, CSV field or supported SDK range requires a new major version. Prefer qualified imports so additive names never shadow app code.
- Use series names and original zero-based indices for selection. Name changes are data changes. Keep the same view key across updates. Use Unix seconds for calendar coordinates, elapsed values for duration axes and explicit units on both value axes.
- Treat prepared objects, caches, scene internals and the internal drawing commands in snapshots as opaque. Hand snapshots to the output library. Exact pixels, line wrapping, tick choices, allocation counts and animation timings can change. Keep raw samples if you need to repeat an analysis.
- Upgrade a pinned dependency with `moi update moi-charts@1.2.0 --registry https://moi-meta.github.io/moi-registry/registry-sdk2.json`. Read the pin diff, restore dependencies and run your tests before committing. Migration trials compiled the unmodified gallery sources from every 0.1.0–0.9.0 minor release with 1.0.0 on SDK 2.7. Their 114 test cases ran in disposable copies. The 0.1–0.8 suites generated fresh screenshots in those copies. The 0.9.0 gallery also matched its original 40 baselines. Projects on older SDKs can keep their existing package.
- Keep the 0.x `trend`, `columns`, `timeline` or canvas calls where they fit. For example, a painter taking `(values area paint progress)` still works. Move to `chart` for several series, a legend or export. Use `prepare` when actions and rendering should share a scene. No app-wide rewrite is needed.

## Interactive guides

[![Guide selecting Tuesday afternoon in Motion](gallery/tests/baselines/guide.png)](gallery/activity/dashboard.moi)

In **Motion → Insights**, choose any of the nine reports and press **Guide**. **Next** highlights a second observation in the first plot. **Done** restores the earlier selection and filters. Picking a mark or toggling a series yourself takes over immediately.

1. Choose **Pace**. Two readings have the same speed. Compare the selected points at 8.8 km/h to see why X alone cannot identify a sample.
2. Choose **Recovery**. Read hours against the left axis and the recovery score against the right. Tab to a chart, move with the arrow keys, then use Space on a legend checkbox. Hiding every series leaves an empty state that the legend can restore.
3. Choose **Balance**. Compare Tuesday afternoon to Sunday morning. Try the CSV export to get all 42 cells. The PNG and SVG actions export the selected chart with its current visibility.
4. Open **Run details**. Zoom or pinch, pan the interval and inspect two measurements at one time. Use the visible controls if a pinch is inconvenient.

## Compose a chart

Save this as `main.moi`. Hover or tap a bar or point, or use Tab and the arrow keys to inspect each reading. Toggle a legend checkbox to hide a series. The model remembers which reading to restore when its series returns.

```scheme
(import
  moi/view
  moi-charts:charts)

(defstruct Report {
  .name "Sleep"
  .index 1
  .hidden '()
})

(defevent update [state event]
  (on :pick [name index]
    => (Report-update state {.name name .index index}))
  (on :toggle [name]
    => (let [hidden state.hidden]
         (Report-update state {
           .hidden (if (member name hidden)
                       (remove name hidden)
                       (cons name hidden))
         })))
  (else => state))

(defview report [state]
  (charts/chart :recovery
    (charts/title "Sleep and recovery")
    (charts/labels '("Mon" "Tue" "Wed" "Thu"))
    (charts/y-axis :left (charts/unit "h"))
    (charts/y-axis :right (charts/axis 0 100 4 number->string))
    (charts/bar-series "Sleep" '(7 8 6 9)
      (charts/color #x82abff))
    (charts/line-series "Score" '(77 86 55 92)
      (charts/axis-side :right)
      (charts/color #x97ffbb)
      (charts/point-shape :diamond 5)
      (charts/curve :monotone))
    (charts/selection state.name state.index
      (fn [name i] (list :pick name i)))
    (charts/legend :bottom state.hidden
      (fn [name] (list :toggle name)))
    (charts/tooltip :shared)
    (charts/animate :spring)))

(view/run (Report-new {}) update report)
```

`charts/chart` accepts a stable key followed by series and options in any order. Reuse series values across view updates when the data is unchanged. The result is a view. Give it at least 264 logical units of height plus 48 per legend row. With a legend, the plot keeps your key inside a column. Use `charts/chart-theme` with a [palette](#color-and-units) to share your app's colors, font and value formatter.

| Series | Input | Example |
| --- | --- | --- |
| `line-series` | Signed values or strictly increasing XY pairs. Use `curve` with `:linear`, `:stepped` or `:monotone`. | `(charts/line-series "km" '(5 3 6))` |
| `bar-series` | Signed values or ascending XY pairs. Adjacent series form groups. | `(charts/bar-series "Change" '(-2 1 4))` |
| `scatter-series` | XY pairs in source order. X may repeat. | `(charts/scatter-series "Run" '((3 5) (3 9)))` |
| `bubble-series` | X, Y and positive radius in logical units. Drawing caps the radius at 32 or the available space. | `(charts/bubble-series "Load" '((2 5 8) (4 9 12)))` |
| `radar` | 3–64 nonnegative values. Overlays share their spoke count and scale. | `(charts/radar "Now" '(88 67 72 76))` |
| `pie`, `doughnut`, `polar-area` | One series of nonnegative values. Pie and doughnut divide by amount. Polar area uses equal angles and scales each radius by value. | `(charts/doughnut "Food" '(972 648 540))` |

- **Categories.** Use `(charts/labels '("A" "B" "C"))` with one label per sample. Category samples use zero-based X. A sector chart uses unique category names for its checkboxes. Choose slice colors with `(charts/slice-colors '(#x83f6a4 #x81afff #xff7880))`. The colors repeat if needed.
- **Value axes.** Combine lines, bars, scatter and bubbles. Set `color` and `axis-side` inside each series. The default Y range includes hidden readings so toggling a series preserves scale. A fixed Y axis must contain the data and the zero baseline for bars. Radial scales start at zero. Use `(charts/orientation :horizontal)` with bars and a single value axis.
- **Elapsed time.** Use `(charts/x-axis (charts/time-scale :minute))` to format numeric X values as elapsed time. Input units are `:second`, `:minute` or `:hour`. Alternatively, pass a numeric `axis` to set the visible X window. Use a [timeline](#plot-measured-times) for gaps, linked scrubbing or large datasets.
- **Selection.** Hover and touch preview the nearest mark. A tap commits a hit. Arrows, Home and End inspect visible samples in series order. The accessible description includes the selected value even with `(charts/tooltip :none)`. Choose `:nearest` for one reading or `:shared` for readings at the same X. If the selection is hidden or outside the window, the first visible reading becomes the fallback. Without a callback, expect `(chart-select key name index)`.
- **Legend.** Choose `:top`, `:bottom` or `:none`. The short form emits `(chart-toggle key name)`. The model decides which names are hidden. Group names are series names, or slice labels for a sector chart. Hide and show transitions support `:tween`, `:spring` and `:none`. Entries beyond 64 change immediately. Reduced motion skips the transition.
- **Zoom.** For Cartesian X windows use `(charts/zoom :horizontal)`. Your reducer receives `(chart-zoom key factor old-x new-x)` or supply a callback taking the last three arguments. The midpoints are local logical X coordinates. Apply the factor to your domain and update the window via `x-axis`. Add accessible controls for zoom and reset. The specialized timeline wrapper below supplies normalized anchors.

[Motion Insights](gallery/activity/dashboard.moi) demonstrates [nutrition](gallery/tests/baselines/nutrition.png), [fitness](gallery/tests/baselines/fitness.png), [running](gallery/tests/baselines/pace.png), [recovery](gallery/tests/baselines/recovery.png) [zones](gallery/tests/baselines/zones.png) and [volume](gallery/tests/baselines/volume.png). Each report uses illustrative data.

## Bar and slice feedback

With 1.1, pie, doughnut and polar slices meet by default. Active bars change color without a stripe. Mouse, touch and keyboard use the same presentation. Preview fades back to the selected mark when the pointer leaves. Switches below affect appearance, leaving the underlying hit targets, readouts and accessibility intact.

```scheme
(charts/chart :visits
  (charts/bar-series "Visits" '(14 27 21 31))
  (charts/hover-highlight .32)
  (charts/bar-indicator 2 #x482391)
  (charts/hover-animation .22 :ease-in-out))

(charts/chart :food
  (charts/pie "Meals" '(12 17 20))
  (charts/slice-gap 0)
  (charts/slice-expand 6)
  (charts/slice-outline 0)
  (charts/hover-highlight .15))
```

| Chart option | Default and limits |
| --- | --- |
| `hover-animation` | 0.16 seconds, `:ease-out`. Choose 0–5 seconds, optionally followed by `:linear`, `:ease-in`, `:ease-out` or `:ease-in-out`. Zero settles immediately. Reduced motion always wins. `(charts/animate :none)` also disables the default tween. |
| `hover-highlight` | 0–1. Bars blend 0.28 toward the surface at rest, including gradient stops. Slices blend 0.18 toward white when active. Use zero to disable color changes. |
| `bar-indicator`, `slice-outline` | Width 0–12 logical pixels, optionally followed by a 24-bit RGB color. Both are off at zero. |
| `slice-gap` | 0–32 logical pixels at the rim. Use 3 for the old separation. Small wedges cap the gap. |
| `slice-expand` | 0–24 logical pixels. Defaults to 5. The inner edge stays fixed. |

The full effect applies during hover or press. A committed selection retains 60% emphasis. Exports use the settled selection. Set all visual widths and highlight to zero for a static chart with inspection.

## Scales and styling

Open **Insights → Volume** in [Motion](gallery/activity/dashboard.moi). January and February occupy different widths because the chart uses real month boundaries. The power plot spaces 1, 10 and 100 seconds equally, so you can inspect short sprints and long runs on one axis. Select a point to change the detail view. Hover previews stay local to the plot.

[![Training volume, month boundaries and a logarithmic effort chart](gallery/tests/baselines/volume.png)](gallery/activity/dashboard.moi)

In a view with `moi-charts:charts` imported, use an automatic value scale and pass a fixed axis to restrict the horizontal window.

```scheme
(charts/chart :effort
  (charts/title "Power by effort duration")
  (charts/x-axis (charts/log-scale (charts/axis 1 1000 3 number->string)))
  (charts/y-axis :left (charts/linear-scale 5) (charts/unit "W"))
  (charts/grid-lines :both)
  (charts/tick-style 13)
  (charts/line-series "Power" '((1 780) (10 620) (60 415) (300 322))
    (charts/color #x81afff)
    (charts/point-shape :diamond 5)
    (charts/line-style 2 7 4 -2)
    (charts/gradient #x81afff #x1a1d29)))
```

| Use | Scale | Behavior |
| --- | --- | --- |
| A numeric axis | `(charts/linear-scale 5)` | Round outward to decimal steps. Flat series still have a visible domain. |
| Ratios and wide ranges | `(charts/log-scale)` | Use positive values and limits. A bar or radial value axis needs zero, so it cannot be logarithmic. |
| Named X positions | `(charts/category-scale days 2)` | Label every second category or a wider multiple when space is tight. All observations remain selectable. Use this inside `x-axis` in place of `labels`. |
| UTC timestamps | `(charts/calendar-scale :month 6)` | X values are exact Unix seconds, years 1–9999. Choose `:auto`, `:second`, `:minute`, `:hour`, `:day`, `:week`, `:month` or `:year`. Weeks start on Monday. |
| Elapsed durations | `(charts/time-scale :minute)` | Inputs are elapsed minutes. No time zone or date conversion. |

Linear, log and calendar scales take an optional interval target from 1 to 64 (default 4), then an optional one-argument string formatter. Automatic bounds can add an interval. An explicit `axis` replaces both arguments and provides the limits, interval count and formatter. Calendar ticks stay aligned inside that window. Value axes on opposite sides have independent tick counts. Formatters receive data values, including the original reading in a tooltip. Use `moi-charts/scale` for pure `linear-ticks`, `log-ticks`, `calendar-ticks` and `calendar-label` calculations outside a view.

- **Guides and labels.** `grid-lines` accepts `:x`, `:y`, `:both` or `:none` and an optional RGB color. Radar uses X for spokes and Y for rings. `tick-style` takes a size from 8 to 48 and an optional RGB color. The default follows theme caption size. The chart measures text and skips labels that would overlap, including in [right-to-left layouts](gallery/tests/baselines/rtl-large.png).
- **Series.** Choose `:circle`, `:square`, `:diamond`, `:triangle` or `:none` with `point-shape`. Pass a radius from 1 to 12. Scatter points must stay visible. `line-style` takes a stroke width and an optional dash and gap in logical units. Use it on lines and radar. The optional fourth argument advances into the pattern by up to 1,000,000 logical units in either direction. For example, `(charts/line-style 2 7 4 -2)` starts with two units of gap. Phase follows the [canvas iterator](https://github.com/moi-meta/moi/blob/v2.12.0/docs/canvas.md#shape-clips-and-dashes) through corners, curve samples and radar closure. Each new run after missing data starts at the configured phase. PNG and SVG share these paths with live charts. `gradient` takes two RGB colors for a bar, radar fill or the area below a line. Line backgrounds paint in series order before gridlines and marks.
- **Interaction.** `(charts/animate :tween .24 :ease-out)` sets the duration in seconds and easing for interrupted legend changes. Easing can also be `:linear`, `:ease-in` or `:ease-in-out`. Reduced motion skips the transition.
- **Custom details.** Add `(charts/tooltip-view (fn [series index text] (view/label :detail text)))` with `moi/view` imported. Allow 44 additional logical units for the 40-unit row and gap. The view follows committed selection through the model, including keyboard changes. Pair it with `(charts/tooltip :none)` to suppress the built-in visual readout. The chart still announces the selected value. For shared readings use `:shared`.

## Show ranges and distributions

[![Activity by day and hour, and changes in weekly load](gallery/tests/baselines/balance.png)](gallery/activity/dashboard.moi)

In Motion select **Insights → Ranges**, **Stats** or **Balance**. Choose a reading with a pointer, touch or the arrow keys. Export each view, including the underlying observations. Use meaningful units in the title.

```scheme
(def shifts
  (charts/prepare
    (charts/title "Sessions by shift")
    (charts/heatmap "Sessions" '((3 8 4) (9 1 5))
      (charts/matrix-labels '("Mon" "Tue" "Wed") '("AM" "PM")))))

(def tuesday-pm (charts/inspect-sample (charts/select-sample shifts "Sessions" 4)))
;; The third element is (1 1 1), meaning column 1, row 1 and one session.
```

| Series in a chart | Input | Reading and export |
| --- | --- | --- |
| `(charts/candlesticks "Price" prices)`, `(charts/ohlc "Price" prices)` | Increasing `(x open high low close)`. High and low enclose both prices. | One row per interval. A candle body or two side ticks show open and close. |
| `(charts/box-plot "Time" summaries)` | Increasing X. Each row is `(x min q1 median q3 max)` in nondecreasing value order. | Whiskers mark the supplied limits. Compute quartiles using the convention appropriate to the data. |
| `(charts/waterfall "Load" '(12 -3 8))` | Signed changes from a zero start | Each stop reads the change. Export also preserves the start and running total. |
| `(charts/histogram "Count" samples 12)` | Finite numbers, 1–4096 equal-width bins. Constant data uses one bin. | `(center count low high)`. Bins include the lower edge and only the last includes the maximum. CSV keeps every original value in order. |
| `(charts/heatmap "Sessions" rows)` | Rectangular rows of finite numbers, first row at the bottom | `(column row value)` in row-major order. Color spans the matrix minimum to maximum. Mirroring keeps source indices. |

Use histograms and heatmaps on their own. Heatmaps set both axes from the matrix. Use `matrix-labels` inside the heatmap for one name per column and row. Other interval series accept `color` and `axis-side`. See [the working examples](gallery/activity/dashboard.moi) for price ranges, session durations, summaries and net load.

## Link live traces

Import `moi-charts/scale`. Use `scale/prepare-trace` once for historical data or a bounded live index for frequent arrivals. A live index has one writer. Push only from an event handler or worker that owns it. Do not mutate it from a view or retain it as an immutable model snapshot. Publish new window lists and the selected raw reading together. Use `scale/stream` for small immutable histories.

```scheme
(def readings (scale/live-trace 65536))
(scale/push-sample! readings 100 74)
(scale/push-sample! readings 101 155)
(scale/push-sample! readings 102 #f)
(def displayed (scale/trace-window readings 100 102 320))
(def selected (scale/trace-at readings 101))
```

Give each channel the same increasing time domain, zoom bounds and cursor X. `trace-at` returns the nearest original observation, choosing the earlier timestamp on a tie, or `#f` for an empty index. A missing reading is `(x #f)`. Old samples leave the ring at capacity. Blocks of 64 cache their extrema. Reduction never bridges gaps and may include a sample outside either edge so strokes reach the viewport. Build the plot with the full domain, apply `charts/viewport` for the zoom, and include the cursor sample when a reduced line must show its precise reading. [The linked fixture](tests/stream/main.ss) demonstrates this with two independent 65,536-sample channels.

## Inspect and extend a chart

Build one report, reuse it for drawing, and keep selection in the model. The series name and zero-based index identify the original sample, including after a viewport or visibility change.

```scheme
(import
  moi-charts:charts
  moi-charts/output)

(def report
  (charts/prepare
    (charts/title "Battery")
    (charts/x-axis (charts/custom-scale (charts/axis 1 9 4 number->string) sqrt))
    (charts/y-axis :left (charts/axis 0 100 4 number->string))
    (charts/line-series "Charge" '((1 33) (4 68) (9 94))
      (charts/data-labels (fn [i x y] (and (= i 1) "Fast charge")))
      (charts/renderer (fn [i x y active?]
          (list (list :dot x y (if active? 7 4) #x6edcc5)))))
    (charts/interaction (fn [name i dx dy score] (abs dx)))
    (charts/drawing :overlay
      (fn [px py left top right bottom]
        (list (list :line left (py 80) right (py 80) 1 #x8090b4)
          (list :label "80%" (+ left 22) (- (py 80) 10) 12 #xffdd88))))))

(def selected (charts/select-sample report "Charge" 1))
(def reading (charts/inspect-sample selected))
(defview battery []
  (charts/chart :battery selected))
```

- **Inspection** returns `(name index raw-point description)` or `#f`. `(charts/locate report 480 280 :ltr 140 120)` scores a point in the settled plot, without legend rows or external tooltip space. Use the same dimensions, direction and tick style as the view. A hidden or clipped selection is rejected. Programmatic selection preserves the callback and sends no event.
- **Scales** map a fixed axis through a strictly increasing finite function. Formatters, tick positions in data units and exports of raw rows preserve source values. All supplied data must be in the function's domain.
- **Interaction** receives the series name, index, local displacement from the mark and default score. Return a nonnegative score or `#f`. The lowest score wins, with later marks winning ties. The example inspects the nearest X. Keyboard order stays stable.
- **Drawing** accepts `:underlay` or `:overlay` on vertical Cartesian plots. It supplies functions for X and left Y and four logical plot edges. A per-series `renderer` replaces line, scatter and bubble markers. `data-labels` receives index and raw X and Y. Return a short string or `#f` to skip a point. Choose sparse labels at phone widths.
- **Commands** use local plot coordinates. Return up to 4096 lists per call using `(dot x y radius rgb)`, `(line x1 y1 x2 y2 width rgb)`, `(box x y width height radius rgb)` or `(label text center-x center-y size rgb)`. Use positive sizes and 24-bit RGB. Callbacks also run during export. Keep them deterministic and free of side effects.

## Export a report

Motion's [Insights screen](gallery/activity/dashboard.moi) offers PNG, SVG and CSV under each chart. Its [event handler](gallery/main.moi) takes a snapshot before opening the document picker and encodes the result on a worker. The following helpers use the report above.

```scheme
(defn capture [report]
  (charts/snapshot report 960 540 :ltr))

(defn encode [image]
  (output/png image))

(defn markup [image]
  (output/svg image "Outfit, sans-serif"))

(defn readings [report]
  (output/csv (charts/rows report)))
```

Capture on the UI thread after fonts are available. The snapshot uses the same measured plot, annotations, transforms and settled visibility as the interactive chart. Legend controls, custom tooltip views, hover and focus stay out of the picture. Pass the snapshot directly to an encoder. The command representation is internal.

| Format | Contract |
| --- | --- |
| PNG | RGBA bytevector up to 2,097,152 pixels. Uses antialiased Outfit Medium masks for Latin-1, common punctuation and a right arrow. Other glyphs use `?`. For another script, pass a second argument to `output/png` that accepts text, size and weight and returns `(width height alpha8-bytevector)` for the whole shaped run. Stored DEFLATE blocks favor portability over file size. |
| SVG | Unicode string with editable text, clips and gradients. The font family is escaped and referenced by name. Font availability on the viewing device affects appearance. |
| CSV | Unicode string with a header, quoted text and CRLF rows. Includes hidden and offscreen samples in source order. Exact fractions use Scheme notation. Treat untrusted text as data when importing into spreadsheets. |

Use `string->utf8` for text files. Images and files stay in memory until the app chooses a destination. The chart package requests no storage permissions.

## Plot measured times

Use a timeline when the distances between readings matter. The X values below are elapsed seconds. The line breaks where the sensor missed a reading. Hover to preview, tap or drag to select, or use Tab followed by arrows, Home or End. The event carries the original X value.

```scheme
(import
  moi/view
  moi-charts:charts)

(def pulse
  (charts/dataset "Heart rate" #xff858b
    '((0 103) (10 121) (25 128) (32 #f) (40 118) (60 132)) :monotone))

(def plot
  (charts/plot (list pulse)
    (charts/axis 0 60 6 (fn [x] (format "~as" x)))
    (charts/axis 80 160 4 number->string)
    :auto
    (charts/palette #x1a1d2a #xffffff #xc4cada #xff858b
      (fn [v] (format "~a bpm" v)))))

(defevent update [time event]
  (on :pin [x] => x)
  (else => time))

(defview report [time]
  (charts/timeline :pulse "Heart rate" plot time
    (fn [x] (list :pin x))))

(view/run 10 update report)
```

- `(charts/dataset name color samples interpolation)` snapshots a nonempty list of strictly increasing, finite X coordinates and finite Y values or `#f`. Use `:linear`, `:stepped` (hold the previous value) or `:monotone` (smooth between neighbors without overshoot). Each dataset has a unique name.
- `(charts/axis low high intervals formatter)` defines a numeric range and 1–64 subdivisions. Return short labels from the formatter. Use one time unit consistently. The chart thins ticks to fit. Applications own calendars, time zones and localization.
- `(charts/plot datasets horizontal vertical markers palette)` prepares one or more datasets on shared axes. Choose limits that include every observation. Choose `:auto` for space-aware markers, `:all` to force dots or `:none` to keep just the active marker. Prepare once per data or palette change. The palette formatter supplies units for every series. The timeline controls its own readout and activation.
- `(charts/readout plot 24)` returns `(25 ("Heart rate" 128))`. Selection searches the union of original timestamps. Ties choose the earlier timestamp. An absent observation at the chosen time gives `#f` for that dataset. Add explicit gaps wherever the line should break.
- `(charts/timeline key name plot selected-x change [peers])` takes the selected X and a callback returning an event. Provide a list of the other plots’ unique keys to share live hover and touch previews within one view tree. Use the same horizontal limits, direction, time unit and sample times for synchronized inspection. Give both plots the same selected X and reducer event to share committed changes. One X produces a read-only label. Allow at least 260 × 200 logical units for comfortable inspection, more for large text. Long legends can be displayed separately with `readout`.

[Motion's dashboard](gallery/activity/dashboard.moi) prepares the two plots when the day, theme or sampling interval changes. **Energy** is the simulated burn rate in kcal per minute. Explore the [compact dashboard](gallery/tests/baselines/activity.png), [narrow view](gallery/tests/baselines/small.png) and [dense readings](gallery/tests/baselines/dense.png).

For custom painters, `(scale/xy-segments samples interpolation)` returns the uninterrupted coordinate lists. `(scale/nearest-index sorted-vector x)` binary searches a nonempty vector of ascending numbers. It trusts the input ordering. The renderer reduces dense observations by horizontal span before interpolating. Use a bounded stream for continuously arriving data.

## Zoom and pan

Import `moi-charts/scale` alongside `moi-charts:charts`. Store the selected timestamp and visible limits separately. Wrap the timeline with `charts/pinchable` from moi 2.7's [native touch system](https://github.com/moi-meta/moi/blob/v2.7.0/docs/ui.md#multi-touch). Give it the actual timeline width, theme and direction so the two anchors exclude the axis margins.

```scheme
(defn zoom [factor from to] (list :zoom factor from to))

(defview segment [limits time width theme]
  (let [part (charts/viewport plot (car limits) (cadr limits))]
    (charts/pinchable part width theme :ltr zoom
      (charts/timeline :pulse "Heart rate" part time
        (fn [x] (list :pin x))))))

(defevent move [limits event]
  (on :zoom [factor from to]
    => (scale/pinch '(0 60) limits factor from to))
  (on :pan [delta] => (scale/pan '(0 60) limits delta))
  (on :reset [] => '(0 60))
  (else => limits))
```

- `scale/pinch` places the reading under the previous center at the new center, clamping at the domain edges. Both anchors are fractions from 0 to 1. A factor of 2 halves the visible duration. With factor 1, moving the center pans.
- `(scale/zoom domain limits factor anchor)` keeps one anchor fixed. `scale/pan` takes an offset in data units. Provide zoom buttons and a keyboard-accessible slider as alternatives to pinch.
- `charts/viewport` shares observations with the full plot. It restricts keyboard and pointer selection to visible readings. An offscreen selection keeps its time and readout. Windows without observations are read-only. When only one stop remains in a multi-point timeline, the control becomes a button. Keep the change callback pure.

## Guides and independent axes

```scheme
(def marked
  (charts/with-guides plot
    (list (charts/highlight 10 25 "First interval" #x82eafc)
          (charts/annotation 32 "Signal lost" #x82eafc)
          (charts/reference-line 120 "Target" #xff858b))))
```

Use two selected X values in ascending order for the shaded range. Annotations mark X. Reference lines use the left Y scale. The accessible description includes guide names even when the plot is too small to fit all captions. To compare units, wrap a second dataset with `(charts/right-axis power watts-axis format-watts)` before calling `plot`. Reuse the same axis object for every right-side series. The [release probe](tests/probe/main.moi) exercises both scales and the [Motion reducer](gallery/activity/dashboard.moi) links separate panels.

## Streaming and dense data

```scheme
(def history (scale/stream 256))
(def newer (scale/append-sample history 100 124))
(def readings (scale/stream-samples newer))
```

Each append takes a strictly newer X and a finite reading or `#f` for a gap. It returns a new history and evicts the oldest entry at capacity. Appending takes amortized constant time. Snapshotting and rebuilding a plot cost time proportional to the retained length for one series. Batch arrivals before refreshing large plots. The application owns the timer.

For a custom painter, call `(scale/prepare-trace samples)` once, then `(scale/trace-window trace low high buckets)`. The latter visits the visible interval and at most one neighboring observation per edge, keeping endpoints and extrema in timestamp order. Gaps can increase output size. The timeline caches the most recent geometry. Use `:auto` for dense input because `:all` explicitly requests every visible dot.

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

Pass a palette as the last argument to any chart view. Its arguments are surface, primary text, muted text, accent, formatter and an optional font asset path or `theme/font-family`. Use colors with enough contrast for text on the surface and for the surface color on the accent. The formatter receives the actual amount for the selected sample, layer or goal. Return a short, nonempty string.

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

Clone this repository and run the [gallery](gallery/main.moi) with moi 2.12.0. Select a day, open **Run details** and choose a sampling interval. Pinch or use **−** and **+**, then drag the green overview to pan. **Range** starts a selection at the pinned time. Move to a second reading on either chart to shade the interval. **Reset** returns to the full 36 minutes.

**Replay** feeds one simulated five-second reading every quarter second, retaining the latest ten minutes. Scrubbing pauses playback. **Resume** follows the latest value again. See the [narrow range](gallery/tests/baselines/narrow.png) and [rolling window](gallery/tests/baselines/replay.png). The gallery uses illustrative data and the [Outfit font license](gallery/assets/fonts/outfit-OFL.txt). Only package code, documentation and metadata ship in the ZIP.

```sh
moi deps gallery
moi run gallery --target windows
```

Use `linux` or `macos` on those hosts. The [phone layout](gallery/tests/baselines/phone.png) stacks the charts vertically. See also the [light theme](gallery/tests/baselines/light.png).

## Verify a change

Run `scheme --libdirs src --script tests/benchmark.ss` inside this repository to measure host CPU and allocation for 7, 10,001 and 100,001 samples. The benchmark also reports 100,000 nearest-time queries for 37, 433 and 100,001 irregular timestamps. On a Windows x64 Xeon E-2176M with Chez 10.4.1 these took 51, 102 and 148 ns per query respectively, with less than one Scheme byte per query on average. These are isolated host lookups. Drawing and presentation are measured separately. From the Windows SDK checkout run `moi test --suite vectors` for the separate release rendering benchmark. The gallery [trend](gallery/tests/baselines/inspect-0.png) and [stack](gallery/tests/baselines/inspect-1.png) baselines replay pointer input and check the visual readout.

From the package root beside an SDK checkout run `scheme --libdirs "src;../moi/scheme" --script tests/check.ss`. On Unix separate the paths with a colon. From the SDK checkout run `moi test --suite package-probe --source ../moi-charts` for a fresh ZIP, input tests and a desktop release launch. Add `--target arm64-v8a` or `--target x86_64` for Android. The gallery's Windows software-renderer baselines use `moi test gallery --screenshots` from the package root with the pinned package.

### Release benchmark

Run `tests/benchmark.ss` with the same library paths as the host tests. On Windows x64, Chez 10.4.1 on an Intel Xeon E-2176M took 5.38 ms to reduce 100,001 readings into 320 buckets, 74 µs to pan across 500 readings and 90 ns per rolling append. These timings exclude painting.

For a streaming measurement copy [tests/stream](tests/stream) into a temporary directory, add this package there, then run `moi build . --target windows --release` and launch the extracted executable. The fixture targets 60 updates per second with 256 retained readings. It records 180 intervals between distinct paint callbacks after warmup. The measurement covers CPU-side paint callbacks. Display presentation can differ.

| Windows x64 release renderer | Median | 95th percentile | Over 25 ms | Scheme bytes per paint |
| --- | ---: | ---: | ---: | ---: |
| Direct3D 11 | 16.71 ms | 18.11 ms | 0 | 233,996 |
| SDL GPU with Direct3D 12 | 16.03 ms | 29.29 ms | 29 | 235,869 |

[MIT license](LICENSE)

### Mixed chart benchmark in 0.6.0

Build the same stream fixture in release mode. Set `MOI_CHART_CASE=mixed` in the process environment before launching it. Every tick rebuilds 32 signed bars and a 32-point monotone curve, a second axis, shared tooltip, selection and legend. The fixture measures construction separately from the interval between distinct paint callbacks. The original timeline benchmark remains the default.

On Windows x64 (Xeon E-2176M, Chez 10.4.1), one 180-interval run per renderer gave the following results at 60 requested updates per second. Scheme allocation includes the rest of the frame. These are callback intervals, not input or display latency.

| Renderer | Mean construction | Median interval | 95th percentile | Scheme bytes per paint |
| --- | ---: | ---: | ---: | ---: |
| Direct3D 11 | 1.41 ms | 16.68 ms | 17.66 ms | 685,947 |
| SDL GPU, Direct3D 12 | 1.23 ms | 16.89 ms | 18.03 ms | 715,844 |

### Scale and style benchmarks in 0.7.0

Use the release fixture above with `MOI_CHART_CASE=styled` for gradient bars, diamond markers, a dashed monotone line and a logarithmic right axis. The styled case changes the scale calculation too. Compare the two mixed rows to isolate the version change.

On Windows x64, Xeon E-2176M, Chez 10.4.1, the table gives the median of three runs of each workload, alternating versions and renderers. Each release process recorded 180 intervals after warmup at 60 requested updates per second. Intervals are between paint callbacks. Allocation includes the whole frame.

| Renderer | Workload | Mean preparation | Median interval | P95 interval | Bytes per paint |
| --- | --- | ---: | ---: | ---: | ---: |
| Direct3D 11 | 0.6.0 mixed | 1.36 ms | 16.65 ms | 17.65 ms | 688,277 |
| Direct3D 11 | 0.7.0 mixed | 1.41 ms | 16.66 ms | 17.62 ms | 705,825 |
| Direct3D 11 | 0.7.0 styled | 1.39 ms | 16.65 ms | 17.45 ms | 575,415 |
| SDL GPU | 0.6.0 mixed | 1.26 ms | 15.91 ms | 30.04 ms | 687,447 |
| SDL GPU | 0.7.0 mixed | 1.29 ms | 15.83 ms | 30.39 ms | 707,990 |
| SDL GPU | 0.7.0 styled | 1.30 ms | 15.85 ms | 30.26 ms | 578,207 |

Mixed-chart allocation grew by about 3%. GPU pacing varied across sessions and remains open for investigation. The host benchmark also measures tick generation and date formatting. Over 20,000 calls each on the same machine, linear ticks took 2.57 µs per call, logarithmic ticks 4.41 µs, UTC monthly ticks 7.04 µs and UTC labels 8.68 µs.

### Export benchmark in 0.8.0

Set `MOI_CHART_EXPORT_BENCH=1` for the Motion screenshot suite. It encodes the same 960 × 540 frame three times, excluding capture and document I/O. Use a worker for encoding. To regenerate the built-in Latin atlas, run [the atlas fixture](tests/atlas.moi) as the screenshot entry in a disposable copy of Motion with `CHARTS_MASKS` set to the destination path. The [Outfit license](assets/outfit-ofl.txt) covers the masks.

### Live data benchmarks in 0.9.0

On the same Windows x64 Xeon E-2176M, Chez 10.4.1 reduced a million points to 320 columns in 2.75 ms and 101,033 Scheme bytes per window (100 queries after indexing). Looking up a raw reading averaged 492 ns across 100,000 queries. Appending to a full 65,536-sample ring averaged 113 ns and 32 bytes across 100,000 updates. The index trades extra retained memory for contiguous windows after wrapping.

Repeat the release benchmark with each `MOI_CHART_CASE` below, using the default renderer and `--renderer gpu`. The control is a changing label. Linked renders two independently indexed 65,536-sample traces on one zoom and raw cursor. Each row is one run of 180 warmed intervals. Dispatch measures the timer handler entry to the paint callback. Pointer measures 500 synthetic calls to `locate` on a prepared chart after sampling. Neither measures physical input-to-display latency.

| Renderer | Case | Mean build | P95 interval | P95 dispatch | P95 pointer | Bytes/paint |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| Direct3D 11 | control | — | 17.00 ms | 1.10 ms | — | 10,211 |
| Direct3D 11 | mixed | 1.32 ms | 17.95 ms | 5.32 ms | 94 µs | 707,266 |
| Direct3D 11 | styled | 1.63 ms | 17.87 ms | 5.05 ms | 225 µs | 576,872 |
| Direct3D 11 | linked | 1.10 ms | 17.91 ms | 6.34 ms | — | 691,910 |
| SDL GPU | control | — | 30.50 ms | 1.94 ms | — | 12,221 |
| SDL GPU | mixed | 1.52 ms | 30.78 ms | 6.73 ms | 259 µs | 708,899 |
| SDL GPU | styled | 1.34 ms | 30.71 ms | 4.76 ms | 92 µs | 578,572 |
| SDL GPU | linked | 0.80 ms | 30.50 ms | 7.06 ms | — | 693,545 |

The SDL GPU control also exhibited long gaps with no chart. The control recorded 18 intervals above 25 ms and mixed recorded 36. This separates callback scheduling from construction cost but does not establish a driver or runtime cause. Recheck both on the target device.

### Release checks in 1.0.0

- Run `scheme --libdirs "src;../moi/scheme" --script tests/contract.ss` from the package root on Windows. Use a colon on Unix. This checks exported names against editor metadata and compares calls with the 1.0 signatures. Both editors read the same package manifest.
- [The release workflow](.github/workflows/test.yml) installs the local ZIP in a disposable copy of [the README example](tests/interaction/main.moi). Run `moi test . --screenshots` there. Pixel checks cover heatmap direction and intensity at 1× and 2×, clipping, candles and histogram marks. The functional checks include roles and descriptions. Motion has separate Windows software-renderer baselines.
- Check keyboard focus, arrow-key inspection and both legend checkboxes with an accessibility client. On Ubuntu 24.04, [the Orca probe](tests/reader.ss) checks the focused chart, updated Wednesday reading and both series toggles through AT-SPI in an isolated X11 session. Speech is off during automation. A human listening check remains valuable on every target.
- For the Windows x64 release fixture set `MOI_CHART_BUDGET=1` and run each of `control`, `mixed`, `styled` and `linked` with Direct3D 11 and SDL GPU. Require 180 warmed paint intervals, P95 interval ≤40 ms, P95 timer-to-paint ≤16 ms and ≤1,100,000 Scheme bytes per paint (90,000 for control). Where measured, require mean preparation ≤5 ms and P95 pointer lookup ≤1 ms. The limits detect regressions against the Xeon E-2176M results above. They are neither a frame-rate guarantee nor thresholds for virtual machines.
