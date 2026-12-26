# Changelog

## 1.2.0

- Set the starting phase of dashed lines and radar outlines with a fourth `line-style` argument. A dash that crosses a corner keeps its join, including the closing edge of a radar chart.
- Use moi 2.12.0 geometry for live rendering, SVG and PNG. Older SDKs can keep the 1.1.0 pin.

## 1.1.0

- Close default gaps between slices and remove the default bar stripe. Configure gap, expansion, outline and the inset bar indicator independently.
- Animate bar and sector emphasis on hover, press, selection and exit. Customize highlight, timing and easing, or disable motion. Preserve picking, keyboard access, reduced motion and settled exports.

## 1.0.0

- Stabilize the [public API](README.md#using-1x) for SDK 2.7 through the rest of the 2.x line. Include all 100 exported names in the shared editor contract, including the main library’s re-export of `series`.
- Check actual exports and documented signatures, regional pixels in both directions, accessible keyboard interactions and release performance budgets.
- Try two linked observations on any Insights report using Guide, Next and Done. Selecting a mark takes control. Finishing the guide restores earlier filters.

## 0.9.0

- Add candlesticks, OHLC ticks, box plots, histograms, labeled heatmaps and waterfall charts. Preserve original samples in exported tables and describe selected ranges for assistive technology.
- Index immutable and live traces in blocks. Append to a bounded ring and query exact readings independently of display reduction.
- Add Ranges, Stats and Balance to Motion and benchmark linked plots, million-point viewports, pointer queries and timer-to-paint delays.

## 0.8.0

- Prepare reusable charts. Inspect points by position or select a visible sample by name and index without changing the model.
- Extend Cartesian charts with custom scales, labels, marker renderers, scoring and layered annotations.
- Save the settled plot as PNG or SVG, or all raw samples as CSV. Motion adds export controls below each Insights plot.
- Include a portable Outfit Medium mask atlas under the SIL Open Font License. Applications can supply a shaped text mask.

## 0.7.0

- Choose rounded linear, logarithmic, categorical and UTC calendar scales. Set explicit boundaries and formatters. Read independent value axes and measure localized labels in both directions.
- Style gridlines, ticks, markers, dashed lines and gradient fills. Use custom selection views and control tween duration and easing.
- Try **Insights → Volume** in Motion to compare monthly distance and power across effort durations. Existing 0.6.0 chart declarations still work.
- Exercise tick generation, hit testing, interrupted animation, reduced motion and screenshot regressions. Use the styled release workload to measure frame intervals and allocation.

## 0.6.0

- Compose series, axes, headings and interactions with `chart`. Keep using the existing timelines, gauges, trends and painters.
- Compare signed grouped bars, mixed plots, scatter and bubble data. Add radar, pie, doughnut and polar area charts.
- Inspect marks with pointer, touch or keyboard. Control selection and animated legend checkboxes through your own model.
- Explore five new Insights reports in Motion. Run the mixed-chart benchmark to measure frame intervals and preparation separately.

## 0.5.0

- Use moi 2.7.0 multi-touch for pinch zoom and two-finger pan. Keep arrows, Home, End and single-finger scrubbing on visible samples.
- Share the selected time across windows, highlight a range and add annotations, thresholds or a separate right axis.
- Retain bounded histories and reduce dense traces without replacing raw readouts with interpolated values.
- Explore the simulated run in Motion with linked zoom, a draggable overview and pausable replay.

## 0.4.0

- Inspect irregular timestamps and multiple series on numeric axes. Choose automatic, visible or hidden markers and linear, stepped or monotone interpolation. Missing observations split the trace.
- Link hover and touch previews, then pin a raw X using the keyboard, mouse or touch. Read the underlying observations with `readout`.
- Motion now uses the same simulated measurements for both its plots and readouts. Open Run details to switch between minute and five-second readings.
- Use moi 2.6.0 for custom slider mapping, explicit font families and native-pixel labels. Existing trend, gauge and column calls remain available. Earlier SDKs can keep the previous package pin.

## 0.3.0

- Preview the nearest sample with a pointer or touch, inspect stacked segments during transitions and see the amount behind a gauge. The selected value remains accessible during preview.
- Customize tooltip text and tap events with `inspection`. Motion links the selected day across views and names the tapped training segment.
- Use moi 2.5.0 or later for native connected strokes, smoothed fills and adaptive arcs. Existing view calls still work. Upgrade with `moi update moi-charts --registry https://moi-meta.github.io/moi-registry/registry-sdk2.json`.

## 0.2.0

The interactive chart update moves to the 0.2 line. The signed 0.1.0 release and all preview pins remain available.

- Use `columns` for one series of nonnegative values. It takes the same arguments as `trend`, uses the accent color and starts at zero. The accessible readout announces the value once.
- Switch between the curve and columns in Motion without losing the selected day. The gauge, totals and training chart follow the same selection.
- Upgrade from a preview or 0.1.0 with `moi update moi-charts@0.2.0 --registry https://moi-meta.github.io/moi-registry/registry-sdk2.json`. The 0.1.0 API stays available.

## 0.1.0

First stable package release for moi 2.4.0. Use the public registry with the 2.4.0 SDK.

- Explore a signed trend or stacked columns by tapping, scrubbing or using the keyboard. A shared selection can drive several views. Both controls expose the selected value and the stack breakdown to assistive technology.
- Show goal completion on an animated semicircle. The actual amount remains available above the target. Stacks and goals follow system motion preferences.
- Choose colors, a number formatter and an optional font per chart. Dense traces keep the selected point and local extrema.
- Run the Motion gallery at desktop or phone widths. Its activity data is illustrative.

### Upgrading from preview.5

The original four painter arguments and zero-based `series` still work. Bars have rounded corners. Sparklines now fit their data range and interpolate without overshooting. Use `line` for straight segments on the old zero baseline.
