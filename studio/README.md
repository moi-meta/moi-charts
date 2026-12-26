# Chart Studio 0.1.2

Choose **Radar** with both series visible. The dashed comparison uses
`(charts/line-style 3 8 6 -2)` at the default width. Compare the preview
with **Code** or export a PNG or SVG to see the same phase at each corner.

Edit a chart and take its source into a moi project. The playground uses the published moi-charts 1.2.0 package. All datasets, including the live market and sensor feeds, are simulated locally.

[![Bar chart with the style inspector](tests/baselines/bar.png)](lab/inspector.moi)

The source panel uses [measured text](https://github.com/moi-meta/moi/blob/v2.11.0/docs/views.md#multiline-text) to reflow each line when the window or system font scale changes. Copy, Save and Share use the original source.

From this directory with moi 2.12.0 or a later 2.x SDK on PATH, run the following.

```sh
moi deps .
moi test .
moi run . --target windows
```

For Android use `moi run . --target arm64-v8a --serial DEVICE_ID`. Run `moi test . --screenshots` on Windows for the software renderer baselines.

1. Open the gallery and type a chart name or category. Choose **Pie** and select a slice. Adjust the highlight and gap in **Style**. Try **Bar** with the optional indicator.
2. Edit the values under **Data**. Open **Code** to copy a complete `main.moi`. Add moi-charts 1.2.0 to the destination project before running it.
3. Use **Export** for the plotted rows or source. Chart types supporting snapshots also offer a 1200 × 700 PNG and scalable SVG.
4. Choose **Performance** to generate up to one million readings on a worker. Index construction and window selection have separate timings. Neither includes drawing time. The chart and generated source use the smaller window of samples.

The [model](lab/model.moi) owns editable state. The [plot builder](lab/plot.moi) shares the declaration between preview and source generation. Fonts ship under the [SIL Open Font License](assets/fonts/outfit-OFL.txt).
