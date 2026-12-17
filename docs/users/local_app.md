# Local app (no B-Fabric)

The **standalone** queue app lets you generate an instrument queue from a sample
table you upload — no FGCZ/B-Fabric account, no LIMS. It shares the full
generation pipeline, QC patterns, randomization, and visualizations with the
portal app; only the sample *source* (a file upload instead of a B-Fabric order)
and the *output* (a local download instead of a workunit upload) differ.

## Launch

```bash
make app-local
# or
qg-app-local
# or
uv run --no-group portal qg-app-local
```

No `QG_ALLOW_UNAUTHENTICATED` and no B-Fabric packages are needed — this works on a core `pip install ms-qg`. The launcher prints the app URL and opens it. It tries `127.0.0.1:2718` first and picks a free port if it is occupied. Use `--no-browser` to launch from a terminal without opening a tab.

## 1. Upload a sample table — or load a bundled example

Drop a **`.csv`** or **`.xlsx`** file on the landing page, **or** pick one from the
**bundled-example dropdown** (single-project vial/plate, an 80-sample run, and a
3-project multi-container set) to load it directly — no file hunting needed. A
**download** button next to the dropdown saves the selected example as an editable
template for your own data. An uploaded file takes precedence over a selected
example, and the page shows which source is active. The same examples also live in
[`docs/examples/`](../examples/README.md)
for browsing.

A table with both `plate_id` and `grid_position` loads in **Plate** mode. A table with neither loads in **Vial** mode. If just one placement column is present, complete the file or choose **Use as vials** to ignore the partial placement. Blank tray values use **Starting tray** and the next available trays. Explicit tray assignments are reserved first.

**Vial** — required `sample_name`, `sample_id`, `container_id`; optional
`tube_id`, `grouping_var`.

**Plate** — required `sample_name`, `sample_id`, `container_id`, `plate_id`,
`grid_position`; optional `tray`, `grouping_var`.

Header spellings such as `Sample Name`, `Sample ID`, `Tube ID`, `Container ID`
(and the B-Fabric export names) are accepted and normalized; unknown columns are
ignored. `sample_id` must be unique whole numbers. `container_id` is a generic
group id — samples are grouped and shuffled within each `container_id`, and a
`separation` QC block is inserted between containers, so a single upload can span
several projects.

Clear errors are shown for unreadable files, unknown extensions, missing required
columns, and duplicate `sample_id`s.

## 2. Configure and generate

Use the sidebar exactly as in the portal app: Technology → Queue Type → Sampler → Instrument → Plate Layout → QC Layout → Pattern, plus polarity, methods,
randomization, date, user, injection volume, and QC frequency. The **Sample
Selection** tab lets you uncheck samples or reorder them.

- **Randomization** shuffles samples within each container. The two blocked modes use the Group column. Once a queue generates, its seed stays stable through edits. **Reshuffle** chooses another seed. The seed also supplies the automatic queue name.
- **Collapse input** keeps the source and included count visible. **Jump to results** focuses the output panel. The preview shows the injection breakdown and an optional raw view with acquisition numbers and complete paths.
- The **Visualizations** tab shows the plate layout and the acquisition-order
  timeline, each annotated with an η² **balance score** (0 = group evenly
  interleaved, 1 = fully separated). Uploads with a `grouping_var` make this
  meaningful; ungrouped tables show `N/A`.

New queues start with **Sample volume (µL)** set to 1. Clear it to use the configured volume shown beneath the field. Enter a positive volume and, if overriding **QC frequency**, a positive whole number. Keep at least one polarity selected. Correct invalid settings before downloading.

## 3. Download

On the **Queue Preview** tab the **Download Queue File** button is enabled as soon
as a queue is generated (no upload step). The **Parameters** tab shows the total injections, sample count, and counts for QC, blanks, and standards. When a sample runs in both polarities, the summary also shows the separate sample injection count. The run settings sit above a read-only JSON viewer. Use the arrows beside the line numbers to fold and unfold objects or arrays. Keep the file from **Download Parameters JSON** for reproducibility. Feeding it back through the CLI (`qg params.json -o queue.csv`) regenerates the same queue.

## Reproduce a saved run

Choose **Saved run** to upload Parameters JSON or select a bundled saved run. The app uses the embedded configuration and saved seed, displays the effective settings, and regenerates the preview and downloads. **Exit replay** restores your sample draft. In **Sample table** mode, choose an example or upload your own file. Apply a bundled example’s instrument and sampler with **Use recommended settings**.

## Differences from the portal app

| | Local app | Portal app |
|--|-----------|------------|
| Sample source | CSV/XLSX upload | B-Fabric order browser |
| Auth | none | B-Fabric session |
| Output | direct download | workunit upload (download gated behind it) |
| Install | core `ms-qg` | `ms-qg[bfabric]` |
