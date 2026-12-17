# Queue Generator Configuration Editor Guide

This guide explains how to use the Queue Generator Editor (`make editor`) to modify configurations, such as adding new queue patterns or defining new QC samples.

## Starting the Editor

To start the configuration editor, run the following command in the project root:

```bash
make editor
```

This opens the configuration editor in your browser. The save and GitLab review modes use the employee gate. Use `make editor-review` for the GitLab workflow.

For a no-persistence trial run, use:

```bash
make editor-preview
```

Preview mode supports editing, validation and reload on a core install. The command prints the URL and opens the browser. Running it again reopens the same preview. If port 2718 belongs to another app, qg picks a free port. Open the authenticated editor to save files or submit a GitLab review.

## Overview of the Interface

The editor is organized into several tabs:

- **Overview**: Select and preview valid combinations of parameters.
- **Queue Patterns**: Edit the logic for QC injection sequences (TOML format).
- **Samples**: Define available sample types (CSV table).
- **QC Layouts Well**: Define where QC/Blank samples are located on well plates (CSV table).
- **QC Layouts Tip**: Define where QC/Blank samples are located on tip plates (CSV table).
- **Instrument Config**: Choose which instrument and sampler pairs appear in the queue app and set their output formats and default patterns.

![Overview Tab](../examples/figures/editor_overview.png)


Click a cell to edit it. Use column headings for sorting and the controls beneath them for filtering. Columns such as **Technology** and **Sample type** offer dropdowns with the values in the table. Choose **All** to clear a dropdown. Text filters match partial values. Wide tables scroll inside the page. **Add row** opens the new row for editing. The delete control at the start of a row stays visible while you scroll across columns.

## Configuration dependencies and editing order

Open **Editing order** above the tabs and choose a definition to go straight to it. Dependent sections also link to their prerequisites. Double-click a reference cell to choose an entry from the current draft. Changing a source entry leaves any references to it visible so you can decide whether to replace or clear them.

Use **Create** beside an unresolved table value to open its prerequisite with the missing name and scope filled in. Complete the new draft entry, then click **Return to editing row** to resume at the same cell. An **Open** action leads to the relevant prerequisite when an existing entry needs a change. Each return takes you back one step if you followed more than one prerequisite.

In **Queue Patterns**, put the cursor on a sample ID or after an opening bracket or comma in an injection array, then use **Choose reference** or `Ctrl+Space`. Suggestions come from the pattern's technology. The same control offers technologies in pattern headings, technology-specific output format headings, and technology defaults.

Follow the arrows from the definitions you create first to the configurations that use them. Dotted arrows show conditional dependencies. Reuse existing definitions when adding a sample, pattern, or instrument.

```mermaid
---
config:
  flowchart:
    curve: stepAfter
---
flowchart LR
    accTitle: Queue generator configuration dependencies
    accDescr: Define samples, plates, samplers, instruments, and formats before adding layouts, patterns, methods, and instrument defaults. The steps below describe the dependencies and their conditions.
    samples["Samples"]
    plates["Plate layouts"]
    samplers["Samplers"]
    instruments["Instrument files<br/>and paths"]
    formats["Output formats"]
    qc["QC Layouts<br/>Well or Tip"]
    mapping["Sampler and<br/>plate layouts"]
    patterns["Queue Patterns"]
    methods["Methods"]
    config["Instrument Config"]

    samples --> qc
    plates --> qc
    plates --> mapping
    samplers --> mapping
    samples --> patterns
    qc -.-> patterns
    samples -.-> formats
    samples -.-> methods
    instruments --> methods
    instruments --> config
    methods --> config
    mapping --> config
    formats --> config
    patterns --> config
```

1. **Define the samples and hardware.** In **Samples**, give each technology a `default` row for user samples and assign IDs to its QC samples and blanks. In **Position**, define the sampler type and trays under **Samplers**, and the plate geometry under **Plate layouts**. In **Formatting**, add the technology and instrument under **Instrument files and paths** and define any new **Output formats**. Technology-specific output column overrides use technology names from **Samples**.
2. **Connect the sampler and add QC positions.** In **Position → Sampler and plate layouts**, pair the sampler and plate and choose the queue type (`Vial` or `Plate`). In **QC Layouts Well** or **QC Layouts Tip**, use the table for the sampler type and enter each sample ID and its position for the technology, plate, and QC layout name.
3. **Write the pattern.** In **Queue Patterns**, use sample IDs from the same technology. A pattern that injects QC needs one layout containing **all** its sample IDs, including blanks. To use it on a particular sampler and plate, that layout must match the sampler type and plate.
4. **Add acquisition methods.** In **Methods**, select the technology and instrument from **Formatting** and use **Create methods table** for a new instrument. Set `methods_file` in **Formatting** to `methods/<Technology>/<Instrument>_methods.csv` so qg can find the file written by the editor. The Methods column `sample_type` takes `default` or an ID from **Samples**, such as `QC01`. For each instrument and polarity, the `default` and pattern sample IDs that have explicit method rows must share a `method_name`.
5. **Expose the instrument in the queue app.** In **Instrument Config**, add a row for the technology, instrument, and sampler, then choose the output format and default pattern. Use a default pattern that can run with the sampler's plate and QC layout.

You can edit **Tech Area Defaults** independently. Its `allow_no_layout` setting controls whether the queue app offers queues without QC injections or reserved positions.

**Overview** and **All Combinations** derive their rows from the loaded configuration. After saving or merging a change, reload the saved configuration and check that **All Combinations** includes the intended instrument, sampler, plate layout, QC layout, and pattern.

## Common Tasks

### 1. How to Add a New Queue Pattern

Queue patterns define the sequence of QC shots (Blanks, Standards, Pools) injected at the **start**, **middle**, and **end** of a run.

1.  Navigate to the **Queue Patterns** tab in the editor.
2.  The editor highlights TOML syntax and shows line numbers. Use the **Validate** button to check the draft.
3.  Add a new section for your pattern using the format `[<TechArea>.<PatternName>]`.

![Queue Patterns Tab](../examples/figures/editor_queue_patterns.png)


**Example:** Adding a "HighQC" pattern for Proteomics.

```toml
[Proteomics.high_qc]
description = "High frequency QC for critical samples"
run_QC_after_n_samples = 4         # Inject middle QCs after every 4 user samples
start = ["clean", "QC01", "QC02"]
middle = ["clean", "QC01"]
end = ["clean", "QC01", "QC02"]
separation = ["clean"]             # Optional: injected between project blocks
```

All sample IDs in the pattern, including `clean` and the QC IDs, must be defined in **Samples** and covered by one compatible **QC Layouts Well** or **QC Layouts Tip** layout.

### 2. How to Add a New QC Sample

Adding a new QC sample involves three steps: defining the sample, placing it on the plate, and (optionally) using it in a pattern.

#### Step A: Define the Sample
1.  Navigate to the **Samples** tab.
2.  Add a new row to the table.
    *   **tech_area**: e.g., `Metabolomics`
    *   **sample_id**: Unique identifier (e.g., `NewStd_Mix`). **No spaces.**
    *   **sample_name**: Descriptive name (e.g., `New Standard Mix`).
    *   **sample_type**: Output category (e.g., `QC`).
    *   **description**: Description of what it is.
    *   **inj_vol**: Injection volume in µL.
    *   **file_name_template**: Naming convention for the raw file.

![Samples Tab](../examples/figures/editor_samples.png)


#### Step B: Place the Sample on the Plate
1.  Navigate to the **QC Layouts Well** tab (or **QC Layouts Tip** for tip-based samplers).
2.  Add a new row to the table to specify where this sample is located physically.
    *   **tech_area**: `Metabolomics`
    *   **qc_layout_name**: The layout name you are using (usually `standard`).
    *   **plate_layout**: The specific plate type (e.g., `Vanquish_54`, `Plate_96`). Check which plate layouts are available in the **Position** tab.
    *   **sample_id**: The ID you defined in Step A (`NewStd_Mix`).
    *   **tray/row/col**: Position coordinates.
        *   _Note: You may need to add multiple rows if the sample is present in multiple plate types (e.g., one row for `Vanquish_54` and another for `Plate_96`)._

![QC Layouts Well Tab](../examples/figures/editor_qc_layouts_well.png)


#### Step C: Use the Sample in a Pattern
1.  Navigate to the **Queue Patterns** tab.
2.  Add your new `sample_id` (`NewStd_Mix`) to the `start`, `middle`, or `end` lists of a pattern.

```toml
[Metabolomics.my_new_pattern]
# ...
start = ["blank", "NewStd_Mix", "pooledQC"]
# ...
```

## Inspect changes before saving

Select a combination in **All Combinations** and use **Inspect** to open it in **Overview**. From there you can jump to its queue pattern, acquisition methods or QC layout. A selected QC row shows its well or tip range on a small plate map. **Formatting** shows an example path, and **Position** shows a formatted position from the last validated configuration.

Each TOML editor has a section selector and folding controls. Cursor position and undo history stay available when switching tabs. Editable tables show the filtered row count. **Add row** can prefill values from exact filters. If an incomplete row would be hidden, use **Restore filters** after editing it. **Undo delete** restores the last row removed in that table.

## Validate and Save

**Validate** checks the current draft and updates Overview and All Combinations from the same snapshot. If validation fails, the summary lists affected sections. Select an issue to open its cell or TOML location when available. Check the changed sections summary before saving or submitting for review. If another revision was saved since you opened the editor, copy the draft before reloading.


1.  Click **Validate** above the tabs. It checks sample references, pattern coverage by QC layouts, common method names, and technology-specific output columns. Also check that the instrument, sampler, plate layout, output format, and methods file named in your changes all exist, and that the default pattern is available for the intended combination. Some of these references are resolved when loading the configuration or building a queue.
2.  If validation passes, click **Save all** to write changes to disk, or **Submit for review** in review mode.
3.  In preview mode, use **Reload original** to discard browser edits. Preview mode supports validation of the browser draft.
