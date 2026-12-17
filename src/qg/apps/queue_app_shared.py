"""Queue form validation, generation and output helpers."""

from __future__ import annotations

import datetime
from dataclasses import dataclass
from typing import TYPE_CHECKING

import polars as pl
import pydantic
from loguru import logger

from qg.artifacts import save_generation_artifact, save_positioning_artifacts
from qg.config_models.structure import SamplesConfig
from qg.generator import QueueGenerator, format_table, write_queue
from qg.params_models import QueueParameters
from qg.queue_builder import QueueBuilder

if TYPE_CHECKING:
    from qg.config_models.loader import QGConfiguration
    from qg.params_models import PositionedQueueInput, QueueInput


def synthesize_local_orders(full_samples_df: pl.DataFrame) -> list[tuple[int, None]]:
    """Derive the ``selected_orders`` contract from an uploaded sample table.

    Replaces the B-Fabric order browser in the local app: sorts the unique
    ``container_id`` values from the uploaded DataFrame into ascending order and
    returns them as ``(container_id, None)`` tuples — the same shape
    ``selected_orders`` takes in the portal (where the second element is the
    B-Fabric tech-area object).

    Args:
        full_samples_df: Normalized sample DataFrame with a ``container_id`` column.
            An empty frame (no upload yet) produces an empty list.

    Returns:
        Sorted list of ``(container_id, None)`` tuples, one per distinct container.
    """
    if full_samples_df.is_empty():
        return []
    return [(int(c), None) for c in full_samples_df["container_id"].unique().sort().to_list()]


def resolve_output_format(filtered_table: pl.DataFrame, sampler_selected: bool) -> str:
    """Output format implied by the instrument+sampler row (fallback ``xcalibur``)."""
    if sampler_selected and not filtered_table.is_empty():
        formats = filtered_table["output_format"].unique().to_list()
        return formats[0] if formats else "xcalibur"
    return "xcalibur"


def filter_by_column(table: pl.DataFrame, column: str, value: object) -> pl.DataFrame:
    """Filter ``table`` to rows where ``column == value``; pass through when ``value`` is falsy.

    The app narrows the overview table one selection at a time (tech area, instrument,
    sampler, queue type, plate layout, QC layout, pattern) — each step is this filter.
    """
    return table.filter(pl.col(column) == value) if value else table


def resolve_default_qc_frequency(config: QGConfiguration, tech_area: str | None, pattern: str | None) -> int:
    """Selected pattern's ``run_QC_after_n_samples`` (fallback 16 when unresolved)."""
    if tech_area and pattern:
        queue_pattern = config.queue_patterns.get_pattern(tech_area, pattern)
        return queue_pattern.run_QC_after_n_samples if queue_pattern else 16
    return 16


def load_methods_table(config: QGConfiguration, tech_area: str | None, instrument: str | None) -> pl.DataFrame:
    """Methods table for the tech-area/instrument (empty frame when unresolved)."""
    if tech_area and instrument:
        methods = config.methods.get_methods(tech_area, instrument)
        return methods.to_table() if methods else pl.DataFrame()
    return pl.DataFrame()


def available_method_names(
    config: QGConfiguration,
    methods_df: pl.DataFrame,
    tech_area: str | None,
    instrument: str | None,
    pattern: str | None,
) -> tuple[list[str], list[str]]:
    """Method names available for ``(pos, neg)``, intersected across every sample type.

    A queue mixes user samples (the ``default`` sample type) with the QC samples the
    pattern injects, so an offered method must exist for all of them. Sample types with
    no rows in the methods file are unconstrained and skipped from the intersection.
    """

    def intersection(polarity: str) -> list[str]:
        if methods_df.is_empty() or not tech_area or not instrument:
            return []
        methods_for_instr = config.methods.get_methods(tech_area, instrument)
        sample_ids: set[str] = {SamplesConfig.DEFAULT_SAMPLE_ID}
        if pattern:
            queue_pattern = config.queue_patterns.get_pattern(tech_area, pattern)
            sample_ids |= queue_pattern.get_all_sample_ids()
        sets = [methods_for_instr.get_method_names(sid, polarity) for sid in sample_ids]
        non_empty = [s for s in sets if s]
        if not non_empty:
            return []
        return sorted(non_empty[0].intersection(*non_empty[1:]), reverse=True)

    has_polarity = not methods_df.is_empty() and "polarity" in methods_df.columns
    return intersection("pos" if has_polarity else ""), intersection("neg" if has_polarity else "")


def validate_selection(
    config: QGConfiguration,
    *,
    selected_orders: list,
    tech_area: str | None,
    instrument: str | None,
    sampler: str | None,
    queue_type: str | None,
    plate_layout: str | None,
    qc_layout: str | None,
    pattern: str | None,
    filtered_table: pl.DataFrame,
    no_source_message: str,
) -> tuple[bool, list[str]]:
    """Validate every selection is set and a QC layout exists for the combination.

    ``no_source_message`` is the single hint shown before any sample source is chosen
    (portal: ``"Please select an order"``; local: ``"Upload a sample table"``).

    Returns ``(is_valid, errors)``.
    """
    if not selected_orders:
        # Until a source is picked nothing downstream can resolve; show one actionable
        # hint instead of a cascade of "X not selected" entries.
        return False, [no_source_message]

    required_selections = (
        (tech_area, "Tech area not selected"),
        (instrument, "Instrument not selected"),
        (sampler, "Sampler not selected"),
        (queue_type, "Queue type not selected"),
        (plate_layout, "Plate layout not selected"),
        (qc_layout, "QC layout not selected"),
        (pattern, "Pattern not selected"),
    )
    errors = [message for value, message in required_selections if not value]
    if errors:
        return False, errors
    if filtered_table.is_empty():
        return False, ["No valid combination found"]

    queue_pattern = config.queue_patterns.get_pattern(tech_area, pattern)
    if queue_pattern.get_all_sample_ids():
        qc_samples = config.get_qc_samples(tech_area, qc_layout, plate_layout, config.samplers.get_sampler(sampler))
        if not qc_samples:
            return False, [f"No QC samples for {tech_area}/{qc_layout}/{plate_layout}"]

    return True, []


def resolve_qc_layout_preview(
    config: QGConfiguration,
    *,
    tech_area: str | None,
    sampler: str | None,
    plate_layout: str | None,
    qc_layout: str | None,
    pattern: str | None,
    raw_queue_df: pl.DataFrame | None,
) -> pl.DataFrame | None:
    """Effective QC layout: the QC layout intersected with the sample_ids the pattern injects.

    Returns None for patterns that inject no QC (the intersection is empty). Once a queue
    has been generated, well-plate samplers gain a ``visits`` column counting touches per
    well; tip samplers expose ranges (per-range visit counts are not computed yet).
    """
    if not (tech_area and sampler and plate_layout and qc_layout and pattern):
        return None
    sampler_obj = config.samplers.get_sampler(sampler)
    samples = config.get_qc_samples(tech_area, qc_layout, plate_layout, sampler_obj)
    # Keep only the layout rows the selected pattern actually injects. For the
    # `no_layout` option the pattern is empty, so this yields nothing (no preview).
    queue_pattern = config.queue_patterns.get_pattern(tech_area, pattern)
    used_sample_ids = queue_pattern.get_all_sample_ids()
    samples = [s for s in samples if s.sample_id in used_sample_ids]
    if not samples:
        return None
    if sampler_obj.is_tip:
        # TODO: per-range visit counts for tip samplers (Evosep) — needs interval intersection.
        rows = [
            {"sample_id": s.sample_id, "tray": s.tray, "range": f"{s.position_start}-{s.position_end}"} for s in samples
        ]
        return pl.DataFrame(rows)
    rows = [{"sample_id": s.sample_id, "tray": s.tray, "pos": f"{s.row}{s.col}"} for s in samples]
    preview = pl.DataFrame(rows)
    if raw_queue_df is not None and not raw_queue_df.is_empty():
        well_counts = (
            raw_queue_df.group_by(["tray", "row", "col"])
            .agg(pl.len().alias("visits"))
            .with_columns(pl.concat_str(["row", pl.col("col").cast(pl.Utf8)]).alias("pos"))
            .select(["tray", "pos", "visits"])
        )
        # Align dtypes — preview's tray is Utf8 from the dict; queue's tray may be int.
        well_counts = well_counts.with_columns(pl.col("tray").cast(preview["tray"].dtype))
        preview = preview.join(well_counts, on=["tray", "pos"], how="left").with_columns(pl.col("visits").fill_null(0))
    return preview


def build_queue_parameters(
    *,
    tech_area: str | None,
    instrument: str | None,
    sampler: str | None,
    output_format: str,
    queue_pattern: str | None,
    queue_type: str | None,
    plate_layout: str | None,
    qc_layout_name: str | None,
    polarity_flags: dict[str, bool],
    date: datetime.date,
    user: str,
    queue_name: str,
    method_pos: str | None,
    method_neg: str | None,
    randomization: str,
    inj_vol_text: str,
    qc_frequency_text: str,
    start_position: str | None,
    start_tray: str | None,
    level_concentrations: dict,
    seed: int | None = None,
) -> tuple[QueueParameters | None, pydantic.ValidationError | None]:
    """Assemble ``QueueParameters`` from the sidebar control values.

    Takes the raw control values (widget ``.value``) and applies the light
    conversions the form needs: parse the inj-vol / QC-frequency text, collapse
    the polarity checkboxes and the per-polarity method selections, format the
    date, and default the optional start position/tray. Returns ``(params,
    error)`` — the ``pydantic.ValidationError`` is returned, not raised, so the
    caller can surface it in the UI. Non-numeric inj-vol / QC-frequency text
    still raises ``ValueError`` (unchanged from the original inline cell).
    """
    try:
        inj_vol = float(inj_vol_text) if inj_vol_text.strip() else None
    except ValueError as exc:
        raise ValueError("Sample volume must be a positive finite number.") from exc
    try:
        qc_freq = int(qc_frequency_text) if qc_frequency_text.strip() else None
    except ValueError as exc:
        raise ValueError("QC frequency must be a positive whole number.") from exc
    try:
        polarity = [p for p in ("pos", "neg") if polarity_flags.get(p)]
        method = {pol: val for pol, val in (("pos", method_pos), ("neg", method_neg)) if val}
        params = QueueParameters.model_validate(
            {
                "tech_area": tech_area,
                "instrument": instrument,
                "sampler": sampler,
                "output_format": output_format,
                "queue_pattern": queue_pattern,
                "queue_type": queue_type,
                "plate_layout": plate_layout,
                "qc_layout_name": qc_layout_name,
                "polarity": polarity,
                "date": date.strftime("%Y%m%d"),
                "user": user.strip(),
                "queue_name": queue_name.strip(),
                "method": method,
                "randomization": randomization,
                **({"seed": seed} if seed is not None else {}),
                "inj_vol_override": inj_vol,
                "qc_frequency_override": qc_freq,
                "start_position": start_position if start_position is not None else "A1",
                "start_tray": start_tray if start_tray is not None else "",
                "level_concentrations": level_concentrations,
            }
        )
        return params, None
    except pydantic.ValidationError as exc:
        return None, exc


def build_queue_input(
    config: QGConfiguration,
    queue_parameters: QueueParameters | None,
    sample_df: pl.DataFrame | None,
    *,
    has_samples_source: bool,
    provenance_instance: str | None = None,
) -> tuple[QueueInput | None, str | None]:
    """Build a ``QueueInput`` once, shared by the Parameters tab and generation.

    Resolves the randomization seed up front for randomized modes so the Parameters
    tab, the params-JSON download, and (portal) the workunit all record the same
    reproducible seed. ``provenance_instance`` is stamped onto
    ``QueueParameters.bfabric_instance`` when given (portal mode); local mode leaves
    it ``None``.

    Args:
        has_samples_source: whether a sample source is present at all (portal:
            ``selected_orders`` truthy; local: a file was uploaded). Guards building
            before the user has provided any input.

    Returns:
        ``(queue_input, error_message)`` — exactly one is non-None on a real attempt.
    """
    if not (queue_parameters and has_samples_source and sample_df is not None):
        return None, None
    try:
        builder = QueueBuilder(config).with_parameters(queue_parameters)
        if provenance_instance is not None:
            builder = builder.with_bfabric_instance(provenance_instance)
        if not sample_df.is_empty():
            builder = builder.add_samples_from_dataframe(sample_df)
        return builder.build(), None
    except ValueError as exc:
        return None, str(exc)


@dataclass
class GenerationResult:
    """Outcome of a single ``build_rows()`` pass (called exactly once)."""

    generated_df: pl.DataFrame | None = None
    raw_df: pl.DataFrame | None = None
    output_str: str | None = None
    positioned_input: PositionedQueueInput | None = None
    file_extension: str = ".csv"
    error: str | None = None


def generate_queue(
    config: QGConfiguration,
    queue_input: QueueInput | None,
    queue_parameters: QueueParameters | None,
) -> GenerationResult:
    """Run generation once so preview and downloaded file are identical.

    Randomization is non-deterministic per build, so ``build_rows()`` must be
    called a single time and its result reused for both the preview table and the
    downloaded content.
    """
    result = GenerationResult()
    if queue_input is None:
        return result
    try:
        result.positioned_input = queue_input.position_queue()
        generator = QueueGenerator(config, result.positioned_input)
        queue_rows = generator.build_rows()
        result.raw_df = queue_rows.to_table()
        result.generated_df = format_table(
            queue_rows, generator.output_format, generator.plate_layout, generator.tech_area
        )
        result.output_str = write_queue(result.generated_df, generator.output_format)
        result.file_extension = generator.file_extension
    except ValueError as exc:
        logger.exception("Queue generation failed")
        err = str(exc)
        if "Not enough trays" in err:
            sampler = queue_parameters.sampler if queue_parameters else "sampler"
            result.error = (
                f"{err}\n\n"
                f"The {sampler} sampler cannot hold this many plates simultaneously. "
                f"Either select fewer plates, or use a sampler with more tray positions "
                f"(e.g., Vanquish has 4 trays)."
            )
        else:
            result.error = err
    return result


def queue_output_filename(
    queue_parameters: QueueParameters | None, container_ids: list[int], file_extension: str
) -> str | None:
    """`<date>_<instrument>_<container ids>.<ext>` — the downloaded queue file name."""
    if queue_parameters is None:
        return None
    ids_str = "_".join(str(c) for c in container_ids) if container_ids else "queue"
    return f"{queue_parameters.date}_{queue_parameters.instrument}_{ids_str}{file_extension}"


def params_json_filename(queue_parameters: QueueParameters, sample_df: pl.DataFrame) -> str:
    """`<tech>_<sampler>_c<container ids>_n<count>.json` — the params download name."""
    ids_str = "_".join(str(c) for c in sample_df["container_id"].unique().sort().to_list())
    sampler = queue_parameters.sampler.replace(".", "_")
    return f"{queue_parameters.tech_area}_{sampler}_c{ids_str}_n{len(sample_df)}.json"


def commit_run_artifacts(
    source_input: QueueInput,
    positioned_input: PositionedQueueInput,
    raw_queue: pl.DataFrame,
    *,
    stem: str | None = None,
) -> None:
    """Persist audit artifacts at an explicit download or upload commit point."""
    stem = save_positioning_artifacts(source_input, positioned_input, stem=stem)
    save_generation_artifact(positioned_input, raw_queue, stem=stem)


def suffix_options_for_tech(config: QGConfiguration, tech_area: str) -> list[str]:
    """Sample-name suffix options for a tech area.

    The prep-type vocabulary is per-tech and lives in ``ui/tech_area_defaults.toml``
    (``sample_name_suffixes``); e.g. Proteomics offers ``enriched`` / ``total`` /
    ``lip``. The ``none`` no-op is prepended here as a UI concern, so every tech
    area — including those with no vocabulary yet — offers at least ``none``.
    """
    return ["none", *config.tech_area_defaults.get_sample_name_suffixes(tech_area)]


def is_capacity_error(generation_error: str | None) -> bool:
    """Return whether a generation error means the samples exceed the sampler's positions."""
    return bool(generation_error) and "Not enough positions" in str(generation_error)


def generation_label(generation: int, count: int) -> str:
    """Return the sample-generation picker label for one lineage generation."""
    if generation == 0:
        return f"Original ({count})"
    if generation == 1:
        return f"Generation 1, child ({count})"
    return f"Generation {generation} ({count})"
