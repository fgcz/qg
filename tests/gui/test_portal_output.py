"""User-visible queue output and workunit scenarios from the portal suite."""

import xml.etree.ElementTree as ET
from collections import Counter

import pytest
from playwright.sync_api import Page, expect

from tests.gui.queue_browser import choose, download, expect_included, open_portal, parameters, queue_csv, tab, vanquish

pytestmark = pytest.mark.bfabric
PROTEOMICS_SAMPLES = [f"Sample_{number:02d}" for number in range(1, 13)]


def test_user_can_override_injection_volume_without_changing_qc(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    page.get_by_label("Injection volume (µL)", exact=True).fill("5")
    _, rows = queue_csv(page, 37180)
    user = [row for row in rows if row["Sample Name"] in PROTEOMICS_SAMPLES]
    qc = [row for row in rows if row["Sample Name"] == "autoQC01"]
    assert len(user) == 12
    assert {float(row["Inj Vol"]) for row in user} == {5.0}
    assert qc and {float(row["Inj Vol"]) for row in qc} == {2.0}


def test_qc_frequency_override_changes_injection_cadence(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    page.get_by_label("QC frequency", exact=True).fill("4")
    _, rows = queue_csv(page, 37180)
    assert sum(row["Sample Name"] == "autoQC01" for row in rows) == 4
    assert sum(row["Sample Name"] in PROTEOMICS_SAMPLES for row in rows) == 12


def test_downloaded_parameters_reflect_the_current_settings(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    page.get_by_label("Date", exact=True).fill("2026-05-20")
    data = parameters(page)
    settings = data["parameters"]
    assert (settings["tech_area"], settings["instrument"], settings["sampler"]) == (
        "Proteomics",
        "ASTRAL_1",
        "Vanquish",
    )
    assert (settings["queue_type"], settings["queue_pattern"], settings["polarity"]) == ("Plate", "standard", ["pos"])
    assert {"randomization", "date", "user", "method", "inj_vol_override", "qc_frequency_override"} <= settings.keys()
    assert settings["date"] == "20260520"
    assert {cell["sample"]["container_id"] for cell in data["queue"]["cells"]} == {37180}


def test_blank_queue_name_uses_the_hexadecimal_seed(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    name = page.get_by_label("Queue name", exact=True)
    expect(name).to_have_value("")
    expect(name).to_have_attribute("placeholder", "Automatic (seed)")
    settings = parameters(page)["parameters"]
    assert settings["queue_name"] == f"{settings['seed']:08x}"


def test_queue_name_is_normalized_in_the_ui_and_export(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    page.get_by_label("Queue name", exact=True).fill("Hello World")
    expect(page.get_by_text("Queue name in data path · Hello_World", exact=True)).to_be_visible()
    assert parameters(page)["parameters"]["queue_name"] == "Hello_World"


def test_random_order_contains_each_sample_once(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    choose(page, "Randomization", "random")
    _, rows = queue_csv(page, 37180)
    actual = [row["Sample Name"] for row in rows if row["Sample Name"].startswith("Sample_")]
    assert Counter(actual) == Counter(PROTEOMICS_SAMPLES)
    assert actual != PROTEOMICS_SAMPLES


def test_excluded_sample_is_absent_from_the_export(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    tab(page, "Edit samples")
    page.get_by_role("checkbox", name="Include Sample_05", exact=True).uncheck()
    expect(page.get_by_text("11 of 12 included", exact=True)).to_be_visible()
    _, rows = queue_csv(page, 37180)
    actual = [row["Sample Name"] for row in rows if row["Sample Name"].startswith("Sample_")]
    assert actual == [sample for sample in PROTEOMICS_SAMPLES if sample != "Sample_05"]


def test_suffix_is_applied_once_to_user_samples_and_leaves_qc_unchanged(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    tab(page, "Edit samples")
    choose(page, "Append sample name suffix", "enriched")
    _, rows = queue_csv(page, 37180)
    names = [row["Sample Name"] for row in rows]
    assert [name for name in names if name.startswith("Sample_")] == [f"{name}_enriched" for name in PROTEOMICS_SAMPLES]
    assert {name for name in names if not name.startswith("Sample_")} == {"autoQC01", "autoQC02", "clean"}


def test_multi_order_export_keeps_sample_groups_and_both_container_ids(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180, 37181)
    vanquish(page)
    expect(page.get_by_label("Instrument", exact=True).get_by_role("option", name="LUMOS_2", exact=True)).to_have_count(
        0
    )
    name, rows = queue_csv(page, 37181)
    assert "37180" in name and "37181" in name
    user = [row for row in rows if row["Sample Name"].startswith(("Sample_", "B_"))]
    assert [row["Sample Name"] for row in user[:12]] == PROTEOMICS_SAMPLES
    assert len(user) == 16
    assert all("_C37180_" in row["File Name"] for row in user[:12])
    assert all("_C37181_" in row["File Name"] and row["Sample Name"].startswith("B_") for row in user[12:])


def test_mixed_order_conversion_exports_plate_and_loose_samples_at_vial_positions(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180, 37182)
    vanquish(page, mode="Vial")
    expect_included(page, 1)
    convert = page.get_by_role("checkbox", name="Run plate samples as vials", exact=True)
    convert.check()
    expect_included(page, 13)
    choose(page, "Starting tray", "R")
    choose(page, "Starting well", "B2")

    _, rows = queue_csv(page, 37182)
    user = [row for row in rows if row["Sample Name"].startswith(("Sample_", "Vial_Sample_"))]
    assert Counter(row["Sample Name"] for row in user) == Counter([*PROTEOMICS_SAMPLES, "Vial_Sample_01"])
    assert sorted(row["Position"] for row in user) == [
        *(f"R:B{column}" for column in range(2, 10)),
        *(f"R:C{column}" for column in range(1, 6)),
    ]

    tab(page, "Edit samples")
    convert.uncheck()
    expect_included(page, 1)
    expect(page.get_by_role("checkbox", name="Include Vial_Sample_01", exact=True)).to_be_checked()


@pytest.mark.parametrize(
    "container, technology, prefix, size", [(37195, "Metabolomics", "Met", 6), (37190, "Lipidomics", "Lip", 8)]
)
def test_metabolite_and_lipid_exports_have_one_injection_per_polarity(
    page: Page, portal_url: str, container: int, technology: str, prefix: str, size: int
):
    open_portal(page, portal_url, container, technology=technology)
    vanquish(page, "EXPLORIS_3")
    _, rows = queue_csv(page, container)
    for number in range(1, size + 1):
        sample = f"{prefix}_{number:02d}"
        files = [row["File Name"] for row in rows if row["Sample Name"] == sample]
        assert len(files) == 2, sample
        assert sum("_pos" in name for name in files) == 1, sample
        assert sum("_neg" in name for name in files) == 1, sample


def test_timstof_hystar_download_is_a_complete_xml_sequence(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    choose(page, "Queue type", "Plate")
    choose(page, "Sampler", "Evosep")
    choose(page, "Instrument", "TIMSTOF_1")
    page.get_by_role("button", name="Upload to B-Fabric", exact=True).click()
    name, path = download(page, "Download queue file")
    assert name.endswith(".xml")
    root = ET.parse(path).getroot()
    assert root.tag == "SampleTable"
    samples = root.findall("Sample")
    assert samples
    assert all({"Position", "SampleID", "DataPath", "SuperMethod"} <= sample.attrib.keys() for sample in samples)


def test_mock_workunit_reports_both_uploaded_resources(page: Page, portal_url: str):
    open_portal(page, portal_url, 37180)
    vanquish(page)
    expect(page.get_by_role("button", name="Download queue file")).to_be_disabled()
    page.get_by_role("button", name="Upload to B-Fabric", exact=True).click()
    expect(page.get_by_role("status").filter(has_text="Would create workunit")).to_contain_text(
        "Would create workunit in container 37180 with 2 resources."
    )
    expect(page.get_by_role("link", name="Download queue file")).to_be_visible()
