# B-Fabric portal (FGCZ)

Most users never need this page. `qg` runs standalone — upload a sample table, get
a queue — with no FGCZ account (see the [local app](users/local_app.md)). This page
covers the **B-Fabric portal app**: the FGCZ deployment that browses LIMS orders,
loads samples directly, and uploads the generated queue back as a workunit. It
requires the `ms-qg[bfabric]` extra and a B-Fabric-authenticated session.

## Install the portal extra

```bash
# Adds B-Fabric auth, LIMS sample loading, workunit upload, and the GitLab launcher
pip install 'ms-qg[bfabric]'
uv sync                        # for development: installs the portal extra by default
```

The standalone app uses FastAPI from the core install. The `ms-qg[bfabric]` extra enables B-Fabric sessions and GitLab review.

## Choose which B-Fabric samples to load

The portal defaults **Sample source** to **Order items**. This includes samples
referenced directly by billable order items, all samples on plates referenced by
order items, and every sample derived from those (B-Fabric child samples, over
any number of processing steps). It prevents container-level additions, such as
facility QC samples that were not ordered, from entering the user-sample queue
accidentally.

Choose **All container samples** to include every sample in the container. Both
sources default to the recorded placement: plate-resident samples stay Plate
samples with their grid position, standalone samples are Vials, so the Queue Type
offered is Plate, Vial, or both for either source. The sample table shows the
B-Fabric sample-type counts for the active choice. The selected sampler does not
alter the Queue Type choices derived from the source.

If samples were physically moved from an injection plate to vials, select **Run plate samples as vials** in **Edit samples**. The portal switches to a Vial queue and assigns positions using the selected sampler and starting well. Clear the checkbox to restore the recorded plate positions. The draft keeps exclusions, names, groups and manual ordering when you convert or add orders. If a sample was registered in multiple wells, choose which well's edits to carry into the vial queue or exclude that sample.

A single order is preselected as the upload destination. For multiple orders, choose **Upload target** before starting the upload. An explicit destination stays selected across rebuilds while that order is eligible. If you remove it, choose a new destination. The upload button shows the destination order ID. Download becomes available after the current run uploads successfully. Earlier upload receipts remain visible in Queue preview.

Below the selection banner one line reports the sample types and the placement of
the admitted samples: how many sit on injection plates (run as Plate), how many sit
only in B-Fabric Storage plates such as extract boxes, how many are loose (both run
as Vial) and, when **Order items** admitted samples through lineage, how many are
derived (child) samples. Storage plates never appear in the plate picker.

When the admitted samples span more than one lineage generation, a **Sample
generations** picker appears next to the plate picker, with every generation
selected: "Original", "Generation 1, child", "Generation 2", each with its count.
Deselecting a generation removes those samples before the Vial or Plate table is
built, so it applies in both modes and feeds Edit Samples.

If the generated queue does not fit the sampler ("Not enough positions"), the app
opens the Edit samples tab and shows the error there, so the
operator can deselect samples or generations.

Projects and orders without order items fall back to all container samples. The
app displays an information callout whenever this fallback applies. In a mixed
multi-container selection, fallback is evaluated independently for each
container.

## Run the portal app (dev)

```bash
make app       # production B-Fabric
make app-test  # test B-Fabric
```

The portal app fails closed without a B-Fabric-authenticated request.
`QG_ALLOW_UNAUTHENTICATED=1` bypasses auth for local dev and runs as an employee —
**never set it in production.** The make targets set `BFABRICPY_CONFIG_ENV`
explicitly so the selected instance does not depend on the developer's
`~/.bfabricpy.yml` default. The deployed entry point is
`uv run uvicorn qg.apps.bfabric_app:app --root-path /queue-gen` (needs `WebappIntegrationSettings`:
`VALIDATION_BFABRIC_INSTANCE`, `SUPPORTED_BFABRIC_INSTANCES`,
`FEEDER_USER_CREDENTIALS`). For the authentication and employee/non-employee access
model, see [user modes](developers/user_modes.md).

## Seed the B-Fabric project cache

- **Dev** (single instance, local `~/.bfabricpy.yml`): `uv run qg-find-projects`
- **Deployment** (all instances in `feeder_user_credentials`): `uv run qg-refresh-cache --all` — see [deployment](developers/deployment.md)

Both write `bfabric_cache/<instance>/bfabric_container.csv`, which the portal app
reads; its "Refresh Projects" button re-runs the dev-style write for the running
instance. These commands require the `ms-qg[bfabric]` extra.

## Deployment

The queue app and config editor both run on `fgcz-r-039` (as the `bfabric` user)
from a single Docker image, deployed via the web-apps repo. The full procedure —
tag → CI image build, bumping `IMAGE_TAG`, redeploy, rollback, and secrets — lives in
**[deployment](developers/deployment.md)**.

> **Security:** never set `QG_ALLOW_UNAUTHENTICATED=1` on a deployment host — it
> disables auth and runs every request as an employee.

## See also

- [User modes (auth)](developers/user_modes.md) — authentication and the
  employee / non-employee access model.
- [Deployment](developers/deployment.md) — production deployment, cache refresh,
  and secrets.

Use the **Container ID** or **Container Name** column filter to find an order. **Refresh projects** is in the upper-right corner beside **Jump to results**. Checked orders stay directly below the order table headers while you scroll and can be unchecked there. **Collapse input** leaves the order count and included sample count visible. Select **Edit orders** to reopen the browser. For a mixed sample source, check the available and included counts beside the conversion option. The plate selector names the affected order and **All plates** clears its filter.

A failed sample or order read offers a retry. If your session has expired, reopen Queue Generator from B-Fabric. When a queue exceeds tray capacity, **Choose fewer plates** takes you to the selection controls and preserves your current view until you use it.
