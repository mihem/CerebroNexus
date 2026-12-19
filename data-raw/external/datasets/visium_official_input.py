"""Writes a multi-section Visium data set as a Builder input the way a scanpy or
spatialdata-io user holds it: an AnnData h5ad (scanpy.read_visium per section,
concatenated) or a SpatialData store (spatialdata_io.visium per section,
combined), zipped.

    python visium_official_input.py <h5ad|spatialdata> <outs_dir> <obs_extra.csv> <output>

`outs_dir` holds one Space Ranger run per section: its `outs/` folder,
`<outs_dir>/<section>/outs/filtered_feature_bc_matrix.h5` and
`<outs_dir>/<section>/outs/spatial/` (tissue_positions[_list].csv or
tissue_positions_list.txt, scalefactors_json.json, tissue_hires_image.png and,
when there is one, tissue_lowres_image.png), and `<outs_dir>/sections.txt`
lists the sections, one per line, in order. `obs_extra.csv` has the spots as
`<section>_<barcode>` in its first column and any further columns (donor, layer,
...) to keep in `obs`.

The objects are not touched after the official readers made them, except for
what any analysis does: the counts stay in `layers["counts"]`, X is
log-normalised, and PCA, UMAP and Leiden clusters follow the scanpy tutorial.
Spot positions stay as the readers leave them (full-resolution pixels, rows
counting downwards) and the pictures stay in the object.

Requires: anndata, scanpy, igraph, leidenalg, pandas and, for spatialdata,
spatialdata, spatialdata-io and geopandas.
"""

import json
import shutil
import sys
import tempfile
import zipfile
from pathlib import Path


def _require_packages(kind):
    """Stop with a plain message, before the imports below, if a package is missing."""
    import importlib.util

    pip_names = {"spatialdata_io": "spatialdata-io"}
    needed = ["anndata", "scanpy", "igraph", "leidenalg", "pandas"]
    if kind == "spatialdata":
        needed += ["spatialdata", "spatialdata_io", "geopandas"]
    missing = [m for m in needed if importlib.util.find_spec(m) is None]
    if missing:
        names = " ".join(pip_names.get(m, m) for m in missing)
        sys.exit(
            f"This Python ({sys.executable}) is missing: {', '.join(missing)}.\n"
            f"Install them, for example:  pip install {names}"
        )


if __name__ == "__main__" and len(sys.argv) > 1:
    _require_packages(sys.argv[1])

import anndata as ad
import pandas as pd
import scanpy as sc


def read_sections(outs):
    names = (Path(outs) / "sections.txt").read_text().split("\n")
    return [name.strip() for name in names if name.strip()]


def stage_section(outs, section, work):
    """A Space Ranger folder as scanpy and spatialdata-io expect it: the
    HumanPilot positions are `tissue_positions_list.txt`, a name neither reader
    knows, so a staged copy of the folder links the files under the names the
    readers look for."""
    source = Path(outs) / section / "outs"
    target = Path(work) / section
    (target / "spatial").mkdir(parents=True)
    (target / "filtered_feature_bc_matrix.h5").symlink_to(
        (source / "filtered_feature_bc_matrix.h5").resolve()
    )
    for file in (source / "spatial").iterdir():
        name = "tissue_positions_list.csv" if file.suffix == ".txt" else file.name
        (target / "spatial" / name).symlink_to(file.resolve())
    add_lowres_image(target / "spatial")
    return target


def add_lowres_image(spatial):
    """Both readers want a lowres picture next to the hires one. A run without
    it (the DLPFC sections) gets the one Space Ranger would have made: the hires
    picture scaled by tissue_lowres_scalef / tissue_hires_scalef."""
    lowres = spatial / "tissue_lowres_image.png"
    if lowres.exists():
        return
    from PIL import Image

    scales = json.loads((spatial / "scalefactors_json.json").read_text())
    ratio = scales["tissue_lowres_scalef"] / scales["tissue_hires_scalef"]
    with Image.open(spatial / "tissue_hires_image.png") as hires:
        size = (round(hires.width * ratio), round(hires.height * ratio))
        hires.convert("RGB").resize(size, Image.Resampling.LANCZOS).save(lowres)


def analyse(adata):
    """The scanpy tutorial's workflow on the spots of all sections."""
    adata.layers["counts"] = adata.X.copy()
    sc.pp.normalize_total(adata, target_sum=1e4)
    sc.pp.log1p(adata)
    sc.pp.highly_variable_genes(
        adata, n_top_genes=min(2000, adata.n_vars), flavor="seurat"
    )
    components = min(30, adata.n_obs - 1, adata.n_vars - 1)
    sc.pp.pca(adata, n_comps=components, mask_var="highly_variable")
    sc.pp.neighbors(adata, n_neighbors=15, n_pcs=components)
    sc.tl.umap(adata)
    sc.tl.leiden(adata, resolution=0.6, flavor="igraph", n_iterations=2)


def add_obs(adata, extra_csv):
    extra = pd.read_csv(extra_csv, index_col=0, dtype=str, keep_default_na=False)
    extra = extra.loc[adata.obs_names]
    taken = [column for column in extra.columns if column in adata.obs.columns]
    if taken:
        raise SystemExit(
            "obs_extra.csv has columns the data already has: " + ", ".join(taken)
        )
    for column in extra.columns:
        adata.obs[column] = pd.Categorical(extra[column].to_numpy())


def read_h5ad_sections(outs, sections, work):
    adatas = []
    for section in sections:
        adata = sc.read_visium(
            stage_section(outs, section, work),
            count_file="filtered_feature_bc_matrix.h5",
            library_id=section,
        )
        adata.var_names_make_unique()
        adata.obs_names = [f"{section}_{name}" for name in adata.obs_names]
        adatas.append(adata)
    return ad.concat(
        adatas, label="library_id", keys=sections, uns_merge="unique", join="inner"
    )


def write_h5ad(outs, extra_csv, output):
    work = tempfile.mkdtemp()
    try:
        adata = read_h5ad_sections(outs, read_sections(outs), work)
        add_obs(adata, extra_csv)
        analyse(adata)
        adata.write_h5ad(output, compression="gzip")
    finally:
        shutil.rmtree(work, ignore_errors=True)
    return adata


def read_spatialdata_sections(outs, sections, work):
    from spatialdata import SpatialData
    from spatialdata.models import TableModel
    from spatialdata_io import visium

    images, shapes, tables = {}, {}, []
    for section in sections:
        sdata = visium(
            stage_section(outs, section, work),
            dataset_id=section,
            counts_file="filtered_feature_bc_matrix.h5",
        )
        images.update(sdata.images)
        shapes.update(sdata.shapes)
        table = sdata.tables["table"]
        ## instance_key spot_id and region_key region stay as the reader sets
        ## them: they are what ties a row to its circle.
        table.obs_names = [f"{section}_{name}" for name in table.obs_names]
        tables.append(table)
    table = ad.concat(tables, uns_merge="unique", join="inner")
    table.uns.pop(TableModel.ATTRS_KEY, None)
    return images, shapes, table, SpatialData, TableModel


def write_spatialdata(outs, extra_csv, output):
    work = tempfile.mkdtemp()
    try:
        images, shapes, table, SpatialData, TableModel = read_spatialdata_sections(
            outs, read_sections(outs), work
        )
        add_obs(table, extra_csv)
        analyse(table)
        table.obs["region"] = table.obs["region"].astype("category")
        table = TableModel.parse(
            table,
            region=list(shapes),
            region_key="region",
            instance_key="spot_id",
        )
        store = SpatialData(images=images, shapes=shapes, tables={"table": table})
        zarr_path = Path(work) / (Path(output).stem + ".zarr")
        store.write(zarr_path)
        with zipfile.ZipFile(output, "w", zipfile.ZIP_DEFLATED) as archive:
            for file in sorted(zarr_path.rglob("*")):
                archive.write(file, file.relative_to(work))
    finally:
        shutil.rmtree(work, ignore_errors=True)
    return table


def main(argv):
    kind, outs, extra_csv, output = argv[1:5]
    if kind == "h5ad":
        adata = write_h5ad(outs, extra_csv, output)
    elif kind == "spatialdata":
        adata = write_spatialdata(outs, extra_csv, output)
    else:
        raise SystemExit("kind must be h5ad or spatialdata")
    print(json.dumps({"kind": kind, "spots": adata.n_obs, "genes": adata.n_vars}))


if __name__ == "__main__":
    main(sys.argv)
