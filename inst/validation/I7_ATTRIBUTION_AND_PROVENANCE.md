# Scientific attribution and data provenance

Scientific framework: *Treatment, Exposure, and Spatial Counterfactuals in
Regional Policy Evaluation: A Framework for Impact Analysis with Spatial
Spillovers*, *Journal of Regional Science*, DOI `10.1111/jors.70105`.
The article's replication repository is
`https://github.com/a-chagas/treatment-exposure-spatial-counterfactuals`.
It is a **read-only empirical reference**, not a dependency to be executed,
modified, copied wholesale, or linked as the `spdid` development repository.

For the static London ULEZ illustration, the processed outcome panel,
station-to-boundary assignment, 2019/2021/2023 policy polygons,
`static_W_matrices.rds` and canonical JRS outputs are **external**. The package
contains only a list of expected inputs and validation/workflow scripts.
`SPDID_ULEZ_DATA_DIR` is an explicit opt-in path. No ULEZ datasets are
shipped with the source archive.

The I6.05 static audit compared 23 numerical conditions and underlying
plotting data against the original outputs on a fixed normalized 3-km
network, station and month fixed effects, and clustered station inference.
It did not replicate 24/24 outputs, pixel-identical figures, or models in the
future 0.5.0 roadmap. The accepted 0.1.0.9012 audit is frozen.

Reproduction records should state (a) exact package version and archive
SHA-256, (b) R, fixest, sf, GDAL/PROJ versions if used, (c) precise data file
hashes and JRS replication commit when available, (d) selected mapping and
statistical specification, (e) tolerances and skipped optional checks. A
missing commit identifier must be recorded as **unverified**, not invented.

The published scientific result does not grant unrestricted use of its
underlying datasets. Respect data provider terms and third-party copyrights.
The package code uses GPL-3 as expressly selected by its author; this does not supersede the separate licenses and rights of third-party data or publications.
