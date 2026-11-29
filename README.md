# gom-river-plumes-viewer

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24664335.svg)](https://doi.org/10.5281/zenodo.24664335)

Shiny application to explore **daily river plumes** in the Gulf of Maine,
2002–2023, delineated from modelled surface salinity, together with river
discharge, basin precipitation and three independent validation sections.

**Live app:** https://ifbenavidesm.shinyapps.io/gom-plumes-viewer/

Companion application: **LobsterFreq**, which links these plumes to American
lobster settlement, https://doi.org/10.5281/zenodo.24661710

---

## What it does

A plume is defined by the **salinity deficit** relative to the local marine
background. That separates river freshwater from coastal resuspension, which
raises turbidity without lowering salinity.

Daily surface salinity comes from the FVCOM hindcast of the Northeast Coastal
Ocean Forecast System. Plumes are segmented with an adaptation of the PLUMES
algorithm (Tavora et al., 2023): the marine background and its noise are
estimated per day and per zone from open water 5–20 km offshore, a seed is
accepted at a river mouth when the deficit there clearly exceeds that noise, and
the plume grows over connected nodes that are also clearly fresher. The
**proximal** core is the fresher part of each plume; the **distal** extent is the
whole plume.

Study domain: lon −71.5 to −66.5, lat 41.3 to 45.2, that is the western and
northern Gulf of Maine, from Cape Cod to eastern Maine. The Bay of Fundy and the
Nova Scotia shelf are outside it.

## Validation sections

1. **Model salinity vs NERACOOS buoys.** Daily mean surface salinity at six
   buoys (A01, B01, E01, F01, I01, M01), each paired with the nearest FVCOM node
   within 5 km. Correlation, bias and RMSE per mesh period.
2. **Plume area vs river discharge and basin precipitation.** Daily series and
   Spearman ρ with the seasonal cycle removed, optionally also the year-to-year
   trend, computed separately for each mesh.
3. **Model salinity vs OLCI turbidity, no thresholds.** No TSM plume is
   segmented. Model salinity and Sentinel-3 OLCI total suspended matter are
   compared on the same grid within 40 km of the coast, always between pixels in
   the same 1-km distance band, because coastal water is turbid even without a
   plume.

## Running it locally

Requires R (≥ 4.1) and the packages below.

```r
install.packages(c("shiny", "bslib", "leaflet", "terra", "ncdf4", "sf", "htmlwidgets"))

shiny::runApp("path/to/gom-river-plumes-viewer")
```

Straight from GitHub, without cloning:

```r
shiny::runGitHub("gom-river-plumes-viewer", "FelipeBenavidesMz")
```

The app resolves its own folder and runs from the bundled `data/` directory, so
there is nothing to configure. Launch it with `runApp()` or the RStudio
**Run App** button, not by running `app.R` line by line in the console.

## Files

| File | Contents |
|---|---|
| `app.R` | UI and server. Control panel at the top for logo size, precipitation unit and path markers |
| `data/plumes_light.nc` | Daily `plume_class` grid, 0.005°, 2002–2023 (−1 no data, 0 no plume, 1 distal, 2 proximal) |
| `data/common_domain_summary.csv` | Daily distal and proximal area over the common domain |
| `data/domain_discharge_daily.csv` | Daily river discharge index, USGS core gauges |
| `data/total_precipitation.csv` | Areal mean basin rainfall, GHCNd, fixed station network |
| `data/shp/` | River mouths and river network |
| `data/validation_buoys/` | Buoy validation tables |
| `data/validation_tsm/` | OLCI validation tables |
| `data/logo/` | Institutional logos |

The NetCDF in `data/` is a trimmed, compressed version of the full product, built
for publication. The full daily product is archived separately.

## Interpretation caveats

- **Two model products in one series.** GOM3 coarse mesh up to 2016, NECOFS fine
  mesh from 2017. Absolute plume areas are **not comparable** across that
  boundary: the fine mesh accepts plume seeds about four times more often, and
  averaging the fine salinity onto the coarse nodes does not remove the
  difference. Compare within each period.
- **Penobscot Bay.** At buoy F01 the model is saltier than the buoy in both
  periods, so it underestimates freshwater from the Penobscot. Plumes there
  should be read with caution.
- **No ground truth for the plume boundary.** Salinity is validated at six buoys;
  the plume itself only indirectly, through discharge (its dynamics) and OLCI
  turbidity (its location). Neither validates the exact edge.
- **Resolution.** The 0.005° grid does not resolve channels narrower than a cell.
- **Snow undercatch.** Gauges undercatch solid precipitation, so winter rainfall
  values are biased low.

## Data sources

- FVCOM hindcast, Northeast Coastal Ocean Forecast System (SMAST, UMass Dartmouth)
- NERACOOS buoy salinity (ERDDAP)
- USGS National Water Information System, daily streamflow
- NOAA GHCN-Daily precipitation
- Copernicus Sentinel-3 OLCI level 2, total suspended matter

## Citation

If you use this software, please cite the archived version:

> Benavides-Martínez, I. F., Mills, K., & Portilla-Cabrera, C. V. (2026).
> *GoM River Plumes Viewer: daily river plumes of the Gulf of Maine from
> modelled salinity* [Computer software]. Zenodo.
> https://doi.org/10.5281/zenodo.24664335

The DOI above is the **concept DOI**: it always resolves to the latest version.
To cite a specific release, use its own version DOI, listed on the Zenodo
record. Version 1.0.1 is `10.5281/zenodo.24664336`.

`CITATION.cff` carries the same information in machine-readable form; GitHub
reads it for the *Cite this repository* button.

## License

MIT. See `LICENSE`.

## Acknowledgements

Developed with the Gulf of Maine Research Institute (GMRI) and Northeastern
University.
