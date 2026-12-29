# Changelog

This file documents changes to the lakeSR data product: the locations, records,
columns, and values in the published files, and the intermission handoff
coefficients. Changes to the workflow that do not affect the data are not listed 
(see the commit history). Releases are tagged by date (`vYYYY-MM-DD`) rather than
semantic version, matching this repo's
[GitHub releases](https://github.com/AquaSat/AquaMatch_lakeSR/releases).

## [Unreleased]

### Added
- **NHD manifest file** (`lakeSR_NHD_manifest_2026-10-20.csv`) listing each NHD
  Best Resolution file used to make the locations, with its last-modified date
  and ETag.
- **Data completeness checks**: failed Earth Engine tasks and interrupted
  downloads previously could leave out data without an error. The exported files
  are now checked against the path-rows and locations that were sent, missing
  files are re-run, downloads are checked against their size on Drive, and the
  pipeline stops if any files are still missing or can not be read. No files were
  missing from the v2026-10-29 Earth Engine run.
- **All `pCount_*` diagnostic columns are included in the lakeSR files.** Those
  ending in `val`, `glint`, `thresh`, `zero`, `opac`, and `aero` were previously
  dropped because they did not tally correctly
  ([#57](https://github.com/AquaSat/AquaMatch_lakeSR/issues/57),
  [#58](https://github.com/AquaSat/AquaMatch_lakeSR/issues/58); see Fixed).

### Changed
- **`lakeSR_id` values differ from earlier releases.** Ids from the previous release (data v2025-02-12)
  do not refer to the same waterbodies as those in this release (v2026-10-20). Within each HUC4, ids are now
  assigned in order of NHD permanent identifier, so they are reproducible from the
  source data.
- **New locations, using NHD Best Resolution for all waterbodies**
  (`lakeSR_poi_with_flags_2026-10-20.csv`). Previously, NHDPlusV2 was used for
  CONUS. The number of waterbodies increased from 729,941 to 1,102,446. All
  `nhd_id` values are now NHD permanent identifiers, and the `nhd_source` column
  was removed because all waterbodies now use the same source.
- **Reduce redundant waterbodies across HUC4 boundaries**: Waterbodies that cross 
  HUC4 boundaries are included once (previously, 248
  appeared under two `lakeSR_id`s), assigned to the HUC4 that matches their
  reach code, otherwise the lowest HUC4.
- **Earth Engine pull extended to October 2026**: the previous release only
  included data through the end of 2024.
- **Optical data are rounded by radiometric resolution**: 3 decimals for Landsat
  4/5/7, 4 for Landsat 8, and 5 for Landsat 9. Previously, all missions were
  rounded to 3 decimals, which produced exact 0 values in Landsat 8/9 NIR data and
  broke ratio-based band math. Rounding now happens before the NIR/SWIR filter, so
  the filter is applied to published values. Thermal data remain at 2 decimals.
  See the bookdown (`04-Landsat_C2_SRST.Rmd`, `06-post_hoc_qa.Rmd`) for details
  and caveats.
- **Diagnostic columns are rounded or stored as integers**: `prop_clouds` and
  `prop_hillShadow` are rounded to 4 decimals and `mean_hillShade` to 2 decimals
  (all previously unrounded), and `pCount_*` and `flag_*` columns are integers.
- **All handoff coefficients differ from the previous release**, because they are
  calculated from the new lakeSR files and because of the handoff changes below
  and under Fixed. Coefficients are reported to six significant figures.
- **The Gardner handoffs use the dates that both missions have data in
  AquaMatch**: 1999-05-28 to 2011-11-18 for Landsat 5/7 (previously 1999-04-15 to
  2013-06-05) and 2013-02-11 to 2019-12-31 for Landsat 7/8 (previously through
  2022-04-16). The previous Landsat 7/8 dates included Landsat 8 data from years
  without Landsat 7 data.
- **HUC2-sorted `.csv` files are no longer published to Drive.** They are archived
  in the EDI data release and are only needed during an admin_update run.

### Removed
- v2026-01-28 files are no longer on Drive, and their Drive id files were removed.
  They are archived on the ROSSyndicate SharePoint site.

### Fixed
- **Landsat 8/9 aerosol mask was inverted**
  ([#66](https://github.com/AquaSat/AquaMatch_lakeSR/issues/66),
  [siteSR #47](https://github.com/AquaSat/AquaMatch_siteSR/issues/47)):
  medium/high-aerosol pixels were *kept* and climatology/low-aerosol pixels were
  masked. Medium/high-aerosol pixels are now masked as documented. **All Landsat
  8/9 summaries in previous releases are affected**; Landsat 4, 5, and 7 are not.
- **Distance to shore and shoreline flags were wrong in Alaska and Hawaii**: the
  wrong UTM zone was used, so `poi_dist_m` was overestimated 10-30x in Alaska and
  ~3x in Hawaii. As a result, `flag_optical_shoreline` flagged 0% of Alaska and
  44% of Hawaii waterbodies in the previous release (data v2025-02-12) locations, versus 92% and 93% now.
  The same error affected the check that a location's buffer is contained in a
  path-row.
- **Point of inaccessibility locations did not account for islands** or for
  waterbodies with more than one polygon part. Island shorelines are now counted
  as shore, and the polygon part with the greatest distance to shore is used.
- **Terrain shadows were missed at low sun angles**: the hill shadow neighborhood
  was shorter (~900 m) than the shadows cast by tall terrain, and is now ~3 km.
  `prop_hillShadow` and the pixels that are summarized change mostly at low sun in
  high-relief areas.
- **`prop_hillShadow` was inverted**: it reported the proportion of the buffer that
  was *illuminated*, not shaded as documented. Values in previous releases equal 1
  minus the documented value.
- **`pCount_*` diagnostic tallies did not count correctly**
  ([#57](https://github.com/AquaSat/AquaMatch_lakeSR/issues/57),
  [#58](https://github.com/AquaSat/AquaMatch_lakeSR/issues/58)):
  `pCount_unreal_val`, `pCount_sun_glint`, and the DSWE1a `*_thresh` and `*_glint`
  tallies were always 0 because they were tallied after the pixels they count had
  been masked, and `pCount_high_aero` was inverted in the same way as the aerosol
  mask. The tallies are now restricted to the DSWE water area for each variant
  after the hill shadow and cloud masks (and the opacity/aerosol mask, for the
  tallies of later masks).
- **Scene-level metadata was not filtered for image quality**: scenes with image
  quality < 8 are now dropped from the metadata files (~3% of Landsat 4/5/7 scenes
  and < 0.1% of Landsat 8/9 scenes). Site data were already filtered.
- **Roy handoffs could use the wrong mission's data** in filters and in the check
  for missing surface temperature, because the matched records shared column names.
  Coefficients are now also fit in the direction they are applied, so they do not
  need to be inverted.
- **Gardner handoff date and temperature filters were not applied**: quantiles used
  every date in each mission's file rather than the dates of overlap, and surface
  temperature quantiles were not filtered for scene-level cloud cover or the
  temperature flags.

## [v2026-01-28] - 2026-01-28
"Finalized lakeSR codebase for publication." Minor changes not reflected in
the previous release: supervisor/USGS readthrough edits across bookdown
chapters 1-8, a reference update (closes #60), and small bookdown rendering
consistency fixes.

## [v2026-01-16] - 2026-01-16
"Updated lakeSR codebase for initial USGS release."

## [v2025-03-20] - 2025-03-20
"Pre-USGS review release." Version release for USGS review, March 2025.

[Unreleased]: https://github.com/AquaSat/AquaMatch_lakeSR/compare/v2026-01-28...HEAD
[v2026-01-28]: https://github.com/AquaSat/AquaMatch_lakeSR/releases/tag/v2026-01-28
[v2026-01-16]: https://github.com/AquaSat/AquaMatch_lakeSR/releases/tag/v2026-01-16
[v2025-03-20]: https://github.com/AquaSat/AquaMatch_lakeSR/releases/tag/v2025-03-20
