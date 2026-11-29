# Third-party notices for retained ggplot2-derived portions

The complete upstream MIT copyright, permission and warranty notice is preserved
verbatim in `LICENSES/ggplot2-MIT.txt` (installed package path).

Source: ggplot2 commit `1edc33aac743b27da2f1abc6fa112cc8d889fc18`
(2020-12-14), https://github.com/tidyverse/ggplot2/tree/1edc33aac743b27da2f1abc6fa112cc8d889fc18.
Copyright (c) 2020 ggplot2 authors. See that commit's LICENSE.md.

The completed Flexplot provenance investigation established matching MIT-covered
portions in the following retained code:

- R/geom_jitterd.R: geom_jitterd, position_jitterd/PositionJitterd,
  position_jitterdodged/PositionJitterdodged, with_seed_null, collide_setup,
  and matching portions of collide and the orientation helpers.
- R/marginal_plot.R: create_layout_flex, scales_transform_df_flex and empty_flex.

The mapping concerns upstream portions, after documented local name/namespace
normalization where applicable. It does not assert that density-specific local
additions were copied from ggplot2, nor extend a license to another contributor's
local changes. The notice preserves an existing grant; it creates no new grant.

The older has_flipped_aes heuristic tail, differing historical expressions in
collide, and new_data_frame_flex have not been established to fall within that
MIT grant. Do not interpret this notice as licensing those residual portions
under MIT or as clearing all incorporated code. Other original source comments,
Stack Overflow links, contributor history and dataset attribution are retained.

Current permission dispositions and historical provenance are recorded in
`dev/jamovi/LICENSING-CLEARANCE.md` and the Stage 12D section of
`dev/jamovi/RELEASE-READINESS-AUDIT.md` in the source repository. Package-wide
license harmonization remains a proposal pending the remaining permission basis.
