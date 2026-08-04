# User Guide — SMC Causal Assessment Site Selection

A quick walkthrough of everything the dashboard can do.

## The map

- **Basemap**: use the layers icon in the top-right corner of the map to switch between
  **Topo** (default) and **Satellite**.
- **Boundary overlays**: the same layers icon lets you toggle **Regional Boards** (off by
  default) and **SMC Sheds** (on by default) — outline layers to orient yourself, hover any
  outline for its name.
- **Zoom / home button**: the `+`/`−` buttons zoom in and out; the house button just below
  them resets the map to the default full-extent view.

## Site Explorer panel (top-left, floating over the map)

- **Search by Master ID** — type or pick a site directly by its ID; the map jumps to it and
  its history table opens below. Click the ✕ inside the box to clear the search.
- **Symbolize sites by** — choose what the map's dot colors represent: the three SCAPE
  quantiles (Q10/Q50/Q90), or any of the eight Standard/Modified causal-assessment stressor
  results (Salinization, Eutrophication, Habitat, Temperature). The legend (bottom of the map)
  and the "Distribution of selected layer" chart update to match your choice.
- **Filters** — Regional board, Land use, Channel class, and CSCI (Pass/Fail). Everything is
  selected by default; uncheck items to narrow down which sites appear on the map. These
  filters only affect the map and the distribution chart — once you click a site, its
  history table always shows its **full** sample history regardless of the filters.

## Clicking a site

- Click any dot to open its **sample history table** at the bottom of the page — every
  sample date for that site, with SCAPE values and all eight stressor results.
- **Multi-date sites** (slightly larger dots) will **explode**: their other sample dates fan
  out around the site in a ring, connected by lines, so you can click through each date
  individually. Click the same site again (or click a different site) to collapse it.
- Click **"✕ Clear selection"** next to the table title to deselect the site entirely and
  go back to browsing the map.

## Tips

- The Site Explorer panel scrolls internally if its contents don't fit once the table is
  open and the map area shrinks — that's expected, nothing's broken.
- Site colors always reflect each site's **most recent** remaining sample date under the
  current filters; use the explode interaction to see older records for that site.
