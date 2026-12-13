# phecodemap 0.2.0

## New features

* Added the `run_app()` Shiny application to visualize the Phecode hierarchy
  with ICD-9 and ICD-10-cm codes, shown both as a sunburst plot and a
  collapsible tree.
* Added "Group nodes" (`G:`) representing ICD groups that contain child codes
  and can be expanded.
* Added asterisk annotations (`*` / `**`) in the sunburst and tree to mark ICD
  codes that map only to a leaf Phecode, or to both the leaf and its parent
  Phecode.
* Added a Rollup column to the input table and filtered the table by Rollup;
  the app now opens on a defined page.
* Added an Introduction/landing page and an About page with usage notes.
* Added a "View in CIPHER" button in the legend box title to link back to
  CIPHER.
* Linked the tree and sunburst: clicking a level-4 node expands the tree and
  updates the sunburst.

## Improvements

* Renamed the displayed name from "PheCode" to "Phecode".
* Highlight the selected ICD in both the sunburst and the tree.
* Improved the tree layout, height handling and the legend box height.
* Optimized the `buildPath()` function.
* Refactored the legend from table markup to a plain `ul`/`li` list.
* Switched from "Help" to "Tutorial" and removed the header icons.
* Use `data.table::fread` instead of `readr` for reading input files, and use
  the input id (not the root id) for the "View in CIPHER" link.
* Included external CSS and right-aligned the CIPHER button.

## Bug fixes

* Fixed the tree for Phecode 305.
* Fixed selection bugs for the ICD codes `T52.92XD` and `996.3`.
* Fixed the rendering of long descriptions.
* Fixed the "remove button to VA" case.

# phecodemap 0.0.0.9000

* Added a `NEWS.md` file to track changes to the package.
