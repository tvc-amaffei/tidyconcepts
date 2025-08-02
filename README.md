# tidyconcepts

`tidyconcepts` is an R package for creating, manipulating, visualizing, and exporting concept maps, with seamless integration between **CmapTools** `.cxl` files and **DiagrammeR** graphs.
It helps support workflows where your concept maps evolve through both visual tools and programmatic editing.

------------------------------------------------------------------------

## 🚀 Why "tidyconcepts"?

-   **Round-trip compatibility** between CmapTools and R via `.cxl` format.
-   **DiagrammeR-native model**, leveraging powerful graph visualization and manipulation tools in R.
-   **Tidy data workflows**, converting concept relationships into tables for analysis and iteration.

------------------------------------------------------------------------

## 📦 Installation

``` r
# Install from GitHub if released there; else install locally
devtools::install_github("tvc-amaffei/tidyconcepts")
```

## API

| **Function** | **Description** |
|------------------------------------|------------------------------------|
| create_conceptmap() | Create a fresh DiagrammeR::graph object for concept maps |
| add_concept() | Add nodes representing semantic labels |
| add_proposition() | Add a full triple with two connections |
| import_cxl() / export_cxl() | Read/write CmapTools .cxl files to/from DiagrammeR graphs |
| as_concept_tibble() / from_concept_tibble() | Convert between tidy concept triple tables and graphs |
| validate_map() | Check that your graph is structurally sound |
| render_map() | Visualize the map using DiagrammeR layouts |

## CXL Format

Here is a link to the cxl format documentation: [CXL Format](https://cmap.ihmc.us/xml/cxl.html)

Here is a link to the CXL schema: [CXL Schema](https://cmap.ihmc.us/docs/cxl_schema.html)
