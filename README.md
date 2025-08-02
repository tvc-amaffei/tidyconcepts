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

## 🔧 Key Functions

| **Function** | **Description** |
|----|----|
| `add_concept()` | Add a concept node to the graph |
| `add_connection()` | Add a connection between two nodes by CXL ID |
| `add_connection_by_label()` | Add a connection between nodes using their labels |
| `add_linkphrase()` | Add a linking phrase node |
| `add_proposition()` | Add a proposition (triple) to the graph |
| `add_propositions_from_triples()` | Add multiple propositions from a tibble of triples |
| `apply_cxl_styles()` | Apply appearance and styling attributes from CXL |
| `create_conceptmap()` | Initialize a new concept map graph |
| `export_cxl()` | Export a DiagrammeR graph to a `.cxl` file |
| `generate_cxl_id()` | Generate a unique CXL ID |
| `get_cxl_id_by_d_id()` | Retrieve the CXL ID given a DiagrammeR ID |
| `get_cxl_id_by_label()` | Retrieve the CXL ID using the node label |
| `get_d_id_by_cxl_id()` | Retrieve the DiagrammeR ID from a CXL ID |
| `get_or_add_node_by_cxl_id()` | Retrieve or create a node in the graph by CXL ID |
| `import_cxl()` | Import a `.cxl` file as a DiagrammeR graph |

## 🗂 CXL Format

-   [CXL Format Documentation](https://cmap.ihmc.us/xml/cxl.html)
-   [CXL Schema](https://cmap.ihmc.us/xml/cmap.xsd)
-   [SimplePlant Example CXL file](https://cmap.ihmc.us/xml/PlantsSimple.cxl)
-   [SimplePlant Example Rendering](https://cmap.ihmc.us/xml/img/PlantsSimple.jpg)
