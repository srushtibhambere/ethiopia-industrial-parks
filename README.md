# Industrial parks and fertility in Ethiopia

Macro complement to the factory-jobs RCT (Kotsadam, Pieters, Rossi, Villanger,
Zipfel & Getahun, CEPR DP 22030). Step 1: five-year TFR by DHS wave for women
living 0–50, 50–100, 100–150, 150–200 and 200+ km from the nearest industrial park.

## Structure
| Folder | Contents | On GitHub? |
|---|---|---|
| `R/` | Numbered pipeline scripts, run in order | yes |
| `config/` | `parks.csv` (park list, years, coordinates, sources) | yes |
| `data/raw/dhs/` | DHS IR + GE files, downloaded by the pipeline | **never** |
| `data/interim/` | Intermediate cleaned files | **never** |
| `output/` | Aggregate tables and figures | yes |

## Data
DHS microdata is downloaded with `rdhs` using the credentials in `.Renviron`
(see `.Renviron.example`). DHS terms forbid redistribution, so `data/` is
git-ignored and a pre-commit hook blocks data files.

## Park coordinates
`config/parks.csv`. Five sites (Mekelle, Kombolcha, Dire Dawa, Hawassa, Eastern)
use the RCT paper's coordinates; the rest come from OpenStreetMap or town
centres (see the `precision` and `source` columns).
