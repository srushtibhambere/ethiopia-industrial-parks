#!/usr/bin/env bash
# =============================================================================
# setup_repo.sh — one-time set-up of the ethiopia-industrial-parks repo
# -----------------------------------------------------------------------------
# Run from the root of your cloned repo, in the VS Code terminal on Onyxia:
#     bash setup_repo.sh
#
# It is safe to re-run: existing files are never overwritten.
#
# What it does
#   1. Creates the folder structure.
#   2. Writes .gitignore so DHS microdata can never be committed.
#   3. Installs a pre-commit hook that refuses commits containing data files.
#   4. Writes README.md, config/parks.csv and an .Renviron template.
#   5. Makes the first commit and pushes to GitHub.
# =============================================================================
set -euo pipefail

REPO_URL="https://github.com/srushtibhambere/ethiopia-industrial-parks.git"

# --- 0. Checks ----------------------------------------------------------------
if [ ! -d .git ]; then
  echo "ERROR: run this from the root of the cloned repo (no .git folder here)."
  exit 1
fi
echo ">> Setting up repo in: $(pwd)"

# Write a file only if it does not exist yet (never clobber your edits).
write_if_absent () {
  local path="$1"
  if [ -e "$path" ]; then
    echo "   skip  $path (already exists)"
    cat > /dev/null          # swallow the heredoc
  else
    cat > "$path"
    echo "   wrote $path"
  fi
}

# --- 1. Folder structure ------------------------------------------------------
# data/   -> raw + intermediate DHS files. NEVER on GitHub (DHS terms).
# output/ -> aggregate tables and figures. Safe to push.
mkdir -p R config data/raw/dhs data/interim output/tables output/figures logs .githooks
touch data/.gitkeep output/tables/.gitkeep output/figures/.gitkeep logs/.gitkeep
echo ">> Folders created"

# --- 2. .gitignore ------------------------------------------------------------
write_if_absent .gitignore <<'EOF'
# ---- DHS microdata: must never be committed (DHS terms of use) ----
data/**
!data/.gitkeep
*.dta
*.DTA
*.sav
*.SAV
*.sas7bdat
*.dat
*.DAT
*.zip
*.ZIP
*.rds
*.RDS
*.shp
*.shx
*.dbf
*.prj
*.cpg

# ---- Credentials ----
.Renviron
.env
rdhs.json
*.Rproj.user

# ---- R / VS Code clutter ----
.Rhistory
.RData
.Rproj.user/
renv/library/
renv/staging/
.vscode/
logs/*.log
EOF

# --- 3. Pre-commit hook (second safety net behind .gitignore) -----------------
write_if_absent .githooks/pre-commit <<'EOF'
#!/usr/bin/env bash
# Blocks any commit that stages DHS-like data files or credentials.
blocked=$(git diff --cached --name-only | grep -Ei \
  '(^data/|\.(dta|sav|sas7bdat|dat|zip|rds|shp|shx|dbf)$|\.Renviron$|rdhs\.json$)' \
  | grep -v '^data/\.gitkeep$' || true)
if [ -n "$blocked" ]; then
  echo "COMMIT BLOCKED: these files look like DHS data or credentials:"
  echo "$blocked"
  echo "Unstage them with: git restore --staged <file>"
  exit 1
fi
EOF
chmod +x .githooks/pre-commit
git config core.hooksPath .githooks
echo ">> Pre-commit hook active"

# --- 4. Project files ---------------------------------------------------------
write_if_absent README.md <<'EOF'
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
EOF

write_if_absent .Renviron.example <<'EOF'
# Copy to .Renviron (git-ignored) OR set these as Onyxia secrets.
DHS_EMAIL=your.email@institution.edu
DHS_PASSWORD=your-dhs-password
DHS_PROJECT=Industrial parks, female employment and fertility in Ethiopia
EOF

write_if_absent config/parks.csv <<'EOF'
park_id,park_name,type,year_open,lat,lon,precision,source
1,Eastern Industrial Park,Private,2008,8.772838,38.916237,A,RCT paper coordinates
2,Bole Lemi I,Public,2014,8.971450,38.856808,B,latlong.net
3,Velocity Park,Private,2015,13.495794,39.410267,C,Mekelle point from RCT paper used as stand-in (Velocity is in Mekelle)
4,Hawassa Industrial Park,Public,2016,7.067191,38.492913,A,RCT paper coordinates
5,Huajian Industrial Park,Private,2016,8.961600,38.727500,C,Nifas Silk-Lafto sub-city centre (park is at Lebu)
6,Kombolcha Industrial Park,Public,2017,11.109916,39.716948,A,RCT paper coordinates
7,Mekelle Industrial Park,Public,2018,13.495794,39.410267,A,RCT paper coordinates
8,Adama Industrial Park,Public,2018,8.512299,39.303210,A,OSM way 1090798705 (map.et)
9,Jimma Industrial Park,Public,2018,7.667000,36.833000,C,Jimma town centre (Wikipedia)
10,Debre Birhan Industrial Park,Public,2019,9.628186,39.500080,A,OSM way 1249712685 (map.et)
11,Dire Dawa Industrial Park,Public,2019,9.601458,41.881819,P,RCT paper coordinates (17 km E of IPDC park site 9.621202/41.727443)
12,Bahir Dar Industrial Park,Public,2020,11.593640,37.390770,C,Bahir Dar town centre
13,CCCC Arerti Industrial Park,Private,2020,8.930000,39.420000,C,Arerti town (GeoNames)
14,CCECC Dire Dawa Industrial Park,Private,2021+,9.624505,41.806613,A,OSM way 931428405 (map.et)
15,Bole Lemi II Industrial Park,Public,2021+,8.971450,38.856808,C,Bole Lemi I point (adjacent)
16,Semera Industrial Park,Public,2021+,11.792220,41.008610,C,Semera town centre (Wikipedia)
EOF

# --- 5. Git identity, first commit, push --------------------------------------
# Onyxia injects GIT_USER_NAME / GIT_USER_MAIL if you filled the Git tab
# in your account settings; otherwise set them here.
git config user.name  >/dev/null || git config user.name  "${GIT_USER_NAME:-srushtibhambere}"
git config user.email >/dev/null || git config user.email "${GIT_USER_MAIL:-you@example.com}"

git remote get-url origin >/dev/null 2>&1 || git remote add origin "$REPO_URL"
BRANCH=$(git symbolic-ref --short HEAD 2>/dev/null || echo main)

git add .
if git diff --cached --quiet; then
  echo ">> Nothing new to commit"
else
  git commit -m "Set up project structure, data safeguards and park list"
fi
git push -u origin "$BRANCH"

echo
echo ">> Done. Check https://github.com/srushtibhambere/ethiopia-industrial-parks"
echo ">> You can now delete setup_repo.sh (or keep it; it is harmless)."