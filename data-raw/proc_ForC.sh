#!/bin/bash
# Gets the Global Forest Carbon database ForC, version 4.0 (Zenodo, https://doi.org/10.5281/zenodo.13647060, the
# GitHub repository forc-db/ForC at tag v4.0 of 2024-09-03; license CC-BY-4.0, see its DATA_USE.md: cite the
# publications in the field required.citations of the records used, Anderson-Teixeira et al. 2016, Glob. Change
# Biol. 22, 1690-1709, https://doi.org/10.1111/gcb.13226, and 2018, Ecology 99, 1507,
# https://doi.org/10.1002/ecy.2229, and the version used), as observed stocks and fluxes of mature forests for the
# transect test (analysis/02a_testrun_transect.R).
# Files in ${OUT_DIR}, from the archive of the record (its md5 checked):
#   ForC_simplified.csv           one record per measurement: site, coordinates, stand age, dominant vegetation,
#                                 management and disturbance flags, variable, value (Mg C ha-1, Mg C ha-1 yr-1);
#                                 duplicates removed and units harmonised by ForC
#   ForC_simplified_metadata.csv  its columns; README_ForC_simplified.md: how ForC builds it
#   ForC_sites.csv, ForC_variables.csv, ForC_history.csv, ForC_histtype.csv  tables of the full database
#   license.txt, DATA_USE.md, VERSION (record, DOI, archive md5)
#
# Usage:  cd ~/GitHub/geco-bern/DBEN_global; bash data-raw/proc_ForC.sh   # 265 MB download, ~1 min
# Env:    OUT_DIR

set -euo pipefail

record=13647060
md5=3742441a8f2f7a6cbc6246a0e65f886d
url=https://zenodo.org/api/records/${record}/files/forc-db/ForC-v4.0.zip/content
out_dir=${OUT_DIR:-data/validation/ForC}

mkdir -p "$out_dir"
tmp=$(mktemp -d -p "$out_dir"); trap 'rm -rf "$tmp"' EXIT
curl -fsSL --retry 3 -o "$tmp/ForC-v4.0.zip" "$url"
echo "$md5  $tmp/ForC-v4.0.zip" | md5sum -c --quiet || { echo "md5 of the archive differs from the record's" >&2; exit 1; }

# the archive holds one top folder (forc-db-ForC-<commit>/): extract only the files needed, without their paths
top=$(set +o pipefail; unzip -Z1 "$tmp/ForC-v4.0.zip" | head -1 | cut -d/ -f1)   # head closes the pipe early
mkdir "$tmp/x"
for f in ForC_simplified/ForC_simplified.csv ForC_simplified/ForC_simplified_metadata.csv ForC_simplified/README.md \
         data/ForC_sites.csv data/ForC_variables.csv data/ForC_history.csv data/ForC_histtype.csv \
         license.txt "DATA USE.md"; do
  unzip -q -j "$tmp/ForC-v4.0.zip" "$top/$f" -d "$tmp/x"
done
mv "$tmp/x/README.md" "$tmp/x/README_ForC_simplified.md"
mv "$tmp/x/DATA USE.md" "$tmp/x/DATA_USE.md"
printf 'ForC v4.0, Zenodo record %s, https://doi.org/10.5281/zenodo.%s\narchive %s (md5 %s)\n' \
  "$record" "$record" "$top" "$md5" > "$tmp/x/VERSION"
head -c 300 "$tmp/x/ForC_simplified.csv" | grep -q "measurement.ID" || { echo "unexpected content of ForC_simplified.csv" >&2; exit 1; }

rm -f "$out_dir"/COMMIT   # of an earlier version of this script (GitHub download)
mv "$tmp"/x/* "$out_dir"/
ls -l "$out_dir"
