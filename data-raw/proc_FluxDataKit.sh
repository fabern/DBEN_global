#!/usr/bin/env bash
# Download the daily rsofun product and site metadata from FluxDataKit v3.4.2.
# Run from the project root. DOI: 10.5281/zenodo.14808331.
set -euo pipefail

out_dir=${OUT_DIR:-data/validation/FluxDataKit}
mkdir -p "$out_dir"
tmp=$(mktemp -d "$out_dir/.fdk-XXXXXX")
trap 'rm -rf "$tmp"' EXIT

files=(fdk_site_info.csv fdk_site_fullyearsequence.csv rsofun_driver_data_v3.4.2.rds)
for file in "${files[@]}"; do
  curl -fsSL --retry 3 -o "$tmp/$file" "https://zenodo.org/records/14808331/files/$file?download=1"
done
for file in "${files[@]}"; do
  mv "$tmp/$file" "$out_dir/$file"
done
echo "Wrote FluxDataKit v3.4.2 to $out_dir"
