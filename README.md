# tbmmR

Access the **TBMM Parliamentary Proceedings Corpus (1950–2023)** from R:
2.4M speaker turns of Turkish Grand National Assembly proceedings with
speaker-turn segmentation, MP–party linkage (84.2% of eligible turns,
validated), gender annotation, and a 233K-speech analytical core.

Data: Demirtaş (2026), Zenodo,
[10.5281/zenodo.21529855](https://doi.org/10.5281/zenodo.21529855).
**tbmmR 0.1.0 is pinned to corpus v1.1**, so results stay reproducible
across sessions; see *Versions and reproducibility* below.

## Install

```r
# install.packages("remotes")
remotes::install_github("erdem-demirtas/tbmmR")
```

## Quick start

```r
library(tbmmR)
library(dplyr)

core <- tbmm_core()          # downloads + verifies + caches core_min (~230 MB)
core <- tbmm_clean(core)     # drop flagged rows, keep TBMM/MILLET chambers

core |>
  count(decade, wiki_parti, wt = word_count) |>
  arrange(decade, desc(n))
```

Large files without loading them into memory (Arrow, dplyr-compatible):

```r
linked <- tbmm_load("linked")            # ~1.1 GB, lazy Arrow Dataset
linked |>
  filter(speaker_role_raw == "mp", !is.na(wiki_parti)) |>
  count(tbmm_donemi, wiki_parti) |>
  collect()
```

Documentation as tibbles:

```r
tbmm_layers()     # every linkage rule, confidence, core inclusion
tbmm_parties()    # party crosswalk with TR/EN labels
tbmm_issues()     # row-level issue flags (join key: speech_id)
tbmm_summary()    # machine-readable headline numbers
```

## Versions and reproducibility

The package is pinned to one corpus version. To check for a newer release
and use it explicitly:

```r
tbmm_latest_record()                 # returns the newest record id
core <- tbmm_core(record = "21529855")
options(tbmmR.record = "21529855")   # or set it for the whole session
```

Report the record id you used in replication materials. Each version is
cached in its own subdirectory, so switching between versions never
overwrites data.

## Things the package enforces so you don't have to remember them

- Downloads go to a temporary file, are verified against the release
  SHA-256 manifest, and are moved into the cache only if the checksum
  matches — an interrupted transfer cannot leave a corrupt file behind.
- `tbmm_core()` attaches row-level issue flags; `tbmm_clean()` drops
  boundary-flagged speeches and non-elected chambers **explicitly and
  loudly** (a message reports how many rows were removed).
- The analytical core has a built-in 50-word minimum: it is designed for
  substantive text analysis, not for counting interventions.

## Citation

Cite the corpus version DOI you used, and for the 1950–2018 text layer
also cite Yazar et al. (2025), Turkronicles (10.5281/zenodo.15766757).

## Acknowledgements

Package scaffolding and the corpus linkage pipeline were developed with
AI assistance (Anthropic Claude); all design decisions, validation, and
released data are the author's responsibility.
