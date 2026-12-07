# Release checklist

- [ ] Confirm the repository title and complete author list.
- [ ] Add ORCID identifiers to `CITATION.cff`.
- [ ] Confirm chlorophyll-*a*, dissolved oxygen, and abundance units in the data dictionary.
- [ ] Confirm authority to license all data under CC BY 4.0.
- [ ] Document or script creation of both files in `data/processed/`.
- [ ] Justify the 20,000 abundance exclusion threshold or replace it with a sensitivity analysis.
- [ ] Validate model assumptions and the epilimnion-depth definition.
- [ ] Run `source("run_all.R")` in a clean R session.
- [ ] Review every regenerated table and figure against the manuscript.
- [ ] Record package versions with `sessionInfo()` or initialize `renv`.
- [ ] Create GitHub release `v1.0.0`.
- [ ] Verify the Zenodo archive and add the DOI to the README and manuscript.

