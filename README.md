# Eugeni Vidal-Tortosa

Personal academic website built with Quarto and hosted with GitHub Pages.

The website includes:

- Research
- Publications
- Curriculum Vitae
- Presentations
- Interactive resources



## Updating publications

The common source of publication information is `data/publications.bib`, with
optional links in `data/publications.yml`. Keep existing BibTeX keys unchanged:
they are used in permanent publication page URLs and in the English overview
anchors.

After editing these files, regenerate the individual Quarto sources:

```bash
python3 scripts/generate-publications.py
python3 scripts/generate-publications.py --check
```

The generator requires Python 3, PyYAML (`python3 -m pip install PyYAML`) and
Quarto (or standalone Pandoc). Commit the generated `publications/*.qmd` files
along with the bibliography changes. Do not edit the generated pages directly.
The English and Catalan lists link to the same publication page (in the
publication's original language); existing English abstract anchors remain valid.

Use `./preview-site.sh` (or `quarto render` followed by
`cd ca && quarto render`) to update both language versions. This repository
publishes rendered HTML from its root, so **commit the rendered HTML, sitemap
and search index after rendering**, not just the Quarto sources.

The publication pages include Highwire citation metadata and Schema.org JSON-LD.
These improve machine readability but do not guarantee inclusion in Google
Scholar; no full-text PDF is advertised unless an explicit PDF resource is provided.
