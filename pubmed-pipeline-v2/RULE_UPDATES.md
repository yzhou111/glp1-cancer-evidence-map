# Team rule update: December 1, 2026

Rule version: `text-only-min5-us-states-v3`.

## What changed

1. **No MeSH matching.** The API query already uses `[tiab]` without MeSH clauses. Cancer-site matching now uses title and abstract only. `mesh_terms` is retained for reference and has no effect on filtering, term counts, or site labels. PubMed's [tiab] also covers author keywords, but keywords do not count toward the local five-occurrence rule.
2. **At least five occurrences.** Count the following word prefixes, ignoring case: `cancer`, `malignan`, `neoplas`, `carcinoma`, `tumor`, `tumour`, `sarcoma`. Keep a paper when the title count plus abstract count is at least five. Repeated words count separately; five different terms are not required. Title=2 and abstract=3 passes. This is NOT the alternative rule requiring five in either field alone. Structured abstract text sections are counted without their headings. Missing abstracts contribute zero. MeSH, affiliations, keywords, and full text do not count.
3. **US country fallback.** Only fill missing country values. Retain existing country assignments. Recognize explicit US abbreviations, full US state names, and uppercase postal abbreviations in address-like positions. Ambiguous codes IN, OR, ME, HI, OK, and ID require a ZIP code. Georgia requires an extra US address clue because it also names a country. State-based fills are inferences, and the matching evidence is saved.
4. **Title filter.** Trim whitespace, convert empty titles to NA, and apply `filter(!is.na(title))` before the final article export.

Word-start matching mirrors the query prefixes: `carcinoma` counts, but `adenocarcinoma` does not start with that prefix. Do not silently expand the counted vocabulary; agree on a change and update the rule version if additional terms are wanted. Hyphen-separated matches such as anti-cancer count the cancer token, while anticancer does not. The occurrence cutoff is a team relevance heuristic, not a validated eligibility classifier.

## Order and audit

Parse and deduplicate all retrieved PMIDs first. Check the retrieved count before applying filters. Remove missing titles, then remove records below the frequency cutoff. These two exclusion counts are mutually exclusive; retrieved = missing-title exclusions + low-frequency exclusions + retained.

`filter_audit.csv` also contains both independent rule flags so overlapping failures can be examined. Keep all fetched records in the cache and `articles_before_filters.csv`. Do not delete excluded records from the archive.

Existing manual include/exclude decisions are never overwritten. An old include decision does not bypass the revised automatic filters; affected PMIDs are listed in `previously_included_now_filtered.csv` for discussion.

## New columns

- `cancer_mentions_title`, `cancer_mentions_abstract`, `cancer_mentions_total`: occurrence counts.
- `cancer_term_counts`: matched words and their individual counts.
- `passes_title_rule`, `passes_frequency_rule`, `retained_by_rules`: eligibility flags.
- `exclusion_reason`: missing title first, then below five; blank for retained records.
- `country_before_fallback`, `country_method`, `country_evidence`, `country_filled_by_fallback`: provenance of country fills.
- `rule_version`: the version used to build the row.

## Interpreting the output

Site categories remain multi-label mentions. They do not establish the primary tumor site, study population, malignancy, or causal effect. The threshold can drop relevant short abstracts, while repeated background mentions can still pass. Removing MeSH support may leave some site labels unresolved. US-state rules reduce missingness but can infer the wrong country; check the fill table, especially address abbreviations shared by other countries.
