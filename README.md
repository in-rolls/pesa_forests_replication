# Representation and forest conservation in India's Scheduled Areas: replication and audit

Gulzar, Lal and Pasquale, "Representation and Forest Conservation: Evidence from India's Scheduled Areas," *American Political Science Review* 118(2), 2024, [doi:10.1017/S0003055423000758](https://doi.org/10.1017/S0003055423000758), study a 1996 law (PESA) that created village councils with seats reserved for Scheduled Tribes. Comparing Scheduled Areas with other places before and after their first council elections, they find more tree cover and less deforestation.

This repository reruns the published analysis and examines how far the evidence supports its claims.

**Status:** set up, December 2026. The plan is in [notes/audit_plan.md](notes/audit_plan.md). Findings are added by pull request, each with the script that produces it.

| Path | Contents |
|---|---|
| `upstream/01HXNF/` | The authors' scripts, unmodified |
| `upstream/01HXNF/output/` | The tables and figures in the authors' archive |
| `refs/` | The article (CC BY 4.0) |
| `R/data.R` | Loads the data and recovers block identifiers |
| `notes/` | Audit plan and findings |
| `data/raw/` | The authors' data, not committed |

**Data.** Download the [Harvard Dataverse archive](https://doi.org/10.7910/DVN/01HXNF) (CC0) to `data/raw/`. `vcf_data_complete.csv` has MD5 `b3632597609ab2dd797c41740963ac8f`. Sizes and checksums are in [data/README.md](data/README.md). `R/data.R` needs the R packages data.table and fixest. Run scripts from the repository root.
