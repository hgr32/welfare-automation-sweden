# Welfare Automation in Sweden

**Automated decision-making and access to municipal social assistance**

An academic research project by [Guanrui Hong](https://github.com/hgr32), based on a completed MSc thesis in Political Science (Welfare Policies and Management) at Lund University, 2026.

## Research question

How does the adoption of automated case handling by Swedish municipalities relate to changes in social assistance receipt?

Public administrations increasingly use digital systems to process welfare applications. Automation may simplify applications and routine administrative procedures, but it may also standardise assessments and constrain caseworkers' discretion. This project investigates what those competing mechanisms imply for welfare access at the municipal level.

## Research design

| Component | Description |
|---|---|
| Unit of analysis | Swedish municipality-year |
| Coverage | All 290 municipalities, 2012–2024 |
| Policy change | Staggered municipal adoption of automated case handling in social assistance |
| Main outcome | Social assistance recipients per 1,000 residents |
| Additional outcomes | Number of recipients and recipient households |
| Analytical strategy | Municipality and year fixed effects, staggered difference-in-differences, event studies and a Sun–Abraham estimator |
| Methods and software | R, panel-data analysis, data integration and causal-inference methods |

The identification strategy exploits differences in adoption timing. Its interpretation depends on assumptions about comparable pre-treatment trends and the absence of unaccounted-for simultaneous changes. The analysis examines pre-treatment dynamics, timing, alternative outcomes, and sensitivity to sample and specification choices. Municipal-level estimates cannot, on their own, identify individual household experiences or establish a specific administrative mechanism.

## Why it matters

The project connects digital governance to a core welfare policy concern: access to social protection. It draws on research on street-level bureaucracy and administrative burden and considers how technological change in public administration may shape the implementation of social rights.

## Repository status

**Project documentation only.** This repository currently provides an overview of the completed research and a preliminary guide to its data sources. The original thesis, underlying data, code, and numerical results have not been released here. It is not yet an executable replication package.

- [Data and source documentation](data/README.md)
- [.gitignore](.gitignore): excludes local research data and other sensitive or temporary files by default.

Any future release of research materials will be subject to source-specific terms, documentation, disclosure review, and appropriate permissions.

## Research areas

Welfare policy · Digital governance · Administrative burden · Street-level bureaucracy · Quantitative political science · Policy evaluation

---

**Note:** The project is presented for academic portfolio purposes. It does not imply endorsement by the institutions or agencies whose publicly documented statistics inform the research.
