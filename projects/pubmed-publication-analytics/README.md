# PubMed Publication Analytics

[All projects](../README.md) · [Portfolio home](../../README.md)

**Academic capstone** · Python · SQLite · Pandas · Visualization

**Available materials:** Capstone case study

## Objective
Design an analytics pipeline to collect HIV-related publication metadata for January–August 2020 and explore monthly publication counts.

## Workflow
```mermaid
flowchart LR
 A[PubMed/Entrez] --> B[Metadata CSV]
 B --> C[SQLite]
 C --> D[Author queries]
 B --> E[Monthly counts]
 E --> F[Summary statistics and charts]
```

## Tools
Biopython Entrez for retrieval, CSV for structured output, SQLite for database queries, pandas for data manipulation, and Matplotlib/seaborn for visualization.

## Deliverables
Historical notebooks contain a retrieval module, database creation and query examples, and a visualization module. The original final written report was not recovered.

## Reproduction status
An archived, cleaned notebook is retained privately pending authorship confirmation. Raw article abstracts are not redistributed. Historical publication counts have not been regenerated; PubMed indexing can change over time.

