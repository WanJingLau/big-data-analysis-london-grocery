# London grocery purchasing patterns

This R project examines how the energy density of groceries purchased in Greater London varied with shopper age and transaction volume in December 2015. It uses area-level records from the Tesco Grocery 1.0 dataset. [Analysis script](Code.R) · [Data files](DATASET/)

## Findings

Across 1,654 area records, purchases tended to be more energy-dense in areas with an older average shopper age (Pearson’s *r* = 0.45). Areas with more transactions showed a weaker trend in the opposite direction (*r* = −0.19). These results describe purchasing patterns across boroughs, wards, and statistical areas.

In a separate benchmark of 16 CSV files, parallel imports took a median of **2.04 seconds**, compared with **5.65 seconds** for sequential imports on the test machine. Each method ran three times, with worker startup excluded.

## Workflow

```mermaid
flowchart TD
    data["Tesco Grocery CSVs"] --> bench["Benchmark sequential and parallel imports on 16 files"]
    data --> dec["Combine three December datasets"]
    dec --> analyse["Compare age, transaction count, and grocery energy density"]
    analyse --> stats["Calculate correlations and fit linear models"]
    stats --> outputs["Export analysis tables and plots"]
```


Developed by **Lau Wan Jing** in 2022 for the 5011CEM Big Data Programming module at Coventry University, UK.
