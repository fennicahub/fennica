---
title : "Physical extent / pagecount"
hide-description: false
description: ""
---






MARC: [300a](https://www.loc.gov/marc/bibliographic/bd300.html)

Polish physical extent field: [physical_extent.R](https://github.com/fennicahub/fennica/blob/master/inst/examples/physical_extent.R)

Harmonize physical extent data function: [polish_physical_extent.R](https://github.com/fennicahub/fennica/blob/master/R/polish_physical_extent.R)

Render physical extent field: [physical_extent.qmd](https://github.com/fennicahub/fennica/blob/master/inst/examples/physical_extent.qmd)

[Conversions from raw data to final page count estimates](dataTable/data_table.html?path=https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/output.tables/physical_extent_accepted.csv)

[Discarded entries](dataTable/data_table.html?path=https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/output.tables/physical_extent_discarded.csv)

[Download harmonized dataset](https://a3s.fi/swift/v1/AUTH_3c0ccb602fa24298a6fe3ae224ca022f/fennica-container/output.tables/physical_extent.csv)










## Page counts

- The original physical-extent field is available for 1216384 documents (92.3%) and missing for 101679 documents (7.7%).

- A harmonized page-count estimate is available for 461161 documents (35%) and missing for 856902 documents (65%).

- Volume-count information is available for 92 documents (0%) and missing for 1317971 documents.




::: {.cell}
::: {.cell-output-display}


| arabic_pages| roman_pages| sheets| plates| square_brackets| multiplier_applied| volume_count_info| parts_info|
|------------:|-----------:|------:|------:|---------------:|------------------:|-----------------:|----------:|
|       260540|       40622| 166814|   2602|          118244|                  0|                92|        800|


:::
:::






Of records containing original physical-extent information, 461161 (37.9%) yielded a harmonized page-count estimate, while 755223 records contained physical-extent information but did not yield a page-count estimate.




::: {.cell}
::: {.cell-output-display}
![](physical_extent_files/figure-html/physext2-1.png){width=864}
:::
:::

