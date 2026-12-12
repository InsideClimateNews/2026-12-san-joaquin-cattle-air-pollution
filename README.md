# Are California Factory Farms Routinely Skirting Air Pollution Laws?

[R](https://www.r-project.org/) code to reproduce the analysis referenced in [this Dec. 12, 2026, Inside Climate News article](https://insideclimatenews.org/news/13122026/california-factory-farms-air-pollution/) on air pollution from dairies and cattle feedlots in California's San Joaquin Valley.

### **Code/data/methods**

The repository contains the following R scripts:

- `inspections.R` Analyzes the frequency of inspections of dairies from January 2011 to October 2026 by the San Joaquin Valley Air Pollution Control District as detailed in the spreadsheet `District Dairy Inspections.xlsx` in the `data` folder. This data was obtained from the district in response to a California Public Records Act request.

- `violations_parse.R` Parses the file `NOV Report Dairies.pdf` from the `data` folder, detailing settled notices of violation between dairies and the San Joaquin Valley Air Pollution Control District, into the file `violations.csv` in the `processed_data` folder. The PDF file was again provided by the district in response to a California Public Records Act request.

- `violations.R` Analyzes the parsed data on these notices of violation, again from January 2011 to October 2026. We used [Claude](https://claude.ai/), an AI assistant from the company Anthropic, to identify the keywords and phrases used in this script to classify violations by subject and whether they concerned i) issues with permits or other paperwork, or ii) failures to control emissions or use a required pollution control. We manually checked the resulting classifications and tweaked the code where necessary.

### Results

The San Joaquin Valley Air Pollution Control District said it aims to conduct ongoing compliance inspections of dairies and cattle feedlots every 15 months. Based on the data it provided †, we found that the district mostly fails to meet this benchmark. From 2011 onwards, less than 13 percent of completed inspections were within 15 months of a previous visit and more than 24 percent missed the target by more than a year.

This chart shows the distribution of intervals between inspections over this time:

![](charts/gap_distribution.png)About 1,200 facilities were inspected over this period. Since 2011, around 30 percent settled at least one notice of violation with the Valley air district. But more than two-thirds of these violations concerned issues with permits or other paperwork, rather than air pollution, and many involved problems unrelated to housing and managing cattle, such as burning waste or running engines.

Only about six percent of the facilities were cited under a [district rule](https://ww2.valleyair.org/media/bh4dna44/rule-4570.pdf) drafted to limit emissions of volatile organic compounds from CAFOs and/or a [second rule](https://ww2.valleyair.org/media/xukdre5u/rule-4550.pdf) intended to control dust generated on farms. And fewer than a third of those were cited for failing to control emissions or use a required pollution control—such as covering silage or maintaining the pH of a lagoon used to store manure. In total, these substantive violations related to CAFO operations resulted in less than \$15,000 in penalties between 2011 and late 2026.

† Note, in one email the San Joaquin Valley Air Pollution Control District said it had conducted nearly 12,000 inspections at dairy facilities since 2004. However, the inspection data it provided documented only 8,604 inspections over this period. Queried about this discrepancy, the district noted that multiple inspections of different types may occur at the same facility on the same date, and noted that its response to our public records request "did not include all inspections of conservation management practices plans, gasoline dispensing operations, and permit-exempt equipment registrations that occurred on the same dates." This discrepancy does not affect our analysis of intervals between inspections.

### **Questions/Feedback**

Email [Peter Aldhous](mailto:peter.aldhous@insideclimatenews.org).
