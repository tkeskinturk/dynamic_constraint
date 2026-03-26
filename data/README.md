
This note provides a basic description of the `data` folder.

1. The `source_files` folder contain original data files retrieved from Qualtrics.

1.1. `dat.sav` file contains data I collected from Prolific on April 9-10, 2025. 
- The original data frame downloaded from Qualtrics contained two columns, `prolific_id` and `PROLIFIC_PID`. Due to an IRB request, these columns cannot be made public. Hence, I overwrote the data frame after dropping these two columns. All other processing decisions are in the cleaning script or the supplemental materials.
- The original data frame downloaded from Qualtrics included individuals who did not get paid (either because they returned the survey or dropped due to attention checks). Due to an IRB request, I could not keep these respondents in the data file. I filtered these participants from the original data frame, reducing the row number from 2,648 to 2,550 (a 3.7% reduction).

1.2. `syv.qsf` file is an export of the survey from Qualtrics, which should help researchers to reconstruct the survey in Qualtrics.

2. The `output` folder contains the cleaned-up data file.