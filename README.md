# README

## License

This repository uses a split-licensing model to separate code from non-code assets.

* **Code:** All source code files (e.g., `.py`, `.R`, `.js`, `.sh`) are licensed under the **GNU General Public License 3.0**.
  * **Permissions:** You are free to run, study, share, and modify the code for any purpose, including commercial use.
  * **Conditions:** If you distribute this code or any derivative works based on it (such as modified scripts in journal supplementary materials), you must distribute the source code under the same GPL-3.0 license.
* **Non-Code Content:** All non-code materials (e.g., datasets, documentation, figures, and written content) are licensed under the **Creative Commons Attribution-NonCommercial 4.0 International License**.
  * **Permissions:** You are free to share and adapt these materials for **non-commercial purposes**, provided you give appropriate credit.
  * **Restrictions:** You may not use these materials for commercial purposes. Specifically, you may not republish, redistribute, or bundle these datasets, figures, or text inside commercial, subscription-based, or paywalled publications without prior written permission from the copyright holder(s).
* **Computational Notebooks (e.g., `.ipynb`, `.Rmd`, `.qmd`)**
  * **Code cells:** All executable code blocks within notebooks are licensed under the **GNU General Public License 3.0**.
  * **Prose & Rendered Outputs:** All narrative text (i.e., Markdown cells), embedded figures, and rendered output files (e.g., knitted `.html` or `.pdf` files) are licensed under the **Creative Commons Attribution-NonCommercial 4.0 International License**.

### Guidance for Academic & Research Use

* **Citing & Analyzing:** Running the code or analyzing the datasets to report findings in an academic paper (including paywalled journals) is permitted and encouraged. Please cite this repository.
* **Reproducing Assets:** If you wish to reproduce figures, tables, or curated dataset files directly inside a paywalled journal article or commercial publication, please contact the author(s) for commercial licensing permission.
* **Classroom and Open Educational Resources:**
  * Running the code or analyzing the data to report findings within a classroom or textbook setting is encouraged. Teachers can also share, adapt, or translate the non-code work into lecture slides, handouts, and assignments for students as long as they provide attribution. Similarly, educators can include the non-code work into free open textbooks. Please cite this repository and follow the terms of the GPL-3.0 license.
  * Any course (including for-profit courses) can link to the work.
  * For-profit courses, paid boot camps, paid Massive Open Online Courses (MOOCs), and other related for-profit educational endeavors must contact the author(s) for commercial licensing permission to use non-code materials.
  * These notes are a plain-language summary of the full license text, and the full license text holds precedence in cases where these notes contradict the full license.

## Replication code for Risi & Graif 2024, "Community representation and policing: Effects on Black civilians".

* This is the code repository to allow one to replicate the results found in our paper: https://onlinelibrary.wiley.com/doi/10.1111/1745-9125.12376.
* Our code and data can also be found on Harvard Dataverse: https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/JROIJX. However, this Github repository is where one can find the most up-to-date changes.

### Step 1 - Cleaning the data

First, the data needs to be transformed into a format suitable for analysis. The initial *seed* files can be found here: https://codeocean.com/capsule/8907164/tree/v1. They were obtained by the Ba et al. (2021) research team in conjunction with other research groups and non-profit advocacy groups who FOIA'ed the Chicago Police Department to obtain this data. The seed files you will want for the data cleaning step are:

* **officers.csv.gz**
* **assignments.csv.gz**
* **stops.csv.gz**
* **arrests.csv.gz**
* **force.csv.gz**

Using these initial seed files, one can run the data cleaning R files in sequential order (1_join_officer_assignments.R, 2_join_assignments_outcomes.R, 3_create_outcomes.R). Briefly describing what each of the files do:

* **1_join_officer_assignments.R** --> Joins officers to their work assignments.
* **2_join_assignments_outcomes.R** --> Merge the outcome variables (stops, arrests, force) to work assignments to see which outcomes occurred during which officers' work assignment.
* **3_create_outcomes.R** --> Consolidate the merged outcomes + work assignments data table so that each row corresponds to one officer + one work assignment.

### Step 2 - Creating the measures/variables

Next, we create the main measures and variables used in our study. First, we create the aggregate-level (i.e., police district) variables. Then, we create the individual-shift-level variables.

#### Aggregate-level measures

The aggregate-level measures are created using **1_create_police_district_vars.R**. We provided the publicly available Census data + Census shape files. We also provide the Chicago police district boundaries (https://data.cityofchicago.org/Public-Safety/Boundaries-Police-Districts-current-/fthy-xz3r). However, one will also need to obtain the following files from https://codeocean.com/capsule/8907164/tree/v1 in order to fully run the code:

* **monthly_police_unit_membership_1965_2016.csv.gz**
* **monthly_police_unit_membership_2002_2016.csv.gz**

#### Individual-level measures

One only needs to run **2_create_individual_shift_vars.R** on the output files created from the data cleaning process.

### Step 3 - Recreating the tables and figures from the paper.

This step is hopefully pretty easy to follow. Each R code file is named such that it will output its corresponding namesake table or figure.
