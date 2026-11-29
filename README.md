# BIOS 735 Final Project - Marc Olson

This repo contains the code and data necessary to replicate the entire analysis.

## Data

The data is publicly accessible from Campaign Zero (<https://contactcards.org/>). Note that although this data in its public form contains badge numbers and first/last names for each officer for each stop, PII is not revealed in the analysis. This dataset in raw xlsx form is too large for git, so it is read in and saved out as  a parquet in order to be housed in this repo. The raw excel file can be downloaded from the above link, however, it is not necessary to replicate the analysis.

## File paths

The code uses `here()` conventions for file locating, which automatically treats the main folder the code is housed in as the starting point for locating a file.

## Running the code

To fully replicate this analysis from start to finish, run the code in numbered order including lettered files:

1. `01`
2. `01b`
3. `02`
4. `03`
5. `03b`
6. `04`
7. `05`

However, since this code will take multiple hours to run due to model tuning, VIP, and SHAP value computations, outputs are saved out after each time-consuming step.

### Skipping the time-consuming steps

To run the code while skipping the time consuming parts, the heavy compute files (`03`, `04`) contain clearly marked checkpoints where the output objects from the heavy compute steps are read in. Note that `03b` also has high computation demand but no checkpoints. This is because it is a direct rerun of the `03` models, only changing the training data from 2009-2021 to 2009-2019, using the same hyperparameters. Since this is an Appendix item and it is using the same hyperparameters, there is no checkpoint, and to avoid its computation time, you can skip it entirely. The model metrics from the final test set are formatted into tables in `05`. To run `03` and `04` while bypassing the time consuming steps, do the following:

- Run the initial processing block in the file of interest, and then skip to the checkpoint of interest to bypass the computationally expensive steps.
- To bypass them entirely, you can skip right to `05` to view all tables and figures used in the final paper.

## AI-use disclosure

While the ideas and formulation of the models are mine, AI assisted in code cleanup, organization, streamlining, and ggplot configurations (including the formatting of this README). After the code was written and functional, I used AI to make it more organized and readable, identify and drop lines of code that were ultimately unnecessary, and make stylistic tweaks to ggplot figures to make them more palatable. In terms of code *construction*, AI assisted heavily in the creation of the `01b` R file, where the vehicle make/model and location variables are cleaned and processed. This was for the sake of time, as sorting through tens of thousands of levels for each variable by hand would have likely taken weeks.

Additionally, AI assisted in the efficiency gain steps in the training and testing process. Specifically the use of ANOVA racing in RF training. Initially, I had a complete tuning grid process laid out, but this would have taken upwards of half a day to run locally. With the racing procedure, which drops clearly worse hyperparameter configurations before completing the full CV-procedure cut the RF tuning process down to a few hours.
