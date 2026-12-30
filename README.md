# College Football Volatility

This repository contains the code for replicating the analyses in the manuscript *"College Football Volatility: A Bayesian state-space model of the transfer portal and NIL impact"*.

The code is organized in the following folders:

+ code/prep-data: contains the `R` scripts for gathering all relevant data, along with initializing the datasets for Stan scripts

+ code/stan-scripts: all of the necessary `.Stan` files for replicating the models fit in the paper, along with generating the relevant predictive quantities

+ code/fit-models: scripts to fit all of the models and generate holdout results

+ code/get-results: all code necessary to summarize the model results including the holdout comparisons, and generate all necessary tables and figures.

Generative AI was not used in this research or in preparation of the manuscript.