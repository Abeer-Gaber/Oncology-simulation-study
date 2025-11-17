## Survival Analysis Project
This project simulates a clinical trial inspired by the TOPAZ-1 study 
(*Durvalumab plus Gemcitabine and Cisplatin in Advanced Biliary Tract Cancer*). 
The primary objective of the simulation is to evaluate overall survival (OS) and 
progression-free survival (PFS) in two treatment arms.

## Data set was simulated using chatgpt4-0
The dataset was fully simulated using ChatGPT (GPT-4.0) and does not represent real trial data.


## Statistical Analysis
The primary endpoint OS will be analyzed using a stratified log-rank test adjusting for disease status (initially unresectable or recurrent) and primary tumor location (intrahepatic cholangiocarcinoma, extrahepatic cholangiocarcinoma, or gallbladder cancer) for generating the p-value. The HR and its CI will be estimated from a stratified Cox proportional hazards model (Cox, 1972) with ties = Efron and the stratification variables included in the strata statement, with the CI calculated using the profile likelihood approach. The effect of treatment will be estimated by the hazard ratio.

## link for SAP and paper

https://clinicaltrials.gov/study/NCT03875235
https://www.ncbi.nlm.nih.gov/books/NBK596592/
https://evidence.nejm.org/doi/full/10.1056/EVIDoa2200015

## link for the shiny app
https://v23znx-abeer0-mahmoud.shinyapps.io/oncology_project/
