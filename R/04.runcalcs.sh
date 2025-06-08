#!/bin/bash

# Define an array of parameters for the R script
params=(
    "[0,5)"
    "[5,15)"
    # "[15,25)"
    # "[25,35)"
    # "[35,45)"
    # "[45,55)"
    # "[55,65)"
    # "[65,Inf)"
)

# Loop through each parameter and execute the R script
for param in "${params[@]}"; do
    echo "$param";
    R --slave --vanilla --args "$param" < 04.calculations.R
done

# R --slave --vanilla --args "[15,25)" < 04.calculations.R


