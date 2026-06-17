#!/bin/bash

# Define an array of parameters for the R script
params=(
    "[0,5)"
    "[5,15)"
    "[15,25)"
    "[25,35)"
    "[35,45)"
    "[45,55)"
    "[55,65)"
    "[65,Inf)"
)

# Loop through each parameter and execute the R script
# R --slave --vanilla --args "[5,15)" < 05.outputs.R
for param in "${params[@]}"; do
    echo "**************************************************"
    echo "**************************************************"
    echo "$param";
    R --slave --vanilla --args "$param" < 05a.outputs.R
done

echo "***********All age groups completed. Now running the combined outputs script.***********"

R --slave --vanilla < 05b.outputs_allage.R

echo "***********All outputs completed.***********"


