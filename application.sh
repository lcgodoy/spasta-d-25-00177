#!/bin/bash

SCRIPT="Rscript code/sh-application.R"

VRBLS=5
CMDLS=3
VARIABLE=$(eval echo {1..$VRBLS})
CMODEL=$(eval echo {1..$CMDLS})

for (( i=1; i<=VRBLS; i++ ))
do
    for (( j=1; j<=CMDLS; j++ ))
    do
        echo "Running: ${SCRIPT} ${i} ${j}"
        ${SCRIPT} ${i} ${j}
        exit_status=$?
        if [[ ${exit_status} -ne 0 ]]; then
            echo "Warning: ${SCRIPT} \"${i}\" \"${j}\" failed with exit code ${exit_status}" >&2
        fi
        echo "Finished: ${SCRIPT} ${i} ${j}"
    done
done
