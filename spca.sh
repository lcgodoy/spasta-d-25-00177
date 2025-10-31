#!/bin/bash

SCRIPT="Rscript code/zz-03-spca.R"

CMDLS=3

for (( i=1; i<=CMDLS; i++ ))
do
    echo "Running: ${SCRIPT} ${i}"
    ${SCRIPT} ${i}
    exit_status=$?
    if [[ ${exit_status} -ne 0 ]]; then
        echo "Warning: ${SCRIPT} \"${i}\" failed with exit code ${exit_status}" >&2
    fi
    echo "Finished: ${SCRIPT} ${i}"
done
