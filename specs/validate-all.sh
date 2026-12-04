#! /usr/bin/env bash

# validate all '.ast' files
for i in $(find . -type f | grep "\.ast$")
do
    aspecs validate --input-ast ${i}
    if [ $? -ne 0 ]; then
        echo "Error in ${i}"
        exit 1
    fi
    echo "OK ${i}"
done
echo "---"
echo "All OK."

