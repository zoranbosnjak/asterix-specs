#! /usr/bin/env bash

# prettify all '.ast' files
for i in $(find . -type f | grep "\.ast$")
do
    aspecs prettify ${i} --ast
    if [ $? -ne 0 ]; then
        echo "Error in ${i}"
        exit 1
    fi
done

