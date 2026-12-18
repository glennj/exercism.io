#!/usr/bin/env bash

# This script helps you keep track of the birds that visit your garden.
#
# The first argument names the task to perform.
# The remaining arguments are the data for that task.
#
# The `case` command below runs the code for the requested task.
# The `shift` command removes the first argument, so that "$@" holds the
# arguments that are left, and "$1" is the first of them.
#
# Add your code below each task comment.
# Keep the other lines as they are.

task=$1
shift

case $task in
    total)
        # Task 1: print the total number of birds.
        # "$@" holds the daily counts.
        total=0
        for count in "$@"; do
            (( total += count ))
        done
        echo "$total"
        ;;

    quiet-day)
        # Task 2: print the number of the first day without any birds.
        # "$@" holds the daily counts.
        i=0
        for count in "$@"; do
            ((++i))
            if (( count == 0 )); then
                echo $i
                exit
            fi
        done
        echo none
        ;;

    chart)
        # Task 3: print one bar of the chart.
        # "$1" is the number of birds.
        
        # "Clever" solution:
        #printf '%*s\n' "$1" "" | tr ' ' '*'

        # Expected solution:
        for ((i = 1; i <= $1; i++)); do
            printf '*'
        done
        echo
        ;;

    goal)
        # Task 4: print the number of days needed to reach the goal.
        # "$1" is the goal, and "$2" is the number of birds on the first day.
        days=0
        total=0
        goal=$1
        count=$2
        while (( total < goal )); do
            (( ++days ))
            (( total += count))
            echo "$days $count $total $goal" >&3
            (( ++count ))
        done
        echo "$days"
        ;;

    log)
        # Task 5: print a summary of a log file.
        # "$1" is the name of the file.
        total=0
        days=0
        while IFS= read -r line || [[ -n $line ]]; do
            [[ $line == "rain" ]] && continue
            (( ++days ))
            (( total += line ))
        done < "$1"
        echo "$total birds in $days days"

        ;;
esac
