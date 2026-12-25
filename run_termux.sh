#!/data/data/com.termux/files/usr/bin/bash
# Spawns a dialog to input text <str>, calls ./Main <str>
# and shows the output in another dialog
# Requirements: Termux, Termux:API, jq package
# Installation: pkg install termux-api jq

cd -- "$(dirname -- "${BASH_SOURCE[0]}")" || exit 1   # Main resides near this script
EXE=./Main

show() {   # show <header> <text>
    termux-dialog confirm -t "$1" -i "$2" >/dev/null
}

fail() {
    show "Error" "$1"
    exit 1
}

# Print error and exit with 1 if doesn't match
validate() {
    local re='^[1-8][0-2]( [1-8][0-2]){7}$'
    if [[ ! $1 =~ $re ]]; then
        echo "Parse error: 8 numbers [1-8][0-2] separated by space"
        return 1
    fi

    local -a nums seen=()
    read -ra nums <<< "$1"

    if [[ ${nums[7]} != 80 ]]; then
        echo "Parse error: the last number must be 80"
        return 1
    fi

    local n d sum=0
    for n in "${nums[@]}"; do
        d=${n:0:1}
        if [[ -n ${seen[d]} ]]; then
            echo "First digit $d duplicated, but 1-7 must appear only once"
            return 1
        fi
        seen[d]=1
        (( sum += ${n:1:1} ))
    done

    if (( sum % 3 != 0 )); then
        echo "Second digits sum $sum is not divisible by 3"
        return 1
    fi
}

command -v jq >/dev/null || fail "jq not found"
[[ -x $EXE ]] || fail "No such executable: $PWD/${EXE#./}"

reply=$(termux-dialog text -t "Enter state" -i "11 20 30 40 50 60 72 80")

# -1 means OK button, everything else is "cancel"
[[ $(jq -r '.code' <<< "$reply") == -1 ]] || exit 0

str=$(jq -r '.text // ""' <<< "$reply")
# Trim spaces just in case
str="${str#"${str%%[![:space:]]*}"}"
str="${str%"${str##*[![:space:]]}"}"

reason=$(validate "$str") || fail "$reason"

out=$("$EXE" "$str" 2>&1)
code=$?

title="Result"
(( code == 0 )) || title="Error, exit code $code"
show "$title" "${out:-(empty)}"
exit "$code"
