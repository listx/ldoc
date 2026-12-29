#!/bin/sh
find_name() {
    echo "${1:-world}"
}

greeting="Hello"

greet() {
    echo "$greeting, $1!"
}

goodbye() {
    echo "Goodbye, $1! This line is long on purpose, so that the chunk grows to the right and takes the room of the page contents."
}

echo "You opened me."
echo "This is the second line."

name=$(find_name "$@")
greet "$name"
goodbye "$name"
