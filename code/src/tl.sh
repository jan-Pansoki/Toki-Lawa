#!/bin/bash

usage () {
    echo "usage: ./tl.sh [-dh] <source.tl> <args>"
}

# adapted from https://stackoverflow.com/a/14203146
POSITIONAL_ARGS=()
DEBUG=false
while [[ $# -gt 0 ]]; do
    case $1 in
        -d|--default)
            DEBUG=true
            shift # past arg
            ;;
        -h|--help)
            usage
            exit 0
            ;;
        -*|--*)
            echo "Unknown option $1"
            usage
            exit 1
            ;;
        *)
            POSITIONAL_ARGS+=("$1")
            shift
            ;;
    esac
done
set -- "${POSITIONAL_ARGS[@]}"

if [[ $# -lt 1 ]] ; then
    echo "Insufficient arguments."
    usage
    exit 1
fi

SOURCEFILE=$1
ARGS=${POSITIONAL_ARGS[@]:1:$#-1}

echo "DEBUG      = ${DEBUG}"
echo "TL SOURCE  = ${SOURCEFILE}"
echo "ARGS       = ${ARGS}"

if [[ ! -e "$SOURCEFILE" ]] ; then
    echo "File '$SOURCEFILE' does not exist."
    exit 1
fi

echo "dotnet run ${SOURCEFILE} ${ARGS} ${DEBUG}"
dotnet run ${SOURCEFILE} ${ARGS} ${DEBUG}

