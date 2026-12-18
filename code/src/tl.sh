#!/bin/bash

usage () {
    echo "pali: ./tl.sh [-dh] <lipu.tl> [args]"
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
            echo "nimi nasa $1"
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
    echo "nanpa nimi li lili."
    usage
    exit 1
fi

SOURCEFILE=$1
ARGS=${POSITIONAL_ARGS[@]:1:$#-1}

echo "DEBUG      = ${DEBUG}"
echo "TL SOURCE  = ${SOURCEFILE}"
echo "ARGS       = ${ARGS}"

if [[ ! -e "$SOURCEFILE" ]] ; then
    echo "lipu '$SOURCEFILE' li lon ala!"
    exit 1
fi

echo "dotnet run ${SOURCEFILE} ${ARGS} ${DEBUG}"
dotnet run ${SOURCEFILE} ${ARGS} ${DEBUG}

