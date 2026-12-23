#!/bin/sh
# Copy the tables liblouis installs into tables/, from a liblouis checkout
# that is at the release to package, e.g. `./copy-tables-from-liblouis.sh ~/src/liblouis`.
#
# The set is `table_files` in tables/Makefile.am, less the hyph_*.dic: no
# table includes those, only lou_hyphenate reads them (ADR-0022).
#
# Two tables are written with m4 macros, as NAME.in. They are expanded here, as the
# files liblouis's build leaves in the checkout can be from another version.
set -eu

liblouis=${1:?usage: copy-tables-from-liblouis.sh LIBLOUIS_CHECKOUT}
here=$(dirname "$0")

files=$(sed -n '/^table_files = \\$/,/^$/p' "$liblouis/tables/Makefile.am" |
    sed '1d; s/\\$//; s/^[[:space:]]*//; s/[[:space:]]*$//; /^$/d' |
    grep -v '^hyph_')

# check everything before the old tables are deleted
command -v m4 > /dev/null || { echo "m4 is not installed" >&2; exit 1; }
for f in $files; do
    if [ ! -f "$liblouis/tables/$f" ] && [ ! -f "$liblouis/tables/$f.in" ]; then
        echo "$liblouis/tables/$f is missing" >&2
        exit 1
    fi
done

rm -rf "$here/tables"
mkdir "$here/tables"
for f in $files; do
    if [ -f "$liblouis/tables/$f.in" ]; then
        m4 -G "$liblouis/tables/$f.in" > "$here/tables/$f"
    else
        cp "$liblouis/tables/$f" "$here/tables/"
    fi
done
echo "$(echo "$files" | wc -l) files from $(git -C "$liblouis" describe --tags --dirty)"
