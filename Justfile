export SWANEMACS_ROOT := justfile_directory()
emacs := 'emacs -Q --batch --init-directory="$SWANEMACS_ROOT"'
startup := emacs + ' --load "$SWANEMACS_ROOT/early-init.el" --load "$SWANEMACS_ROOT/init.el"'
review := startup + ' --load "$SWANEMACS_ROOT/straight/review.el"'

# Install the locked revisions and test them in a fresh process.
prepare: _thaw test

# Test the current checkouts, including any candidate updates.
test:
    {{ startup }} \
        --load buttercup \
        --eval '(setq default-directory (file-name-as-directory (getenv "SWANEMACS_ROOT")))' \
        --funcall buttercup-run-discover \
        -- "$SWANEMACS_ROOT/test"

# Preview updates using the last fetched Git refs.
pending:
    {{ review }} --funcall alc-review-pending

# Fetch updates and write straight-updates.diff without merging.
fetch:
    {{ review }} --funcall alc-review-fetch

# Merge the reviewed updates without fetching again.
merge:
    {{ review }} --funcall alc-review-merge

# Pull candidate revisions directly, skipping review.
update:
    {{ startup }} --funcall straight-pull-all

# Record the current revisions after testing them.
freeze:
    {{ startup }} --funcall straight-freeze-versions

# Restart after thawing so straight rebuilds changed packages on startup.
restore: _thaw
    {{ startup }}

_thaw:
    {{ startup }} --funcall straight-thaw-versions
