# SPDX-FileCopyrightText: 2026 Caleb Maclennan <caleb@alerque.com>
#
# SPDX-License-Identifier: AGPL-3.0-or-later

cargo := require('cargo')
cargo-deny := require('cargo-deny')
eslint := require('eslint')
git := require('git')
git-cliff := require('git-cliff')
git-filter-repo := require('git-filter-repo')
gh := require('gh')
jq := require('jq')
just := just_executable()
luacheck := require('luacheck')
nix := require('nix')
nvim := require('nvim')
prettier := require('prettier')
reuse := require('reuse')
stylua := require('stylua')
typos := require('typos')

# By default Just will re-use the user's $SHELL. In order to make use of script
# rules and more advanced shell features we need a more predictable runtime
# environment. This setup is a little more strict than the default shell options
# to make sure we abort if a command in the middle of a job fails, etc.
set script-interpreter := ['bash', '-eu']
set shell := ['bash', '-eu', '-c']

set default-list
set default-script
set positional-arguments
set unstable

# Typically jobs will be targeting the platform they are run on, but some jobs
# are useful when cross compiling, e.g. to confirm windows code gating works
# you could run `just --set target x86_64-pc-windows-gnu check`.
target := "host-tuple"
profile := "dev"
default-remote := "origin"
default-branch := "main"

resolve-target(target) := if target == "host-tuple" { `rustc --print host-tuple` } else { target }
export TEAMTYPE_DEBUG_BINARY := justfile_directory() + f"/target/{{ resolve-target(target) }}/debug/teamtype"

# With positional arguments enabled, we can pass all the arguments to the bash
# shell in a way that will get expanded to the original 'word' breakdown. However,
# when we do this blindly in all cases and the job's positional arguments happen
# to be empty the shell decides we must have wanted a placeholder for an empty
# string argument — a construct that is invalid for many of our commands. The
# solution is to decide up front whether we have any positional arguments at all
# and then either not pass anything or pass them in a way that will get expanded
# properly. As a caveat we can't use this workaround for nested jobs that pass
# positional arguments to other jobs since one layer of quoting is lost, but we
# don't need to because none of those happen to use spaces in arguments anyway.
maybe-pass(args) := if args != "" { '"$@"' } else { "" }

# The e2e-tests crate is Unix only for now.
no-e2e-win() := if target == "x86_64-pc-windows-gnu" { "--exclude e2e-tests" } else { "" }

[group('check')]
[parallel]
check *ARGS: (check-cargo ARGS) (check-cargo-windows ARGS) check-typos

[group('check')]
check-cargo *ARGS:
    {{ cargo }} check --all-targets --all-features --workspace --target {{ target }} {{ no-e2e-win() }} {{ ARGS }}

[group('check')]
check-cargo-windows *ARGS:
    {{ just }} --set target x86_64-pc-windows-gnu check-cargo

[group('check')]
check-typos:
    {{ typos }}

[group('build')]
build *ARGS:
    {{ cargo }} build --workspace --target {{ target }} {{ no-e2e-win() }} --profile {{ profile }} {{ ARGS }}

[group('build')]
build-release *ARGS:
    {{ just }} --set profile release --set target {{ target }} build {{ ARGS }}

[group('build')]
build-test *ARGS:
    {{ just }} --set profile test --set target {{ target }} build {{ ARGS }}

[group('format')]
[parallel]
format: format-lua format-nix format-rust format-typescript

[group('format')]
[working-directory("nvim-plugin")]
format-lua:
    {{ stylua }} --respect-ignores .

[group('format')]
format-nix:
    {{ nix }} fmt flake.nix

[group('format')]
format-rust:
    {{ cargo }} +nightly fmt

[group('format')]
format-typescript:
    {{ prettier }} --write **.ts

[group('lint')]
[parallel]
lint: lint-format lint-license lint-lua lint-manifests lint-rust lint-typescript

[group('lint')]
[parallel]
lint-format: lint-format-lua lint-format-rust lint-format-typescript

[group('lint')]
[working-directory("nvim-plugin")]
lint-format-lua:
    {{ stylua }} --respect-ignores --check .

[group('lint')]
lint-format-rust:
    {{ cargo }} +nightly fmt --check

[group('lint')]
lint-format-typescript:
    {{ prettier }} --check **.ts

[group('lint')]
[working-directory("vscode-plugin")]
lint-typescript:
    {{ eslint }} --max-warnings 0 src/

[group('lint')]
lint-license:
    {{ reuse }} lint

[group('lint')]
[working-directory("nvim-plugin")]
lint-lua:
    {{ luacheck }} .

[group('lint')]
lint-manifests:
    {{ cargo-deny }} check

[group('lint')]
lint-rust:
    {{ cargo }} clippy --all-targets --all-features

doc:
    {{ cargo }} doc --all-features --no-deps --open -p teamtype

[group('test')]
test *ARGS: (test-cargo ARGS)

[group('test')]
test-cargo *ARGS: build
    {{ cargo }} test --workspace --target {{ target }} {{ ARGS }}

[group('test')]
fuzz:
    {{ just }} test-cargo --test fuzzer

# Verify all the things: check, lint, test, and fuzz.
[parallel]
perfect: check lint test fuzz

[group('oneshot')]
extricate-plugins: extricate-nvim extricate-vscode

[group('oneshot')]
extricate-nvim:
    cd ..
    rm -rf teamtype-nvim-extracted
    {{ git }} clone --no-local teamtype teamtype-nvim-extracted
    cd teamtype-nvim-extracted
    {{ git-filter-repo }} \
        --path Justfile \
        --path REUSE.toml \
        --path-glob '*/nvim-plugin.yml' \
        --path-glob '*.lua' \
        --path .stylua.toml \
        --path LICENSE.md \
        --path-regex "LICENSES/(AGPL|CC|Apache).*" \
        --subdirectory-filter nvim-plugin \
        --subdirectory-filter vim-plugin \
        --message-callback '
    message = re.sub(b"^n?vim:\\s*", b"", message)
    message = re.sub(b"\\(n?vim.*\\)!:?\\s*", b"!: ", message)
    return re.sub(b"\\(n?vim.*\\):?\\s*", b": ", message)
    ' --blob-callback '
    blob.data = blob.data.replace(b"teamtype/nvim-plugin", b"teamtype-nvim")
    if b"jobs:" in blob.data:
        lines = blob.data.splitlines(keepends=True)
        to_drop = set()
        for i, line in enumerate(lines):
            if re.search(rb" - '"'"'.*/", line):
                to_drop.add(i)
                if i > 0:
                    to_drop.add(i - 1)
            elif re.search(rb"nvim-plugin", line):
                to_drop.add(i)
        blob.data = b"".join(line for i, line in enumerate(lines) if i not in to_drop)
    elif b"[[annotations]]" in blob.data:
        blob.data = b"version = 1"
    '

[group('oneshot')]
extricate-vscode:
    cd ..
    rm -rf teamtype-vscode
    {{ git }} clone --no-local teamtype teamtype-vscode
    cd teamtype-vscode
    {{ git-filter-repo }} \
        --path Justfile \
        --path REUSE.toml \
        --path-glob '*/vscode-plugin.yml' \
        --path-regex "LICENSES/(AGPL|CC|OFL).*" \
        --subdirectory-filter vscode-plugin \
        --message-callback '
    message = re.sub(b"^vscode:\\s*", b"", message)
    return re.sub(b"\\(vscode.*\\):?\\s*", b": ", message)
    ' --blob-callback '
    if b"jobs:" in blob.data:
        lines = blob.data.splitlines(keepends=True)
        to_drop = set()
        for i, line in enumerate(lines):
            if re.search(rb"vscode-plugin", line):
                to_drop.add(i)
                if i > 0:
                    to_drop.add(i - 1)
        blob.data = b"".join(line for i, line in enumerate(lines) if i not in to_drop)
    elif b"[[annotations]]" in blob.data:
        lines = blob.data.splitlines(keepends=True)
        for i, line in enumerate(lines):
            if re.search(rb"^path", line):
                lines[i] = re.sub(b"\\[.*\\]", b"[\"package-lock.json\"]", line)
        blob.data = b"".join(lines)
    '

[group('oneshot')]
extricate-plugin-issues:
    {{ gh }} issue list --state all --label nvim --json number --jq '.[].number' |
        xargs -i{} echo {{ gh }} issue transfer {} teamtype/teamtype-nvim
    {{ gh }} issue list --state all --label vscode --json number --jq '.[].number' |
        xargs -i{} echo {{ gh }} issue transfer {} teamtype/teamtype-vscode

[group('oneshot')]
extricate-cleanup:
    sed -i -e '/oneshot/,/^$/d' Justfile
    sed -i -e '/git-filter-repo/d' Justfile
    rm .github/workflows/vscode-plugin.yml
    rm .github/workflows/nvim-plugin.yml
    rm .github/workflows/deploy-nvim-plugin.yml

# This task will run Neovim with factory settings but wired to the development version of the client from this repository.
# This is especially useful for manual testing and can be used from anywhere by invoking the Justfile externally,
# e.g. with an alias such as:
#
#     alias nvim='just --justfile ~/path/to/teamtype/Justfile nvim'
#
# Run Neovim with the plug-in for testing (can be used from outside the project).
[no-cd]
nvim *ARGS: build-test
    {{ nvim }} --clean \
        --cmd {{ quote("let &runtimepath=\"" + justfile_directory() + "/nvim-plugin,\" . &runtimepath") }} \
        --cmd 'runtime plugin/teamtype.lua' \
        {{ maybe-pass(ARGS) }}

# This task will build (if necessary) and run the Teamtype CLI via the development version from this repository.
# This is especially useful for manual testing and can be used from anywhere by invoking the Justfile externally,
# e.g. with an alias such as:
#
#     alias teamtype='just --justfile ~/path/to/teamtype/Justfile teamtype'
#
# Build and run Teamtype for testing (can be used from outside the project).
[no-cd]
teamtype *ARGS: build-test
    $TEAMTYPE_DEBUG_BINARY {{ maybe-pass(ARGS) }}

# Get an early look at what the changelog draft would look like for a release.
[group('release')]
preview-changelog:
    {{ git-cliff }} --unreleased --bump

read-last-tag() := shell(git + ' describe --tags --abbrev=0 --match="v[0-9]*" HEAD')

# Review what changes the current branch will bring to the next release's changelog draft.
[group('release')]
preview-branch-changelog:
    {{ git }} diff --no-ext-diff --no-index -- \
        <({{ git-cliff }} {{ read-last-tag() + ".." + default-remote + "/" + default-branch }}) \
        <({{ git-cliff }} --unreleased)

read-release-url(semver) := shell(gh + f" release view v{{ semver }} --json url --jq .url")

# Draft a Toot announcing a release.
[group('release')]
[script]
prepare-release-toot semver:
    cat <<- EOF
    	━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
    	Happy to announce the v{{ semver }} release of Teamtype! 🎉

    	Teamtype enables real-time peer-to-peer collaborative editing of local files using your own text editor.

    	Release: {{ read-release-url(semver) }}

    	Project: https://github.com/teamtype/teamtype

    	Highlights:
    	- 
    	- 
    	━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
    EOF
