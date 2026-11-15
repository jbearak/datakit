#!/bin/sh
# Make the source package datakit_<version>.tar.gz for an offline
# install, as CRAN asks: it carries the crates the Rust code takes from
# crates.io (cargo vendor), packed as src/rust/vendor.tar.xz since R CMD
# build would drop files cargo checksums; src/Makevars unpacks them and
# has cargo build from them. The checkout keeps none: an install from
# GitHub fetches the crates.
set -e
cd "$(dirname "$0")/.."
rust="$(pwd)/src/rust"
rm -rf "$rust/target" "$rust/vendor" "$rust/vendor.tar.xz"
cleanup() {
  rm -rf "$rust/vendor" "$rust/vendor.tar.xz"
}
trap cleanup EXIT
(cd "$rust" && cargo vendor --locked vendor > /dev/null)
(cd "$rust" && tar -cJf vendor.tar.xz vendor && rm -rf vendor)
R CMD build --no-build-vignettes .
