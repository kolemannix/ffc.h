How to release
- Update the year, month and build in `src/api.h` without leading zeros.
- Run `make ffc.h` and `make test`. Check the padded tag with `make -s print_version_tag`.
- Commit both headers and merge the release changes into `main`.
- Once CI passes, run `./tools/release.sh` from a clean, up-to-date `main`. It creates and pushes the tag.
- Review and publish the draft GitHub release, including `ffc.h` and `ffc.h.sha256`.
