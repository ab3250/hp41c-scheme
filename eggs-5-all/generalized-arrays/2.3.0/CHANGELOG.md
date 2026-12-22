# Generalized Arrays

## 2.3.0 - 2026-02-28

### Added

- Support for CHICKEN 6

### Fixed

- Fixed a bug in `array->nested-list` which arose from the upgrade from Transducers 0.7.2 to 0.9.0.
  In v0.8.0, transducers made the `collect-list` collector stateful, which caused an issue in the
  calling code which was eagerly evaluating the procedure.

## 2.2.2 - 2025-12-30

### Fixed

- Fixed tests to no longer use SRFI-48 as well

## 2.2.1 - 2025-12-30

### Removed

- Removed SRFI-48 as a dependency in favour of `(chicken format)`. This should hopefully improve
  build/install times and reduce the total code surface.

## 2.2.0 - 2025-09-28

### Added

- Added `pointwise-extend`, which takes a dyadic scalar procedure and extends it so that it can
  support a combination of array/scalar arguments.

## 2.1.3 - 2025-09-20

### Fixed

- Fixed a bug in `array->nested-list` that prevented it from correctly converting arrays with rank 3
  or larger.

## 2.1.2 - 2025-09-15

### Fixed

- Fixed an issue where storage class collectors would not correctly collect most arrays. This was
  due to an upstream bug in the transducers egg, which in turn was solving a bug further upstream in
  SRFI-160 with the `XXXvector-copy!` procedures. Those `-copy!` procedures will perform an
  incorrect copy if called without all the corresponding arguments.

## 2.1.1 - 2025-08-02

### Fixed

- Fixed an issue with using `import-syntax` instead of `import` due to a recent update to the r7rs
  egg.

## 2.1.0 - 2024-11-18

### Changed

- Argument / type checks are now done using SRFI-253 instead of the `check-errors` egg. This makes
  the egg fully portable across different R7RS implementations.

## 2.0.2 - 2024-04-22

### Added

- Added SRFI-143 v1.0.0 back in over `(chicken fixnum)`. The problems with that egg have now been
  resolved, and as of version 1.0.0 performance (and the function signatures) are basically
  re-exports of `(chicken fixnum)` now. This is done to make it easier to port the R7RS egg without
  having to make more edits to the code.

## 2.0.1 - 2024-04-22

### Fixed

- Import reference in `tests/run.scm` so that the appropriate tests are imported.

## 2.0.0 - 2024-02-17

### Changed

- The egg and its imports were changed back to being prefixed as "generalized-arrays" instead of
  "arrays". This is because there already exists an egg which provides
  [`(import arrays)`](https://api.call-cc.org/5/doc/arrays). No other functionality should have
  changed though.

## 1.0.1 - 2024-02-03

### Fixed

- A stray reference to SRFI-143 was present in the `(arrays storage)` module, which caused
  salmonella to break since SRFI-143 was removed in favour of `(chicken fixnum)` in the .egg file.

## v1.0.0 - 2024-02-03

### Added

- Initial release with revamped API. This was effectively a rewrite of the entire library, and so it
  should be treated as a pretty hard break from what was 0.0.7.

### Removed

- Many APIs from 0.0.7 were removed as they are more easily expressed via the `transducers` library.
