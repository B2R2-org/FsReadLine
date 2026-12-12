# FsReadLine Change Log

## 0.4.0 (2026-12-11)

### Changed
- Compile without reflection, so that the library works under Native AOT.

## 0.3.0 (2026-03-03)

### Changed
- Target netstandard2.1 only.

## 0.2.7 (2026-03-02)

### Changed
- Pass the current input to `OnTabComplete`.

## 0.2.6 (2026-03-02)

### Changed
- Call `OnTabComplete` on every Tab, even with one candidate or none.
- Pass the candidates to `OnTabComplete` as an array.

## 0.2.5 (2026-03-02)

### Added
- `OnTabComplete` and `OnClearScreen` in `ICallback`, which let a caller
  show the candidates and clear the screen in its own way.

### Changed
- Rename `ICallback.Invoke` to `OnReadLine`.

## 0.2.4 (2026-03-02)

### Changed
- Pass the line read to `ICallback.Invoke`.

## 0.2.3 (2026-03-02)

### Added
- `ICallback`, which `Console` calls when it reads a line.

### Changed
- Target netstandard2.1 and .NET 10.0.

## 0.2.2 (2025-12-02)

### Changed
- Target netstandard2.1 only.

## 0.2.1 (2025-09-02)

### Changed
- Target netstandard2.1 and .NET 9.0 in place of .NET 6.0 and 7.0.
- Open the fields of `History` and make `Add` its method, replace
  `TabCompletionInfo` with the `TabCompletion` class, and make
  `ReadLineContext.Init` take a tuple.

## 0.2.0 (2023-08-04)

### Added
- SetCancelKeyHandler method to enable ctrl+c handling.

### Changed
- Adapt clear screen function for the latest .NET
- Make `ReadLineContext` mutable.

## 0.1.6 (2023-08-03)

### Changed
- .NET version up

## 0.1.5 (2020-05-03)

### Changed
- Fix clear screen function and make it platform-independent.

## 0.1.4 (2020-05-03)

### Added
- Add a function for updating prompt string.
- Add a shortcut (Ctrl+L) for clearing screen.

## 0.1.3 (2020-04-13)

### Changed
- Ignore ESC key.
