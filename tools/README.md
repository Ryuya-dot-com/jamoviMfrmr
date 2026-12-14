# Build and test jamoviMfrmr 0.1.0

For installation in jamovi, follow the [download and setup instructions](../README.md#1-install-the-module).

## Prepare the build

Use jamovi 2.7.41 with its bundled R 4.5.0, Node.js and the [jamovi compiler](https://github.com/jamovi/jamovi-compiler/tree/0f554f58fd32bb5fd817306ba139d0f6edd9e697). Run `npm ci` in the compiler directory.

Download the following source archives. Save them under the indicated names and run the build command from the repository root.

- [mfrmr 0.4.3](https://ryuya-dot-com.r-universe.dev/src/contrib/sha256-2dc3b49d7c0ad117e0a933e6d0e2a27253059378d344bd89011a5bcb71d88e04) as `mfrmr_0.4.3.tar.gz`
- [lpSolve 5.6.23](https://cran.r-project.org/src/contrib/lpSolve_5.6.23.tar.gz) as `lpSolve_5.6.23.tar.gz`

## Windows x64

The [Windows build script](build-windows.py) uses Python 3, Rtools45, the development headers from R 4.5.1 and cpp11 0.5.5. Set `--jamovi` to the directory containing `bin`, `Frameworks` and `Resources`. Adjust all paths to match your installation and choose an unused output filename.

```powershell
python tools/build-windows.py mfrmr_0.4.3.tar.gz lpSolve_5.6.23.tar.gz jamoviMfrmr_0.1.0-Windows-x64.jmo `
  --jamovi 'C:\jamovi' --jmc 'C:\jamovi-compiler\index.js' `
  --include 'C:\Program Files\R\R-4.5.1\include' --cpp11 "$env:LOCALAPPDATA\R\win-library\4.5\cpp11"
```

The script compiles C++ with `-Os` in a temporary directory. The default `-O2` can cause a stack overflow in the jamovi engine even when the R regression tests pass.

## Mac with Apple silicon

The [macOS build script](build-macos.sh) requires Xcode Command Line Tools and cpp11 0.5.4 or later on the library path used by `Rscript`. If `jmc` is unavailable on your path, set `JMC` to the absolute path of the compiler's executable `index.js`.

```sh
tools/build-macos.sh mfrmr_0.4.3.tar.gz lpSolve_5.6.23.tar.gz jamoviMfrmr.jmo
```

## Check the package

Both scripts verify archive SHA-256 hashes, inspect dynamic library dependencies and run the [regression tests](../tests/regression.R) against the unpacked module. Install the resulting `.jmo` in jamovi, open each of the three examples in the Data Library and change an option to confirm that results recalculate.

Edit the YAML definitions and translation sources in [jamovi/](../jamovi/). The compiler generates `R/*.h.R`, `R/00jmv.R` and `inst/i18n/ja.json`.
