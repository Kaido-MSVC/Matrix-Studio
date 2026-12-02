# Matrix Studio v0.2.0

[繁體中文](README.md)

Matrix Studio is an offline matrix and linear algebra calculator for Windows 11 x64. Its native WinUI 3 app and CLI share the same F# calculation core.

[Download v0.2.0](https://github.com/Kaido-MSVC/Matrix-Studio/releases/tag/v0.2.0)

![The redesigned WinUI 3 matrix workspace showing an addition result](docs/images/matrix-studio-en-US.png)

## System requirements and installation

- The GUI targets Windows 11 x64, build 22000 or later. The final portable packages were tested on build 26200. Both ZIPs bundle the .NET 11 runtime. The combined package also bundles Windows App SDK components.
- Extract the full combined ZIP to one directory, then open `GUI/MatrixStudio.exe` or run `CLI/matrixstudio-cli.exe`. The CLI-only ZIP puts `matrixstudio-cli.exe` at its root. The GUI saves language, theme, and window preferences under `%LOCALAPPDATA%\Matrix Studio`.
- `MatrixStudio-v0.2.0-win-x64.msi` provides an English setup wizard and installs for all users. The wizard includes a license acceptance page, a custom folder option, a Start menu shortcut, and an optional desktop shortcut. The default folder is `%ProgramFiles%\Matrix Studio`. An existing v0.1.0 installation is upgraded in place and keeps its folder. See the [validation report](docs/VALIDATION.md) for the installation results.
- The application supports Traditional Chinese, English, and Japanese. It follows the Windows display language by default. You can also choose a language in the app settings.

## GUI and supported operations

Use the dimension button on a matrix to resize it. Navigate cells with the arrow keys, Tab, or Enter. Hold Shift and use the arrow keys to select a rectangular range. Paste starts at the upper-left cell of the selection and can grow the matrix. A workspace file saves A and B, the arithmetic mode, the operation, and its parameters. You can inspect steps, send results back to A or B, export reports, and revisit results from the current session.

- Matrix operations include arithmetic, scalar multiplication and division, powers, transpose, inverse, pseudoinverse, determinant, rank, trace, norms, condition number, and Hadamard and Kronecker products. Generate zero, ones, identity, diagonal, random, symmetric, triangular, and Hilbert matrices.
- Vector operations include addition, subtraction, scaling, dot products, outer products, cross products, length, normalization, angles, projection, and orthogonalization.
- Equation operations include general solving, Gaussian elimination, Gauss–Jordan elimination, REF, RREF, and least squares. Decompositions include LU, QR, Cholesky, SVD, and eigendecomposition.

### Visualization and results

- **2D transform**: enter a 2 × 2 linear or 3 × 3 homogeneous matrix, or apply a rotation, scale, shear, reflection, or translation preset. The plot shows the original and transformed grids, the i and j basis vectors, and a sample shape, with the determinant, area scale, orientation reversal, and singular matrices called out. For projective transforms, lines break where points reach infinity (w near 0) and a notice explains why. Use the wheel to zoom, drag to pan, and double-click or press 0 to reset.
- **Heatmap**: colors each entry of matrix A, B, or the latest result by its value, on a linear or symmetric-log scale. Hover a cell to read its value. Empty or non-numeric cells are gray and called out.
- **Calculation statistics**: the result area and history show the calculation time, input sizes, arithmetic mode, display precision, relative residual, and warning count.
- **Large results**: an output above 100,000 cells is summarized with its size, maximum, minimum, Frobenius norm (floating point), and time, and can be opened as a heatmap. Copy and CSV or JSON export still contain every value.
- **Cancel**: the app responds as soon as you select Cancel, and the result is discarded. Until a library call that cannot be interrupted finishes in the background, a new calculation cannot start.

Floating-point mode accepts integers, decimals, and scientific notation. Exact mode accepts integers, fractions, and terminating decimals. It supports matrix addition, subtraction and multiplication, scalar multiplication and division, powers, transpose, inverse, determinant, rank, trace, Hadamard products, elimination, and linear solving. Display precision affects the preview. CSV, TSV, and JSON exports and result reuse retain the full numeric representation.

## CLI examples

```powershell
.\matrixstudio-cli.exe --help
.\matrixstudio-cli.exe multiply --a A.csv --b B.tsv --output C.csv --format csv
.\matrixstudio-cli.exe rref --input A.csv --mode exact --steps --format json
.\matrixstudio-cli.exe solve --a A.csv --b B.csv --tolerance 1e-12 --report
.\matrixstudio-cli.exe random --rows 4 --columns 4 --min -5 --max 5 --seed 17
.\matrixstudio-cli.exe transpose --batch jobs.json --format tsv
```

Matrices can be imported from CSV, TSV, JSON array rows such as `[[1,"2/3"],[3,4]]`, or delimited plain text. Batch files contain up to 100 jobs, for example `[{"a":"A.csv","output":"A-transposed.tsv"}]`. Jobs share the operation and command-line settings. Relative paths are resolved from the batch file directory. Review paths before running manifests from other people. Output files are preserved by default and can be replaced using `--force`. Exit codes are 0 for success, 2 for usage, 3 for I/O, 4 for calculation errors, and 130 for cancellation. An inconsistent system is a valid mathematical result.

## Numerical limits

- Floating-point matrices are limited to 2,000 entries per axis and 1,000,000 cells. Algorithms that allocate intermediate square matrices such as full SVD have smaller practical axis bounds. Exact matrices are limited to 64 × 64 and 16,384 bits per numerator or denominator.
- LU and eigendecomposition require square matrices. QR and SVD support rectangular matrices. Cholesky requires a symmetric positive-definite matrix. Eigenvalues and eigenvectors can be complex.
- Floating-point rank, pseudoinverse and solving use relative tolerance. Traced solves use elimination, so results near the tolerance boundary can depend on the method. Least squares returns a minimum-norm solution.
- Trace capture stops at 150 snapshots with up to 256 cells each. Cancel discards the result at once, but a library call already in progress finishes in the background, and a new calculation cannot start until it does.
- Matrix and workspace file I/O is limited to 32 MiB. The GUI paginates previews, summarizes results above 100,000 cells, and supports copying or exporting the full result.

## Build

```powershell
dotnet restore MatrixStudio.sln --locked-mode
dotnet build MatrixStudio.sln -c Release -p:Platform=x64
dotnet test MatrixStudio.sln -c Release -p:Platform=x64
.\packaging\Build-Release.ps1 -OutputDirectory artifacts/local-rebuild
.\packaging\Build-Msi.ps1 -OutputDirectory artifacts/local-rebuild
```

Use .NET SDK 11.0.100 with C# 15, F#, Windows App SDK 2.7.0, Math.NET Numerics 5.0.0 and MSTest. MSI builds require WiX 7.0.1 and the matching UI extension. The candidate output contains `SHA256SUMS.txt`.

[Validation and known limits](docs/VALIDATION.md) · [Security review](docs/SECURITY-AUDIT.md) · [Third-party notices](THIRD-PARTY-NOTICES.txt) · [Changelog](CHANGELOG.md)

Project code is licensed under [MIT](LICENSE). Third-party components are distributed under their own terms. Read and agree to the applicable terms before using or redistributing bundled Microsoft components. [Third-party notices](THIRD-PARTY-NOTICES.txt)
