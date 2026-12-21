# Matrix Studio v1.0.0

[繁體中文](README.md)

Matrix Studio is an offline matrix and linear algebra calculator for Windows 11 x64. Its native WinUI 3 app and CLI share the same F# calculation core.

[Download v1.0.0](https://github.com/Kaido-MSVC/Matrix-Studio/releases/tag/v1.0.0)

![The redesigned WinUI 3 matrix workspace showing an addition result](docs/images/matrix-studio-en-US.png)

## System requirements and installation

- The GUI targets Windows 11 x64, build 22000 or later. The final portable packages were tested on build 26200. Both ZIPs bundle the .NET 11 runtime. The combined package also bundles Windows App SDK components.
- Extract the full combined ZIP to one directory, then open `GUI/MatrixStudio.exe` or run `CLI/matrixstudio-cli.exe`. The CLI-only ZIP puts `matrixstudio-cli.exe` at its root. The GUI saves language, theme, and window preferences under `%LOCALAPPDATA%\Matrix Studio`.
- `MatrixStudio-v1.0.0-win-x64.msi` provides an English setup wizard and installs for all users. The wizard includes a license acceptance page, a custom folder option, a Start menu shortcut, and an optional desktop shortcut. The default folder is `%ProgramFiles%\Matrix Studio`. To upgrade an MSI installation of v0.9.0 or earlier, run the v1.0.0 MSI: it removes the old version first and keeps the installation folder, and preferences (including the remembered export format) and workspace files are not touched. Going back from v1.0.0 to a 0.x version is refused; uninstall first if you need to. See the [validation report](docs/VALIDATION.md) for the installation results.
- The application supports Traditional Chinese, English, and Japanese. It follows the Windows display language by default. You can also choose a language in the app settings.

## GUI and supported operations

Use the dimension button on a matrix to resize it. Navigate cells with the arrow keys, Tab, or Enter. Hold Shift and use the arrow keys to select a rectangular range. Paste starts at the upper-left cell of the selection and can grow the matrix. A workspace file saves A and B, the arithmetic mode, the operation, and its parameters. You can inspect steps, send results back to A or B, export reports, and revisit results from the current session.

- Matrix operations include arithmetic, scalar multiplication and division, powers, transpose, inverse, pseudoinverse, determinant, rank, trace, norms, condition number, and Hadamard and Kronecker products. Generate zero, ones, identity, diagonal, random, symmetric, triangular, and Hilbert matrices.
- The matrix workspace also has minors and cofactors (row i, column j), the cofactor matrix, the adjugate, and cofactor expansion along any row or column (with every term aᵢⱼCᵢⱼ).
- The "Vectors and vector spaces" page covers vector addition, subtraction, scaling, dot products, outer products, cross products, length, normalization, angles, projection, and orthogonalization, and the study of a set of vectors (each column of A is one vector):
  - The four fundamental subspaces: rank, nullity, and bases of the column space C(A), row space R(A), null space N(A), and left null space N(Aᵀ) in one result; or the null space alone.
  - Linear independence (with the coefficients when dependent), whether v is in the span (with the coefficients when it is), a basis of the vectors' span, and extending the vectors to a basis of ℝⁿ.
  - The coordinate vector [v]_B and the change-of-basis matrix P(B→C), with [x]_C = P[x]_B.
- Equation operations include general solving, Gaussian elimination, Gauss–Jordan elimination, REF, RREF, least squares, and Cramer's rule (for teaching; square A with det(A) ≠ 0 only). Decompositions include LU, QR, Cholesky, SVD, and eigendecomposition; exact-mode LU takes m × n matrices.
- Subspaces, bases, cofactors, and Cramer's rule work in both modes and show their steps, explained in all three languages; LaTeX step reports cover them too.
- The Decompositions page also has the characteristic polynomial (`char-poly`), and eigendecomposition now works in exact mode too; see [Characteristic polynomial and exact eigenvalues](#characteristic-polynomial-and-exact-eigenvalues).
- Quadratic forms and definiteness, the minimal polynomial, the Jordan form, and a formula for Aᵏ (Decompositions page), and the matrix exponential eᴬ (matrix workspace, after Power): see [Quadratic forms, the Jordan form, and matrix functions](#quadratic-forms-the-jordan-form-and-matrix-functions).
- Orthogonal diagonalization and LDLᵀ (Decompositions page), the projection matrix (Linear equations page), and exact modes of QR, least squares, the pseudoinverse, Cholesky, SVD, and the vector operations: see [Orthogonality, least squares, and symmetric matrices](#orthogonality-least-squares-and-symmetric-matrices).
- Exact mode takes one parameter, such as `k`, and lists the results case by case: see [Matrices with one parameter](#matrices-with-one-parameter).

### Characteristic polynomial and exact eigenvalues

- **Characteristic polynomial**: gives p(λ) = det(λI − A). The GUI shows it as a polynomial, such as `λ³ − 6λ² + 10λ − 4`, with its coefficients below. It works in both modes, up to 64 × 64. Floating-point coefficients are unreliable for large or ill-conditioned matrices; use exact mode for exact values.
- **Exact eigenvalues**: exact-mode eigendecomposition (up to 32 × 32) gives, in order, p(λ), the distinct eigenvalues λ, the algebraic multiplicities alg, the geometric multiplicities geo, and an eigenspace basis E1, E2, … for each eigenvalue. When A is diagonalizable and every eigenvalue has an exact form, it also gives P and D with A = PDP⁻¹. Floating-point mode still gives λ and V.
- **How eigenvalues are written**:
  - Rational numbers are fractions as before, such as `3` or `-7/2`.
  - Quadratic radicals are exact, such as `(1+√5)/2` or `2-√2`; complex numbers are written `1+2i` or `(1-i√3)/2` (with √ after i). Eigenspaces, P, and D use the same notation.
  - An irreducible factor of degree 3 or more is listed as an unsplit factor q1(λ), q2(λ), …, and its roots appear only as approximations λ≈ (such as `≈1.324717957`), without eigenvectors; use floating-point mode if you need them. λ≈ shows only proven digits: each approximation is refined by Newton's method, and Smith's theorem gives a proven error bound. The preview shows at most the display precision, and copies and exports up to 17 digits; a warning appears when fewer digits than the display precision are proven, or when an approximation cannot be confirmed at all.
- **Three statuses**:
  - Diagonalizable: every eigenvalue is real, and A = PDP⁻¹.
  - Diagonalizable over ℂ (diagonalizable-complex): some eigenvalues are complex, so A is diagonalizable over the complex numbers only.
  - Not diagonalizable (not-diagonalizable): some eigenvalue has a geometric multiplicity below its algebraic multiplicity; P and D are not given.

  With unsplit factors, whether A is diagonalizable is still decided, but P and D are not given.
- **Order**: real eigenvalues from largest to smallest (rational numbers and radicals sorted together by value), then complex ones (by real part from largest to smallest, positive imaginary part first, conjugates next to each other), then λ≈. Floating-point mode keeps the Math.NET order (ascending for symmetric matrices, the order of the QR algorithm otherwise), so the same matrix can list its eigenvalues and eigenvectors in a different order in the two modes.
- **Steps**: λI − A, the cofactor expansion (in full up to 3 × 3, one level for 4 × 4), checks of the coefficients against the trace and determinant, synthetic division, the quadratic formula, A − λI and its RREF for each eigenspace, and P, D, and the check AP = PD. The eigenspace of a conjugate eigenvalue is the conjugate basis (√d replaced by −√d).
- **Display and reuse**: with exact results shown as repeating decimals, cells with √, i, λ, or ≈ are shown as written; only rational cells and polynomial coefficients turn into repeating decimals. Only all-rational E, P, and D can be sent back to A or B; for outputs with radicals or complex numbers and for λ≈, the Use as A/B buttons are disabled with the reason. Copy and export always keep the exact notation; files with radicals cannot be imported as matrices again.

### Quadratic forms, the Jordan form, and matrix functions

| Operation (CLI name) | Exact | Floating point | Example |
|---|---|---|---|
| Quadratic form and definiteness (`quadratic-form`) | 64 × 64 | 2,000 per axis | `[[2,1],[1,2]]` → positive definite, q = 2y₁² + (3/2)y₂² |
| Minimal polynomial (`min-poly`) | 32 × 32 | No | `[[3,1,0,0],[0,3,0,0],[0,0,3,0],[0,0,0,2]]` → m(λ) = (λ − 3)²(λ − 2) |
| Jordan form (`jordan`) | 32 × 32 | No | The same matrix → blocks 2 and 1 for λ = 3, and 1 for λ = 2 |
| Formula of Aᵏ (`power-formula`) | 32 × 32 | No | The same matrix → Aᵏ = 3ᵏG₁ + C(k,1)·3ᵏ⁻¹N₁ + 2ᵏG₂ |
| Matrix exponential eᴬ (`matrix-exp`) | 32 × 32 | 2,000 per axis | `[[1,-2],[2,1]]` → eᴬ = e(cos(2) X₁ − sin(2) Y₁) |

- **Quadratic form and definiteness**: studies q(x) = xᵀAx. The status is positive definite, positive semidefinite, negative definite, negative semidefinite, indefinite, or zero, with the inertia and the signature. Exact mode also gives the leading principal minors Δ, the coefficients D of the standard form, and P with x = Py and PᵀAP = D. Floating-point mode gives the eigenvalues and decides by the tolerance which of them count as zero, so a semidefinite result depends on it; use exact mode for a definite answer. A non-symmetric A is replaced by (A + Aᵀ)/2, with a warning.
- **Minimal polynomial**: the monic polynomial of lowest degree with m(A) = 0, together with p(λ). A is diagonalizable when m(λ) has no repeated root.
- **Jordan form**: gives the eigenvalues, their algebraic and geometric multiplicities, the block sizes, J (ones above the diagonal), and P with A = PJP⁻¹, whose columns are the Jordan chains …, N²v, Nv, v.
  - **Order of λ**: eigenvalues with an exact form come first, approximations λ≈ after them. Each part follows the order of eigendecomposition, so the whole column need not run from largest to smallest.
  - With unsplit factors the block sizes are still exact, but P is not given; when a repeated factor of degree 4 or more may factor further, J may be missing too.
  - The GUI shows λ, the multiplicities, and the blocks as one table. When you save or copy it, the blocks are one text cell such as "2, 1" (quoted in CSV); copied as LaTeX, the table becomes four separate matrices.
- **Formula of Aᵏ and exact eᴬ**: the result is a formula with the eigenvalues λ, the projections G₁, G₂, …, and the nilpotent parts N₁, … (left out when zero). For complex conjugate eigenvalues, eᴬ combines rational matrices X and Y with cos and sin. Both need every eigenvalue to have an exact form. An eigenvalue 0 uses 0⁰ = 1, and a note says from which k the formula holds when that matters. For a nilpotent A, eᴬ is a rational matrix.
- **Floating-point eᴬ**: scaling and squaring with a Padé approximant, without steps. The larger the norm of A, the more squarings it needs and the longer it takes.
- **Export and reuse**: a formula cannot be saved as CSV or TSV or used as A or B; use TXT, JSON, or TEX. Matrices with radicals or complex numbers can be saved as CSV or TSV, but cannot be used as A or B or imported again.
- **Reports**: for complex conjugate eigenvalues, G₂ and N₂ are the conjugates of G₁ and N₁. TXT reports write `G2 = conj(G1), N2 = conj(N1)` and LaTeX $G_2 = \overline{G_1}$ instead of repeating the matrices; JSON and the GUI still give them in full.
- **Known limitation**: when p(λ) has two or more quadratic factors and A has very large denominators, those factors may not be found: eigendecomposition then lists λ≈, and the Jordan form has no P (with repeated roots, possibly no J either). The results are still correct, only less complete. Integer and fraction matrices of ordinary size are not affected.

### Orthogonality, least squares, and symmetric matrices

| Operation (CLI name) | Exact | Floating point | Example (exact mode) |
|---|---|---|---|
| QR, orthogonalization (`qr`, `orthogonalize`) | 32 × 32 | 2,000 per axis | `[[1,1,0],[1,0,1],[0,1,1]]` → column 1 of Q is (√2/2, √2/2, 0) |
| Least squares (`least-squares`) | 64 × 64 | 2,000 per axis | A = `[[1,0],[1,1],[1,2]]`, b = (1, 1, 4) → x̂ = (1/2, 3/2), ‖e‖² = 3/2 |
| Pseudoinverse, projection matrix (`pinv`, `projection-matrix`) | 64 × 64 | 2,000 per axis | The same A → P = `[[5/6,1/3,-1/6],[1/3,1/3,1/3],[-1/6,1/3,5/6]]` |
| LDLᵀ (`ldlt`) | 64 × 64 | No | `[[4,2],[2,3]]` → multiplier 1/2 in L, D = diag(4, 2) |
| Cholesky (`cholesky`) | 32 × 32 | 2,000 per axis | The same matrix → L = `[[2,0],[1,√2]]` |
| Orthogonal diagonalization (`orth-diag`) | 32 × 32 | 2,000 per axis | `[[2,1,0],[1,2,1],[0,1,2]]` → eigenvalues 2+√2, 2, 2−√2 |
| Singular value decomposition (`svd`) | 32 × 32 | 2,000 per axis | `[[1,1],[0,1],[1,0]]` → σ₁ = √3, σ₂ = 1 |

Vector addition, subtraction, scaling, dot, outer and cross products, length, normalization, and projection work in exact mode too, without steps. The angle is still floating point only.

- **Radicals** are written in lowest terms, such as `2√3/3` or `(1+√5)/2`, and every calculation is checked in exact arithmetic. A number with two or more large prime factors under the root may not be fully reduced; its value is still correct.
- **QR and orthogonalization**: Gram–Schmidt on the columns of A, with V before normalizing and the squared lengths ‖vₖ‖². A column that depends on earlier ones is skipped, with a warning, so Q is m × r and R is r × n (r is the rank) with rₖₖ > 0. Floating-point QR still gives the full Q, and its signs can differ; A = QR holds in both modes.
- **Least squares**: the solution x̂ with the smallest norm, the projection p = Ax̂, the error e = b − p, and ‖e‖². The projection matrix P projects onto C(A); the columns of A may be dependent.
- **LDLᵀ**: A must be symmetric. Gives P, L, and D with PᵀAP = LDLᵀ; rows and columns are swapped together only where a zero pivot needs it. Some matrices have no such factorization, such as `[[0,1],[1,0]]`; use the quadratic form operation for them. Cholesky takes symmetric positive-definite matrices only, and otherwise says whether A is not symmetric, semidefinite, indefinite, or negative definite.
- **Orthogonal diagonalization**: A must be symmetric. Floating-point mode always gives Q and D. Exact mode gives as much as it can write exactly; the last two cases come with a warning:
  - Q and D with A = QDQᵀ, and the principal-axes form as the last step.
  - When normalizing would need nested radicals or two radicals in one entry: V with orthogonal columns that are not normalized, ‖vₖ‖², and D, with AV = VD.
  - When eigenvalues are roots of a factor of degree 3 or more: only the eigenvalues λ, their multiplicities, and the approximations λ≈.
- **Exact SVD**: the full U, Σ, and Vᵀ when every σ² (eigenvalue of AᵀA) is rational; otherwise only σ², with a warning. Floating-point mode always gives U, Σ, and Vᵀ.
- **Reuse**: outputs that are all rational can be sent back to A or B; those with radicals cannot. The lists of λ and σ² are never offered.

### Matrices with one parameter

In exact mode a matrix can contain one parameter, such as `k`. When the result depends on the parameter, it is listed case by case.

| Operation (CLI name) | Output with a parameter |
|---|---|
| Addition, subtraction, multiplication, scalar multiplication, transpose, trace, powers (`add`, `subtract`, `multiply`, `scale`, `transpose`, `trace`, `power`) | Polynomials in k; a negative power is listed by cases, like the inverse |
| Determinant, characteristic polynomial (`determinant`, `char-poly`) | Polynomials in k, also in factored form |
| Row echelon form (`ref`, `gaussian`) | One echelon form that holds for every k |
| Rank, RREF, inverse, solve AX = B, null space, independence (`rank`, `rref`, `gauss-jordan`, `inverse`, `solve`, `null-space`, `independence`) | The general case, and one case for each special value |
| Quadratic form and definiteness (`quadratic-form`) | The real line divided into intervals and single values, each positive or negative definite or semidefinite, indefinite, or zero |
| Substitute a value (`substitute`) | A with the parameter replaced by the number in the scalar field (`--scalar`) |

For example, `k.csv` holds the rows `k,1,1`, `1,k,1`, and `1,1,k`, and `b.csv` three ones:

```text
> matrixstudio-cli determinant --input k.csv --mode exact
k^3-3k+2
det(A) = (k-1)^2(k+2)

> matrixstudio-cli solve --a k.csv --b b.csv --mode exact
depends-on-parameter
parameter k

k ≠ 1, k ≠ -2: unique
solution
1/(k+2)
1/(k+2)
1/(k+2)

k = 1: infinite
solution
1
0
0
null-space
-1 -1
1 0
0 1

k = -2: inconsistent
```

`q.csv` holds the rows `1,k` and `k,4`:

```text
> matrixstudio-cli quadratic-form --input q.csv --mode exact
depends-on-parameter
parameter k
Δ
1
-k^2+4

k ∈ (-∞, -2): indefinite
k = -2: positive-semidefinite
k ∈ (-2, 2): positive-definite
k = 2: positive-semidefinite
k ∈ (2, ∞): indefinite

positive-definite for k ∈ (-2, 2)
negative-definite for no real k
```

- **Name**: one Latin letter (case is ignored; not `e`, `i`, `l`, or `o`) or `λ`; the characteristic polynomial does not take `λ`. `pi` is always π, so write a product of two letters as `p*q`. A, B, and the scalar can have only one parameter together.
- **Input**: polynomials in the parameter of degree up to 4, such as `k^2-1`, `(k+1)/2`, or `2k(k-3)`. The parameter cannot be in a denominator, an exponent, or a function.
- **Limits**: A and B up to 8 × 8, quadratic forms up to 6 × 6, results up to degree 64. Past a limit nothing is calculated and the reason is shown.
- **Special values**: rational numbers and a + b√d are exact. Other roots are given by their polynomial and an approximation, such as `k^3-2 = 0 (k ≈ 1.25992105)`. Only real k are considered.
- **Quadratic forms**: with a parameter, the outputs are the leading principal minors Δ and the conclusion for each interval; there is no D and P of the standard form, and no inertia or signature.
- **What is not supported**:
  - When a principal minor that the intervals need has a root that is neither rational nor a + b√d, the interval has no exact end, so a quadratic form gives no result. The CLI writes the message below with exit code 4; the GUI shows it as an ordinary notice. Use `substitute` to give the parameter a value first.

    ```text
    > matrixstudio-cli quadratic-form --input cubic.csv --mode exact
    Not supported: the principal minor Δ3 has a factor k^3-k-1 whose real roots are neither rational nor of the form a+b√d, so the intervals have no exact ends. Give the parameter a value instead.
    ```

  - Operations that are not in the table, and floating-point mode, do not take a parameter; the CLI exit code is also 4. The 2D and 3D transform pages and the heatmap take numbers only.
- **GUI**: the parameter is named as you type. When the operation does not take it or a limit is exceeded, Calculate is disabled and the reason is shown. A calculation that is still running after 2 seconds and is expected to need 3 seconds or more shows the estimated time, and can be canceled.
- **Reuse**: polynomials of degree up to 4 can be sent back to A or B. Results with the parameter in a denominator, or of a higher degree, cannot; copy or export them instead.
- **Integer vectors**: `--integer-basis` (the integer basis option in the GUI) has no effect with a parameter and gives a warning.
- **Steps and LaTeX**: every operation has steps except scalar multiplication, transpose, and trace. In LaTeX documents and reports, a matrix that does not fit is set in blocks of columns, and a long determinant or characteristic polynomial is broken into lines.

### Visualization and results

- **2D transform**: enter a 2 × 2 linear or 3 × 3 homogeneous matrix, or apply a rotation, scale, shear, reflection, or translation preset. The plot shows the original and transformed grids, the i and j basis vectors, and a sample shape, with the determinant, area scale, orientation reversal, and singular matrices called out. For projective transforms, lines break where points reach infinity (w near 0) and a notice explains why. Use the wheel to zoom, drag to pan, and double-click or press 0 to reset.
- **3D transform**: enter a 3 × 3 linear or 4 × 4 homogeneous matrix, or apply a rotation (about the x, y, or z axis, or any vector), scale, shear, reflection across a plane, translation, or perspective preset. The plot shows the z = 0 grid, the axes, the unit cube, the i, j, and k basis vectors, and an L block (or a cube) in perspective or orthographic projection, with the unit cube and solid before the transform dashed. The page shows the determinant and volume scale; a negative determinant is explained as reversed orientation (the solid is mirrored), and a singular matrix as space collapsing onto a plane, a line, or a point, by the dimension of the image. For projective transforms the volume scale varies with position, lines break where they pass through infinity, and faces there are not filled. Drag to orbit, right-drag or Shift+drag to pan, use the wheel to zoom, and double-click or select Reset view to reset; for the keys, see [On the plots](#on-the-plots).
- **Heatmap**: colors each entry of matrix A, B, or the latest result by its value, on a linear or symmetric-log scale. Hover a cell to read its value. Empty or non-numeric cells are gray and called out.
- **Calculation statistics**: the result area and history show the calculation time, input sizes, arithmetic mode, display precision, relative residual, and warning count.
- **Large results**: an output above 100,000 cells is summarized with its size, maximum, minimum, Frobenius norm (floating point), and time, and can be opened as a heatmap. Copy and CSV or JSON export still contain every value.
- **Cancel**: the app responds as soon as you select Cancel, and the result is discarded. Until a library call that cannot be interrupted finishes in the background, a new calculation cannot start.

Matrix cells, the scalar field, the fill value, and the 2D transform cells accept [expressions](#expressions) such as `2pi`, `sqrt(2)/2`, or `0.(3)`. Exact mode supports matrix addition, subtraction and multiplication, scalar multiplication and division, powers, transpose, inverse, determinant, rank, trace, Hadamard products, elimination, linear solving, the characteristic polynomial, eigendecomposition, quadratic forms, the minimal polynomial, the Jordan form, the formula of Aᵏ, the matrix exponential, and the operations under [Orthogonality, least squares, and symmetric matrices](#orthogonality-least-squares-and-symmetric-matrices). Without steps, the determinant, rank, elimination, linear solving, inverse, and negative integer powers use Bareiss elimination with the rows of each step computed in parallel, with results identical to v0.2.0 cell for cell; a 64 × 64 integer inverse takes about 0.47 s (CLI, including startup). In floating point, inverses from order 128 use an LU factorization with blocked triangular solves: about 5.8 s for 1000 × 1000. Display precision affects the preview. CSV, TSV, and JSON exports and result reuse retain the full numeric representation.

### Conventions and caveats

- **Textbook bases**: C(A) takes the pivot columns of A itself; R(A) takes the nonzero rows of the RREF and is written as rows (one vector per row, while every other basis has one vector per column); N(A) sets each free variable to 1 in turn and the others to 0, and N(Aᵀ) is read from RREF(Aᵀ) the same way. An empty basis is left out of the result; the GUI notes "N(A) = {0} (the basis is empty)".
- **Integer vectors**: in exact mode, "Integer basis vectors" (CLI `--integer-basis`) scales N(A), N(Aᵀ), R(A), and dependence coefficients to integer vectors with no common factor, for example (−1/2, 1) to (−1, 2); direction and sign are kept.
- **Floating-point rank**: subspaces, bases, and independence find the rank by RREF with a relative tolerance, while the Rank operation uses the SVD. For a nearly rank-deficient matrix the two can differ, and a warning is shown; use exact mode or adjust the tolerance for a definite answer.
- **Two forms of the null space**: the new Null space operation always gives the textbook form above. Floating-point Solve AX = B without steps takes its null-space basis from the SVD: orthonormal vectors that span the same space in a different form.
- **Row swaps in LU**: floating-point LU uses partial pivoting (the largest entry in each column); exact LU takes the first nonzero entry, as by hand and in the row echelon form. P can differ for the same matrix; both satisfy PA = LU.
- **Ill-conditioned matrices**: floating-point determinants, adjugates, cofactor expansion, and Cramer's rule are unstable for ill-conditioned matrices such as Hilbert matrices; use exact mode for exact values. Cramer's rule is for teaching; use Solve AX = B for general systems.
- **Size and step limits**:

| Operation | Exact | Floating point | Steps |
|---|---|---|---|
| Four fundamental subspaces, extend basis | 64 × 64 | 1,000 per axis | RREF steps, then reading the bases |
| Null space, independence, span, basis, coordinates, change of basis | 64 × 64 | 2,000 per axis | RREF steps, then reading the result |
| Minor and cofactor | 64 × 64 | 64 × 64 | The submatrix and its determinant |
| Cofactor matrix, adjugate | 64 × 64 | 64 × 64 | Cell by cell up to 6 × 6 |
| Cofactor expansion | 64 × 64 | 64 × 64 | Full recursion up to 4 × 4, one level for orders 5 to 10 |
| Cramer's rule | 64 × 64 | 64 × 64 | Up to 16 × 16 |
| LU decomposition | 64 × 64 (m × n) | Square, 2,000 per axis | Exact mode: REF steps, then L and P |
| Characteristic polynomial | 64 × 64 | 64 × 64 | Exact mode: the expansion in full up to 3 × 3, one level for 4 × 4, then the checks |
| Eigendecomposition | 32 × 32 | 2,000 per axis | Exact mode: eigenspaces up to 16 × 16, then the diagonalization |
| Quadratic form and definiteness | 64 × 64 | 2,000 per axis | Exact mode up to 16 × 16: principal minors, the congruence, the standard form |
| Minimal polynomial, Jordan form, formula of Aᵏ | 32 × 32 | No | Rank sequences, Jordan chains, projections; matrix snapshots up to 16 × 16 |
| Matrix exponential eᴬ | 32 × 32 | 2,000 per axis | Exact mode: projections or the power series; matrix snapshots up to 16 × 16 |
| QR, orthogonalization, Cholesky, SVD, orthogonal diagonalization | 32 × 32 | 2,000 per axis | Exact mode up to 16 × 16 |
| Least squares, pseudoinverse, projection matrix | 64 × 64 | 2,000 per axis | Exact mode up to 16 × 16 |
| LDLᵀ | 64 × 64 | No | Up to 16 × 16 |
| Vector operations (not the angle) | 64 × 64 | 2,000 per axis | None |

Past a step limit only the result is shown, with a warning. All steps are also subject to the limit of 150 snapshots with up to 256 cells each.

### Repeating decimals

The "Exact results" setting shows exact results as fractions (the default) or as repeating decimals: `7/3` becomes `2.(3)`, `-1/3` becomes `-0.(3)`, and `1/8` becomes `0.125`. It applies to the result preview, scalar results, and steps in exact mode; the ToolTip shows the other form. A fraction whose non-repeating part plus period exceeds 100 digits stays a fraction, and the ToolTip says so. Copy, using a result as A or B, CSV/TSV/JSON export, and TXT/JSON reports always use fractions.

### LaTeX export

- **Copy as LaTeX**: the "…" menu of each result output and of matrices A and B has "Copy as LaTeX", and Alt+L copies the selected result output. The clipboard gets a snippet: a comment line, then the matrix environment, named for operations with several outputs (such as `L = \begin{bmatrix}…`). A scalar result is just the number. Paste it into any math environment of your own.
- **Save as .tex**: choose TEX as the file type in Ctrl+E or Export to write a complete document that needs only amsmath and compiles as is, holding the selected output. Input matrices first have their expressions converted to numbers in the current mode; if any cell cannot be evaluated, nothing is exported and the app moves to that cell.
- **Format**: fractions use `\frac`; with "Exact results" set to repeating decimals, the period is written with `\overline`. Floating-point values use the display precision, with exponents as `\times 10^{n}`. Matrices over 20 rows or 10 columns are shortened with `\cdots`, `\vdots`, and `\ddots`, and the completion message warns when some entries are long enough to overflow the page width. The output is ASCII only and does not depend on the interface language.
- **Reports as .tex**: choose TEX as the file type in "Export report" to write a complete report that compiles as is: a heading (operation, mode, sizes), the input matrices, every step, the result, and the warnings. Each step is its own paragraph (`\paragraph{Step k}` with the step, such as `R_1 \leftrightarrow R_2`, `R_2 \div 3`, or `R_3 \leftarrow R_3 - 2R_1`), so pages can break between steps. Step matrices are always written in full, without the 20 × 10 shortening; augmented matrices [A | I] and [A | b] get a vertical bar, and `\setcounter{MaxMatrixCols}{N}` is added when the widest matrix has more than 10 columns. Inputs and results of up to 256 cells are written in full too; larger ones are shortened as usual. Reports share the remembered file type with matrix exports.
- **Wide matrices**: complete documents and reports of quadratic forms, the minimal polynomial, the Jordan form, Aᵏ, eᴬ, and the new operations and exact modes of v0.8.0 estimate the width of each matrix from the longest entry of every column. One that is too wide for the page gets a smaller font size (`\small`, `\footnotesize`, then `\scriptsize`) with less space between the columns; only when that is not enough is it scaled to the line with `\resizebox`, and the document then also needs graphicx. Digits are never dropped. The exception is an approximate J of the Jordan form: instead of being scaled, it writes its approximate eigenvalues as $\tilde{\lambda}_i$ (row i of λ), with a sentence below that says so. A matrix with a parameter is set in blocks of columns instead, and scaled only when a single column does not fit. The LaTeX of other operations is unchanged.
- The "LaTeX matrix environment" setting chooses square brackets (`bmatrix`, the default) or parentheses (`pmatrix`).

## Expressions

An expression combines numbers, `+ - * / ^`, parentheses, constants, and functions; spaces are optional. From highest to lowest precedence:

| Order | Operation | Notes |
|---|---|---|
| 1 | Parentheses, functions | `sin(pi/6)`; a function always needs parentheses |
| 2 | `^` | Right-associative: `2^3^2 = 2^(3^2) = 512`; the exponent can carry a sign: `2^-1 = 1/2` |
| 3 | Sign | `-2^2 = -(2^2) = -4` |
| 4 | `*`, `/`, implicit multiplication | Left to right: `1/2/3 = 1/6`, `1/2pi = (1/2)·π` |
| 5 | `+`, `-` | Left to right |

- **Implicit multiplication** applies when the right side is a name or an opening parenthesis: `2pi`, `3(1+2)`, `(1+2)(3+4)`, `2sin(1)`. A number on the right side is always an error ("An operator is needed before this number"): `pi2`, `(1+2)3`, `2 3`. Implicit multiplication has the same precedence as `*` and `/`, so `1/2pi` is (1/2)·π, not 1/(2π).
- **Scientific notation**: `e` or `E` starts an exponent only when a digit (or a sign and a digit) follows: `2e3 = 2000`, `1.5e-3 = 0.0015`. `2e` is 2·e.
- **Repeating decimals**: put the period in parentheses after the decimal point: `0.(3) = 1/3`, `0.1(6) = 1/6`, `2.(3) = 7/3`. Only digits go inside the parentheses, and a repeating decimal takes no exponent. Write `*` before a parenthesis that follows one: `0.(3)*(4)`.
- **Constants and functions** (case-insensitive): constants `pi` (`π`), `e`, and `deg` (π/180). Functions `sin cos tan asin acos atan sinh cosh tanh sqrt cbrt exp ln log abs`. Trigonometric functions use radians; `sin(30deg)` takes degrees. `log` is the base-10 logarithm and `ln` the natural logarithm.
- **Exact mode** allows rational arithmetic only: `+ - * /`, integer powers, parentheses, `abs`, and integers, fractions, terminating decimals, scientific notation (exponent magnitude up to 5,000), and repeating decimals. Constants and other functions are rejected with a hint to use floating-point mode. A power needs an integer exponent, so `2^(1/2)` is an error. `0^0 = 1`. Numerators and denominators are limited to 16,384 bits, and a power is estimated before it is computed, so an oversized one fails at once. Exact mode also takes [one parameter](#matrices-with-one-parameter).
- **Unicode aliases**: `π` for `pi`, `×` and `·` for `*`, `÷` for `/`, and `−` (U+2212) for `-`. Full-width characters and commas get a hint to use half-width characters and a period.
- **Limits**: an expression has at most 1,000 characters and at most 63 nested parentheses (64 levels with the outermost one; each sign and function is a level too). A plain number without operators keeps the v0.2.0 parser and limits, with bit-identical values. Settings such as tolerance, exponent, rows, columns, random range, and seed still take plain numbers only.

**Interpretation line**: below each matrix editor, a line describes the expression in the current cell, for example `A[1,2]  1/2pi → read as (1/2)·π ≈ 1.570796327`. Exact mode shows `= 7/3 = 2.(3)`. Plain numbers show nothing. Errors appear in red with the reason and character position, and cells the current mode cannot evaluate get a red frame. When Calculate fails, the app moves to the cell or scalar field at fault and selects the characters involved.

## Keyboard shortcuts

| Keys | Action |
|---|---|
| Ctrl+Enter / F5 | Calculate |
| Esc | Cancel the running calculation |
| Ctrl+M | Switch between floating point and exact fractions |
| Alt+X | Swap A / B |
| Alt+A / Alt+B | Use the result as A / B |
| Ctrl+O / Ctrl+S | Load / save workspace |
| Ctrl+E | Export the selected result output (framed; click or Tab into another output to select it) |
| Alt+L | Copy the selected result output as LaTeX |
| Ctrl+1 … Ctrl+9, Ctrl+0 | Go to the pages in navigation order: Matrices, Vectors and vector spaces, Linear equations, Decompositions, 2D transform, 3D transform, Heatmap, History, Settings; Ctrl+0 opens About & licenses |
| Alt+1 / Alt+2 / Alt+3 | Focus matrix A / matrix B / the scalar field |

Ctrl+A/C/X/Z and the matrix paste of Ctrl+V keep working inside a cell. Shortcuts that do not apply to the current page do nothing. Button ToolTips and the About page list the shortcuts.

### On the plots

Click a plot or Tab to it to use the keys.

| Action | 2D transform and heatmap | 3D transform |
|---|---|---|
| Pan | Drag, ↑ ↓ ← → | Right-drag, Shift+drag, Shift+↑ ↓ ← → |
| Orbit | — | Drag, ↑ ↓ ← → |
| Zoom in / out | Wheel, + / − | Wheel, + / − |
| Reset | Double-click, 0, Home | Double-click, 0, Home, Reset view button |

Ctrl+0 on a plot opens About & licenses and leaves the view as it is. The 3D page switches between perspective and orthographic projection; resetting the view keeps the projection.

## CLI examples

```powershell
.\matrixstudio-cli.exe --help
.\matrixstudio-cli.exe multiply --a A.csv --b B.tsv --output C.csv --format csv
.\matrixstudio-cli.exe rref --input A.csv --mode exact --steps --format json
.\matrixstudio-cli.exe solve --a A.csv --b B.csv --tolerance 1e-12 --report
.\matrixstudio-cli.exe random --rows 4 --columns 4 --min -5 --max 5 --seed 17
.\matrixstudio-cli.exe transpose --batch jobs.json --format tsv
.\matrixstudio-cli.exe scale --input A.csv --scalar "1/2pi"
.\matrixstudio-cli.exe inverse --input A.csv --mode exact --exact-format repeating
.\matrixstudio-cli.exe svd --input A.csv --format latex --latex-env pmatrix
.\matrixstudio-cli.exe inverse --input A.csv --mode exact --format latex --latex-document --output inverse.tex
.\matrixstudio-cli.exe rref --input A.csv --mode exact --steps --format latex --output rref-steps.tex
.\matrixstudio-cli.exe subspaces --input A.csv --mode exact --integer-basis
.\matrixstudio-cli.exe minor --input A.csv --mode exact --entry 1,2
.\matrixstudio-cli.exe cofactor-expansion --input A.csv --mode exact --expand column:2 --steps
.\matrixstudio-cli.exe char-poly --input A.csv --mode exact
.\matrixstudio-cli.exe eigen --input A.csv --mode exact --integer-basis --format json
.\matrixstudio-cli.exe quadratic-form --input A.csv --mode exact --steps
.\matrixstudio-cli.exe min-poly --input A.csv --mode exact
.\matrixstudio-cli.exe jordan --input A.csv --mode exact --steps --format latex --output jordan.tex
.\matrixstudio-cli.exe power-formula --input A.csv --mode exact
.\matrixstudio-cli.exe matrix-exp --input A.csv --output exp.csv --format csv
.\matrixstudio-cli.exe qr --input A.csv --mode exact --steps
.\matrixstudio-cli.exe least-squares --a A.csv --b b.csv --mode exact
.\matrixstudio-cli.exe orth-diag --input A.csv --mode exact --steps --format latex --output orth-diag.tex
.\matrixstudio-cli.exe ldlt --input A.csv --mode exact
.\matrixstudio-cli.exe rank --input k.csv --mode exact --steps
.\matrixstudio-cli.exe substitute --input k.csv --mode exact --scalar 1/2
.\matrixstudio-cli.exe inverse --input large.csv --max-dim 4000 --yes --output inverse.csv --format csv
```

`--scalar` accepts an expression; quote it, as in `--scalar "2pi"` or `--scalar "-1/3"`. For an invalid expression, a line of `^` under the error marks the characters at fault. `--exact-format fraction|repeating` (default `fraction`) affects only exact-mode TXT and LaTeX output and TXT reports; CSV, TSV, and JSON always use fractions. Matrix input files also take expressions and one parameter (see [Changes from v0.8.0](#changes-from-v080)). In JSON, a result with a parameter also has the fields `Parameters` and `Cases`; see the [compatibility policy](docs/COMPATIBILITY.md) (in Traditional Chinese).

`--format latex` writes a LaTeX snippet; for several outputs it writes them all in order, each named. `--latex-env bmatrix|pmatrix` (default `bmatrix`) chooses the matrix environment and `--latex-document` writes a complete document instead. Both are flags, not inferred from the file extension, and have no effect with other formats. `--report` or `--steps` with `--format latex` writes a complete report document (the same as the GUI's TEX report); `--steps` adds the calculation steps, as for TXT reports. `--latex-env` and `--exact-format repeating` apply. Reports cannot be CSV or TSV.

TXT output of `char-poly` adds the line `p(λ) = λ^3 - 6λ^2 + 10λ - 4` after the coefficients. The status of `eigen --mode exact` is `diagonalizable`, `diagonalizable-complex`, or `not-diagonalizable`, and `--integer-basis` scales the eigenvectors to integer vectors. Use TXT, JSON, or LaTeX for outputs with radicals; CSV and TSV write them as text too, but they cannot be read back as matrix input.

Subspace and basis operations take each column of A as one vector; for `span` and `coordinates`, B is the vector v (one column), and for `change-of-basis`, A and B are the bases B and C. `--integer-basis` applies in exact mode only. `minor` takes the position with `--entry I,J` (from 1, default `1,1`), `cofactor-expansion` the direction with `--expand row:I` or `--expand column:J` (default `row:1`), and for `cramer`, B is the right-hand side b (one column). Results with several outputs, such as `subspaces`, need TXT, JSON, or LaTeX.

**Large matrices (floating point)**: the CLI accepts up to 2,000 × 2,000 by default; `--max-dim N` changes this to N per axis and N × N cells (1 to 10,000). The GUI keeps its limits (2,000 per axis and 1,000,000 cells). Exact mode, the characteristic polynomial, cofactors, and subspaces keep their own limits. The CLI counts the rows and columns of the files, then estimates time and memory, and only then loads them: it asks first when the estimate exceeds 60 seconds or half of the available memory, and `--yes` skips the question. In a batch or with redirected input it cannot ask, so without `--yes` the job is not run and the exit code is 2 (the other jobs of a batch still run). Sizes the GUI also takes never ask without `--max-dim`. `--max-dim` and `--yes` always print the estimate. The estimate looks only at the size: a floating-point `matrix-exp` of a matrix with a large norm takes longer. Running out of memory gives a message and exit code 4.

`min-poly`, `jordan`, and `power-formula` need exact mode; in floating point they are refused with exit code 4 before any file is read. Most results of the five new operations have several outputs, so use TXT, JSON, or LaTeX; a floating-point `matrix-exp`, and an exact one of a nilpotent matrix, is a single matrix and can be CSV or TSV too.

Matrices can be imported from CSV, TSV, JSON array rows such as `[[1,"2/3"],[3,4]]`, or delimited plain text. Batch files contain up to 100 jobs, for example `[{"a":"A.csv","output":"A-transposed.tsv"}]`. Jobs share the operation and command-line settings. Relative paths are resolved from the batch file directory. Review paths before running manifests from other people. Output files are preserved by default and can be replaced using `--force`. Exit codes are 0 for success; 2 when the command line itself is wrong, such as an unknown option or `--precision abc` (or a large calculation that was not confirmed); 3 for I/O; 4 when the arguments are well formed but the calculation does not accept them, such as `--precision 99`, `--scalar abc`, not supported, or past a limit; and 130 for cancellation. They are defined in section 1.1 of the [compatibility policy](docs/COMPATIBILITY.md). A script that only wants to know whether the input was wrong should treat both 2 and 4 as failure. An inconsistent system is a valid mathematical result.

## Upgrading from 0.x

From v1.0 on, file formats, output, and the command line follow the [compatibility policy](docs/COMPATIBILITY.md): 1.x only adds and does not change what exists, and incompatible changes come only in 2.0. For what comes next, see the [roadmap](docs/ROADMAP.md). Both are in Traditional Chinese. Every change of every version is in the [changelog](CHANGELOG.md).

### Changes from v0.9.0

v1.0 adds no features. It corrects the outputs below; all other results, steps, and reports are unchanged.
- **Floating-point rounding noise is written as 0**: results of `eigen`, `svd`, `qr`, `orthogonalize`, and `ref`/`rref`, and the steps of floating-point elimination, no longer show values such as 1E-17 where the entry is 0. The rule and its threshold are in section 6 of the compatibility policy. A floating-point `-0` is always written as `0`.
- **Elimination steps leave out "÷ (1)"**: when the pivot is already 1, this step is no longer listed, so the steps after it have smaller numbers than in v0.9.0.
- **Range of floating-point determinants**: they overflow or underflow only when the true value is outside the range of doubles, and an underflow adds a warning. For example, diag(1E200, 1E200, 1E-300) gives `1E+100` (exit code 0) instead of a refusal (exit code 4). The cofactor operations and `cramer` follow the same rule; see section 7 of the compatibility policy.
- **Refusals for a matrix treated as singular at the tolerance** are reworded; they no longer say outright that the matrix is singular.
- **GUI export**: the first file type in the save dialog is "All supported formats"; a file name that already has a supported extension is used as typed, instead of becoming `x.csv.tex`.
- **GUI floating-point least squares** titles its result "Least-squares solution x̂", as exact mode does.
- The workspace format is unchanged: the same content is saved with the same version number as in v0.9.0, so v0.9.0 opens workspaces saved by v1.0.

### Changes from v0.8.0

- Workspaces that contain a parameter or use "Substitute a value" are saved as version 7, which v0.8.0 and earlier cannot open (they show "Unsupported workspace data."); other workspaces keep their earlier versions. Workspaces from v0.2.0 to v0.8.0 open in v0.9.0.
- Importing a matrix from a CSV, TSV, JSON, or plain-text file also takes expressions, and in exact mode one parameter. Files that v0.8.0 could import give the same matrix. In a text file separated by white space, an expression cannot contain spaces: `k + 1` would be three cells. Write `k+1`, or use CSV, TSV, or JSON.
- Importing CSV and TSV always removes the apostrophe that exporting puts in front of a cell; v0.8.0 did so for fractions only.
- Results, steps, and reports without a parameter are unchanged, except that a wrong sign in LaTeX step headings is fixed; see the [changelog](CHANGELOG.md).

### Changes from v0.7.0

- Workspaces with one of the three new operations (orthogonal diagonalization, LDLᵀ, projection matrix) or a new exact mode are saved as version 6, which v0.7.0 cannot open (it shows "Unsupported workspace data."); other workspaces keep their earlier versions. Workspaces from v0.2.0 to v0.7.0 open in v0.8.0.
- Floating-point least squares no longer warns that the relative residual exceeds the tolerance just because the system has no solution; it checks Aᵀ(b − Ax) = 0 within the tolerance instead. The solution is the same.
- Results, steps, and reports of the other existing operations are unchanged.

### Changes from v0.6.0

- Workspaces with a quadratic form, minimal polynomial, Jordan form, formula of Aᵏ, or matrix exponential are saved as version 5, which v0.6.0 cannot open (it shows "Unsupported workspace data."); other workspaces keep their earlier versions. Workspaces from v0.2.0 to v0.6.0 open in v0.7.0.
- The CLI's default limit in floating point rises from 1,000,000 cells to 2,000 × 2,000. Past 1,000,000 cells it asks first when the estimated time or memory is large; sizes v0.6.0 accepted never ask.
- Results, steps, and reports of the existing operations are unchanged.

### Changes from v0.5.0

- Eigendecomposition works in exact mode (v0.5.0 had floating point only); for its outputs, see [Characteristic polynomial and exact eigenvalues](#characteristic-polynomial-and-exact-eigenvalues). Floating-point output is the same as in v0.5.0.
- Workspaces with the characteristic polynomial or exact eigendecomposition are saved as version 4, which v0.5.0 cannot open (it shows "Unsupported workspace data."); other workspaces keep their earlier versions. Workspaces from v0.2.0 to v0.5.0 open in v0.6.0.

### Changes from v0.4.0

- The vector page is now "Vectors and vector spaces"; the page order and Ctrl+1 to Ctrl+9, Ctrl+0 are unchanged.
- Exact-mode LU no longer requires a square matrix; see [Conventions and caveats](#conventions-and-caveats) for its row swaps. Floating-point LU is unchanged.
- A workspace that uses a new operation is saved as version 3, which v0.4.0 cannot open; workspaces of the other operations are still saved as version 1 or 2. Workspaces from v0.2.0 to v0.4.0 all open in v0.5.0.

### Changes from v0.3.0

- The 3D transform page comes right after the 2D transform page, so the page shortcuts from Ctrl+6 move up by one: Ctrl+6 is 3D transform, and Ctrl+7 to Ctrl+9 are heatmap, history, and settings.
- About & licenses is now Ctrl+0. On the 2D transform plot and the heatmap, Ctrl+0 also opens About instead of resetting the view; 0 or Home alone still resets it.
- Exports list the file type used last first in the save dialog (matrices and reports share it). From v1.0 the first entry is "All supported formats", and the format used last is the default extension; see [Changes from v0.9.0](#changes-from-v090).

### Changes from v0.2.0

- Floating-point mode accepts fractions such as `1/3`. Exact mode also accepts scientific notation, and `1/2/3` is now 1/6 instead of an error. Every plain number v0.2.0 read keeps its value.
- Fill takes a single value only; `1,5` is rejected. Paste and fill accept expressions. Space-separated text splits `2 pi` into two cells; copies from Excel or from this app (tab-separated) are not affected.
- Importing a matrix from a CSV, TSV, JSON, or plain-text file also takes expressions since v0.9.0; see [Changes from v0.8.0](#changes-from-v080).
- Exporting an input matrix converts expressions to numbers in the current mode; plain numbers keep their text. If any cell cannot be evaluated, nothing is exported and the app moves to that cell.
- A workspace that contains expressions is saved as version 2, which v0.2.0 cannot open. A workspace whose content v0.2.0 could calculate in its saved mode is still saved as version 1 and opens in both versions.

## Numerical limits

- Floating-point matrices are limited to 2,000 entries per axis and 1,000,000 cells (2,000 × 2,000 by default in the CLI, adjustable with `--max-dim`; see [CLI examples](#cli-examples)). Algorithms that allocate intermediate square matrices such as full SVD have smaller practical axis bounds. Exact matrices are limited to 64 × 64 (32 × 32 for exact eigendecomposition, the minimal polynomial, the Jordan form, Aᵏ, eᴬ, QR, orthogonalization, Cholesky, SVD, and orthogonal diagonalization; 8 × 8 with a parameter, 6 × 6 for quadratic forms) and 16,384 bits per numerator or denominator.
- A cell holds at most 10,000 characters. An expression has at most 1,000 characters and at most 63 nested parentheses, and an exact-mode scientific exponent has a magnitude of at most 5,000. Repeating decimals are shown up to 100 digits.
- Floating-point LU and eigendecomposition require square matrices; exact LU takes m × n matrices. QR and SVD support rectangular matrices. Cholesky requires a symmetric positive-definite matrix. Eigenvalues and eigenvectors can be complex.
- Floating-point rank, pseudoinverse and solving use relative tolerance. Traced solves use elimination, so results near the tolerance boundary can depend on the method. Least squares returns the minimum-norm solution in both modes.
- Trace capture stops at 150 snapshots with up to 256 cells each. Cancel discards the result at once, but a library call already in progress finishes in the background, and a new calculation cannot start until it does.
- Matrix and workspace file I/O is limited to 32 MiB (in the CLI's floating-point mode the limit grows with the cell limit; JSON up to about 2 GiB). The GUI paginates previews, summarizes results above 100,000 cells, and supports copying or exporting the full result.

## Build

```powershell
dotnet restore MatrixStudio.sln --locked-mode
dotnet build MatrixStudio.sln -c Release -p:Platform=x64
dotnet test MatrixStudio.sln -c Release -p:Platform=x64
.\packaging\Build-Release.ps1 -OutputDirectory artifacts/local-rebuild
.\packaging\Build-Msi.ps1 -OutputDirectory artifacts/local-rebuild
```

Use .NET SDK 11.0.101 (`global.json` names 11.0.100 and allows later patches) with C# 15, F#, Windows App SDK 2.7.2, Math.NET Numerics 5.0.0 and MSTest. MSI builds require WiX 7.0.1 and the matching UI extension. `dotnet test` includes the format freeze tests and the comparison with the outputs in `tests/golden` (section 9 of the compatibility policy). Before it makes the ZIPs, `Build-Release.ps1` runs `packaging/Test-Notices.ps1`, which checks the third-party notices against the shipped .NET runtime, the SDK, and the NuGet packages, and stops on any difference. The candidate output contains `SHA256SUMS.txt`.

[Validation and known limits](docs/VALIDATION.md) · [Security review](docs/SECURITY-AUDIT.md) · [Third-party notices](THIRD-PARTY-NOTICES.txt) · [Changelog](CHANGELOG.md)

Project code is licensed under [MIT](LICENSE). Third-party components are distributed under their own terms. Read and agree to the applicable terms before using or redistributing bundled Microsoft components. [Third-party notices](THIRD-PARTY-NOTICES.txt)
