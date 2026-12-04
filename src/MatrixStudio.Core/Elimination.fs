namespace MatrixStudio.Core

open System
open System.Threading

module internal Elimination =
    let augment (a: 'T[,]) (b: 'T[,]) =
        let rows, columns = a.GetLength 0, a.GetLength 1
        if b.GetLength 0 <> rows then Limits.fail "A and B must have the same number of rows."
        let width = columns + b.GetLength 1
        Array2D.init rows width (fun r c -> if c < columns then a[r,c] else b[r,c-columns])

    let slice rowCount columnStart columnCount (a: 'T[,]) =
        Array2D.init rowCount columnCount (fun r c -> a[r,c+columnStart])

    let reduce (field: Field<'T>) (trace: Trace<'T>) reduced cutoff coefficientColumns (input: 'T[,]) =
        let a = Array2D.copy input
        let rows, columns = a.GetLength 0, a.GetLength 1
        let pivots = ResizeArray<int>()
        let mutable pivotRow = 0
        let mutable swaps = 0
        trace.Record("Start", a)
        for c in 0 .. coefficientColumns - 1 do
            trace.Token.ThrowIfCancellationRequested()
            if pivotRow < rows then
                let mutable candidate = pivotRow
                for r in pivotRow + 1 .. rows - 1 do
                    if field.Score a[r,c] > field.Score a[candidate,c] then candidate <- r
                if field.Score a[candidate,c] > cutoff then
                    if candidate <> pivotRow then
                        for j in 0 .. columns - 1 do
                            let previous = a[pivotRow,j]
                            a[pivotRow,j] <- a[candidate,j]
                            a[candidate,j] <- previous
                        swaps <- swaps + 1
                        trace.Record($"R{pivotRow+1} ↔ R{candidate+1}", a)
                    let pivot = a[pivotRow,c]
                    if reduced then
                        for j in 0 .. columns - 1 do
                            a[pivotRow,j] <- field.Divide a[pivotRow,j] pivot
                        if trace.CanRecord then trace.Record($"R{pivotRow+1} ÷ ({field.Format pivot})", a)
                    let start = if reduced then 0 else pivotRow + 1
                    for r in start .. rows - 1 do
                        if r <> pivotRow && field.Score a[r,c] > 0.0 then
                            let factor = if reduced then a[r,c] else field.Divide a[r,c] pivot
                            for j in 0 .. columns - 1 do
                                a[r,j] <- field.Subtract a[r,j] (field.Multiply factor a[pivotRow,j])
                            a[r,c] <- field.Zero
                            if trace.CanRecord then trace.Record($"R{r+1} ← R{r+1} − ({field.Format factor}) × R{pivotRow+1}", a)
                    pivots.Add(c)
                    pivotRow <- pivotRow + 1
        a, pivots.ToArray(), swaps

    let identity field order =
        Array2D.init order order (fun r c -> if r = c then field.One else field.Zero)

    let solutions field (reduced: 'T[,]) (pivots: int array) columns rhsCount =
        let particular = Array2D.create columns rhsCount field.Zero
        for r in 0 .. pivots.Length - 1 do
            for j in 0 .. rhsCount - 1 do
                particular[pivots[r],j] <- reduced[r,columns+j]
        let free = [| 0 .. columns - 1 |] |> Array.filter (fun c -> not (Array.contains c pivots))
        let basis = Array2D.create columns free.Length field.Zero
        for j in 0 .. free.Length - 1 do
            basis[free[j],j] <- field.One
            for r in 0 .. pivots.Length - 1 do
                basis[pivots[r],j] <- field.Subtract field.Zero reduced[r,free[j]]
        particular, basis

    let exact (request: CalculationRequest) (token: CancellationToken) =
        let field: Field<Rational> =
            { Zero = Rational.Zero; One = Rational.One
              Add = fun a b -> Rational.Add(a,b)
              Subtract = fun a b -> Rational.Subtract(a,b)
              Multiply = fun a b -> Rational.Multiply(a,b)
              Divide = fun a b -> Rational.Divide(a,b)
              Score = fun a -> if a.IsZero then 0.0 else 1.0
              Format = string; Pretty = string }
        let trace = Trace(field, request.ShowSteps, token)
        let output name = Limits.output name field.Format field.Pretty
        let result status outputs = CalculationResult(outputs, trace.Steps, status, Nullable(), trace.Warnings)
        let a = lazy (Expression.readExact "A" token request.A)
        let b = lazy (Expression.readExact "B" token request.B)
        let binary operation =
            let x, y = a.Value, b.Value
            if x.GetLength 0 <> y.GetLength 0 || x.GetLength 1 <> y.GetLength 1 then Limits.fail "Matrix dimensions must match."
            trace.Record("A", x)
            trace.Record("B", y)
            let data = Array2D.mapi (fun r c v -> operation v y[r,c]) x
            trace.Record("Result", data)
            data
        let multiply (x: Rational[,]) (y: Rational[,]) =
            if x.GetLength 1 <> y.GetLength 0 then Limits.fail "A columns must equal B rows."
            let data = Array2D.create (x.GetLength 0) (y.GetLength 1) Rational.Zero
            for r in 0 .. x.GetLength 0 - 1 do
                token.ThrowIfCancellationRequested()
                for c in 0 .. y.GetLength 1 - 1 do
                    let mutable sum = Rational.Zero
                    for k in 0 .. x.GetLength 1 - 1 do
                        sum <- field.Add sum (field.Multiply x[r,k] y[k,c])
                    data[r,c] <- sum
                    if trace.CanRecord && data.Length <= 256 then
                        trace.Record($"C[{r+1},{c+1}] ← A row {r+1} · B column {c+1}", data)
            if request.ShowSteps && data.Length > 256 then trace.Record("Result", data)
            data
        let invert (x: Rational[,]) =
            let n = x.GetLength 0
            Limits.square n (x.GetLength 1)
            let reduced, pivot, _ = reduce field trace true 0.0 n (augment x (identity field n))
            if pivot.Length <> n then Limits.fail "The matrix is singular."
            slice n n n reduced
        let scalar value = result "" [| output "result" (array2D [[value]]) |]
        let matrix value = result "" [| output "result" value |]
        match request.Operation with
        | "add" -> binary field.Add |> matrix
        | "subtract" -> binary field.Subtract |> matrix
        | "hadamard" -> binary field.Multiply |> matrix
        | "multiply" -> multiply a.Value b.Value |> matrix
        | "scale" | "divide" ->
            let factor = Expression.scalarExact request.Scalar
            if request.Operation = "divide" && factor.IsZero then Limits.fail "Cannot divide by zero."
            let apply v = if request.Operation = "scale" then field.Multiply v factor else field.Divide v factor
            Array2D.map apply a.Value |> matrix
        | "transpose" -> Array2D.init (a.Value.GetLength 1) (a.Value.GetLength 0) (fun r c -> a.Value[c,r]) |> matrix
        | "inverse" -> invert a.Value |> matrix
        | "power" ->
            let n = a.Value.GetLength 0
            Limits.square n (a.Value.GetLength 1)
            let rec power (factor: Rational[,]) exp (acc: Rational[,]) =
                if exp = 0L then acc
                else
                    let next = if exp % 2L = 1L then multiply acc factor else acc
                    if exp = 1L then next else power (multiply factor factor) (exp / 2L) next
            let factor = if request.Exponent < 0 then invert a.Value else a.Value
            power factor (abs (int64 request.Exponent)) (identity field n) |> matrix
        | "trace" ->
            let n = a.Value.GetLength 0
            Limits.square n (a.Value.GetLength 1)
            [0 .. n-1] |> List.fold (fun sum i -> field.Add sum a.Value[i,i]) Rational.Zero |> scalar
        | "ref" | "gaussian" | "rref" | "gauss-jordan" | "rank" | "determinant" ->
            let x = a.Value
            let n = x.GetLength 1
            if request.Operation = "determinant" then Limits.square (x.GetLength 0) n
            let reduced = request.Operation = "rref" || request.Operation = "gauss-jordan"
            let m, pivots, swaps = reduce field trace reduced 0.0 n x
            match request.Operation with
            | "rank" -> scalar (Rational.Create(bigint pivots.Length, 1I))
            | "determinant" when pivots.Length <> n -> scalar Rational.Zero
            | "determinant" ->
                let sign = Rational.Create((if swaps % 2 = 0 then 1I else -1I), 1I)
                [0 .. n-1] |> List.fold (fun product i -> field.Multiply product m[i,i]) sign |> scalar
            | _ -> matrix m
        | "solve" ->
            let x, y = a.Value, b.Value
            let columns = x.GetLength 1
            let m, pivots, _ = reduce field trace true 0.0 columns (augment x y)
            let inconsistent =
                seq { for r in pivots.Length .. m.GetLength 0 - 1 do
                          for c in columns .. m.GetLength 1 - 1 -> not m[r,c].IsZero }
                |> Seq.exists id
            if inconsistent then result "inconsistent" [||]
            else
                let particular, basis = solutions field m pivots columns (y.GetLength 1)
                if basis.GetLength 1 = 0 then result "unique" [| output "solution" particular |]
                else result "infinite" [| output "solution" particular; output "null-space" basis |]
        | _ -> Limits.fail "This operation is unavailable in exact mode."
