open System

module Simplex =

    type Tableau = {
        Data: double[,]
        Rows: int
        Cols: int
        VarNames: string[]
        RowNames: string[]
    }

    let printTableau (tableau: Tableau) =
        let colWidth = 10

        printfn ""
        printf "%-*s" colWidth ""
        for name in tableau.VarNames do
            printf "%*s " colWidth name
        printfn ""

        printfn "%s" (String.replicate ((colWidth+1) * (tableau.Cols+1)) "─")

        for i in 0 .. tableau.Rows - 1 do
            printf "%-*s" colWidth tableau.RowNames.[i]
            for j in 0 .. tableau.Cols - 1 do
                printf "%*.3f " colWidth tableau.Data.[i, j]
            printfn ""

        printfn "%s" (String.replicate ((colWidth+1) * (tableau.Cols+1)) "─")
        printfn ""

    let pivot (tableau: Tableau) (pivotRow: int) (pivotCol: int) =
        let newData = Array2D.copy tableau.Data
        let pivotElement = tableau.Data.[pivotRow, pivotCol]

        for j in 0 .. tableau.Cols - 1 do
            newData.[pivotRow, j] <- tableau.Data.[pivotRow, j] / pivotElement

        for i in 0 .. tableau.Rows - 1 do
            if i <> pivotRow then
                let factor = tableau.Data.[i, pivotCol]
                for j in 0 .. tableau.Cols - 1 do
                    newData.[i, j] <- tableau.Data.[i, j] - factor * newData.[pivotRow, j]

        let newRowNames = Array.copy tableau.RowNames
        newRowNames.[pivotRow] <- tableau.VarNames.[pivotCol]

        { tableau with Data = newData; RowNames = newRowNames }

    let findEnteringColumn (tableau: Tableau) =
        let lastRow = tableau.Rows - 1
        let mutable minVal = 0.0
        let mutable colIdx = -1
        for j in 0 .. tableau.Cols - 2 do
            let v = tableau.Data.[lastRow, j]
            if v < minVal then
                minVal <- v
                colIdx <- j
        colIdx

    let findLeavingRow (tableau: Tableau) (pivotCol: int) =
        let rhsCol = tableau.Cols - 1
        let mutable minRatio = Double.PositiveInfinity
        let mutable rowIdx = -1
        for i in 0 .. tableau.Rows - 2 do
            let entry = tableau.Data.[i, pivotCol]
            let rhs = tableau.Data.[i, rhsCol]
            if entry > 1e-9 then
                let ratio = rhs / entry
                if ratio < minRatio then
                    minRatio <- ratio
                    rowIdx <- i
        rowIdx

    let rec solve (tableau: Tableau) =
        printfn "Current Tableau:"
        printTableau tableau

        let pivotCol = findEnteringColumn tableau
        if pivotCol = -1 then
            printfn "Optimal solution reached."
            tableau
        else
            printfn "Entering Variable: %s" tableau.VarNames.[pivotCol]

            let pivotRow = findLeavingRow tableau pivotCol
            if pivotRow = -1 then
                failwith "Unbounded Solution."

            printfn "Leaving Variable: %s" tableau.RowNames.[pivotRow]
            printfn "Pivot Element: %f" tableau.Data.[pivotRow, pivotCol]

            let nextTableau = pivot tableau pivotRow pivotCol
            solve nextTableau

module ExcelLoader =
    open System.IO
    open ExcelDataReader
    open Simplex

    let loadTableauFromExcel (path: string) : Tableau =
        System.Text.Encoding.RegisterProvider(System.Text.CodePagesEncodingProvider.Instance)

        use stream = File.Open(path, FileMode.Open, FileAccess.Read)
        use reader = ExcelReaderFactory.CreateReader(stream)
        let dataset = reader.AsDataSet()
        let table = dataset.Tables.[0]

        let rows = table.Rows.Count
        let cols = table.Columns.Count

        if rows < 2 || cols < 2 then
            failwith "Excel file must have at least one header row and one data row."

        // Variable names: first row, columns 1..end
        let varNames =
            [| for j in 1 .. cols - 1 ->
                string table.Rows.[0].[j] |]

        // Row names: first column, rows 1..end
        let rowNames =
            [| for i in 1 .. rows - 1 ->
                string table.Rows.[i].[0] |]

        // Numeric data: rows 1..end, cols 1..end
        let data =
            Array2D.init (rows - 1) (cols - 1) (fun i j ->
                let v = table.Rows.[i + 1].[j + 1]
                match Double.TryParse(string v) with
                | true, num -> num
                | _ -> 0.0)

        {
            Data = data
            Rows = rows - 1
            Cols = cols - 1
            VarNames = varNames
            RowNames = rowNames
        }

[<EntryPoint>]
let main argv =
    let mutable running = true

    while running do
        printfn "---------------------------------------------"
        printfn "GULPS: Genuinely Useful Linear Program Solver"
        printfn "---------------------------------------------"
        printfn "Please select the type of problem you want to solve:"
        printfn "1. Maximization LP - Simplex Algorithm"
        printfn "   // NOTE: This option only works for any Linear Program (LP) with the following criteria:"
        printfn "   // All constraints are <="
        printfn "   // All variables are non-negative"
        printfn "   // Does not have >= or = constraints"
        printfn "   // Does not include artificial variables"
        printfn "2. (coming soon)"
        printfn "3. (coming soon)"
        printfn "4. (coming soon)"
        printfn "5. Quit"
        printfn "Press ESC at any time to exit."
        printf "Choose an option: "

        let keyInfo = Console.ReadKey(intercept = true)
        if keyInfo.Key = ConsoleKey.Escape then
            running <- false
        else
            let choice = keyInfo.KeyChar.ToString()

            match choice with
            | "1" ->
                let baseDir = AppContext.BaseDirectory
                let parent1 = System.IO.Directory.GetParent(baseDir).FullName
                let parent2 = System.IO.Directory.GetParent(parent1).FullName
                let parent3 = System.IO.Directory.GetParent(parent2).FullName
                let parent4 = System.IO.Directory.GetParent(parent3).FullName

                let path = System.IO.Path.Combine(parent4, "input.xlsx")

                printfn "\nLoading LP from: %s" path

                try
                    let tableau = ExcelLoader.loadTableauFromExcel path

                    printfn "\nRunning Simplex Solver...\n"
                    let finalTableau = Simplex.solve tableau

                    printfn "Final Tableau:"
                    Simplex.printTableau finalTableau

                    printfn "Optimal Value z = %f"
                        finalTableau.Data.[finalTableau.Rows - 1, finalTableau.Cols - 1]
                with
                | ex ->
                    printfn "\nError: %s" ex.Message

                printfn "\nPress ENTER to return to menu."
                Console.ReadLine() |> ignore

            | "2" ->
                printfn "\nComing soon.\n"
                printfn "Press ENTER to return to menu."
                Console.ReadLine() |> ignore

            | "3" ->
                printfn "\nComing soon.\n"
                printfn "Press ENTER to return to menu."
                Console.ReadLine() |> ignore

            | "4" ->
                printfn "\nComing soon.\n"
                printfn "Press ENTER to return to menu."
                Console.ReadLine() |> ignore

            | "5" ->
                running <- false

            | _ ->
                printfn "\nInvalid option.\n"

    0
