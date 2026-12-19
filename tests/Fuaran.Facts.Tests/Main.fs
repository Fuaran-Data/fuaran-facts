module Fuaran.Facts.Tests.Main

open Expecto

let private allTests =
    testList "Fuaran.Facts" [
        Tests.all
        ModelledFactTests.tests
        FactTrustTests.tests
        ClaimTests.oracleTests
        ClaimTests.claimUnitAndPackTests
        ClaimLadder.tests
    ]

[<EntryPoint>]
let main argv =
    match List.ofArray argv with
    | "--filter" :: hint :: rest ->
        let selected =
            Test.filter "." (fun parts -> (String.concat "." parts).Contains hint) allTests

        let count = Test.toTestCodeList selected |> Seq.length

        if count = 0 then
            eprintfn "the filter %A selects no test; a host step that runs nothing cannot pass" hint
            2
        else
            printfn "filter %A selects %d test(s)" hint count
            runTestsWithCLIArgs [] (Array.ofList rest) selected
    | _ -> runTestsWithCLIArgs [] argv allTests
