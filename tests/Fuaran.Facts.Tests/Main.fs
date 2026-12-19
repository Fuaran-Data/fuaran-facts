module Fuaran.Facts.Tests.Main

open Expecto

[<EntryPoint>]
let main argv =
    runTestsWithCLIArgs [] argv (testList "Fuaran.Facts" [ Tests.all; ModelledFactTests.tests; FactTrustTests.tests ])
