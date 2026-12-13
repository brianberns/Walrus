module Csv

open System
open Xunit
open Walrus

/// https://theeventscalendar.com/knowledgebase/csv-file-examples-for-importing/
let events = Table.loadCsvFile "CSV-file-for-example.csv"

[<Fact>]
let ``Start date`` () =
    let column =
        Table.getColumn<DateOnly> "EVENT START DATE" events
    let expected = DateOnly.Parse("6/25/2022")
    let actual = column.Values[0]
    Assert.Equal(expected, actual)

[<Fact>]
let ``Start time`` () =
    let column =
        Table.tryGetColumn<TimeOnly> "EVENT START TIME" events
    let expected = TimeOnly.Parse("3:30pm") |> Some
    let actual = column.Values[0]
    Assert.Equal(expected, actual)
    Assert.Equal(None, column.Values[3])

[<Fact>]
let ``Parsing ignores current culture`` () =
    let saved = Globalization.CultureInfo.CurrentCulture
    try
        Globalization.CultureInfo.CurrentCulture <-
            Globalization.CultureInfo("de-DE")
        let table =
            Table.loadCsvString "Num,Date,Text\n1.5,01/02/2020,2.5\n"
        Assert.Equal(1.5, (Table.getColumn<float> "Num" table).Values[0])
        Assert.Equal(
            DateOnly(2020, 1, 2),
            (Table.getColumn<DateOnly> "Date" table).Values[0])
        let text = [ [ box "2.5" ] ] |> Table.ofRows [ "Text" ]
        Assert.Equal(2.5, text?Text.Values[0])
    finally
        Globalization.CultureInfo.CurrentCulture <- saved

[<Fact>]
let ``All day event`` () =
    let column =
        Table.getColumn<bool> "ALL DAY EVENT" events
    Assert.False(column.Values[0])
    Assert.True(column.Values[3])
