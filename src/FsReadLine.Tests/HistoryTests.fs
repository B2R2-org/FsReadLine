(*
  B2R2.FsReadLine - a GNU readline implementation in F#.

  Copyright (c) SoftSec Lab. @ KAIST, since 2016

  Permission is hereby granted, free of charge, to any person obtaining a copy
  of this software and associated documentation files (the "Software"), to deal
  in the Software without restriction, including without limitation the rights
  to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
  copies of the Software, and to permit persons to whom the Software is
  furnished to do so, subject to the following conditions:

  The above copyright notice and this permission notice shall be included in all
  copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
  OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
  SOFTWARE.
*)

module B2R2.FsReadLine.Tests.History

open Microsoft.VisualStudio.TestTools.UnitTesting
open B2R2.FsReadLine.Tests.Keys

let private lines (texts: string list) =
  texts |> List.collect (fun text -> typed text @ [ enterKey ])

let private assertRead (expected: string list) keys =
  let _, reader = Session.start 40 [] keys
  let read = List.init expected.Length (fun _ -> reader.ReadLine())
  Assert.AreEqual<string list>(expected, read)

[<TestClass>]
type HistoryTests() =

  [<TestMethod>]
  member _.``Up recalls the last line``() =
    lines [ "a"; "b" ] @ [ upKey; enterKey ] |> assertRead [ "a"; "b"; "b" ]

  [<TestMethod>]
  member _.``Up again recalls the line before``() =
    lines [ "a"; "b" ] @ [ upKey; upKey; enterKey ]
    |> assertRead [ "a"; "b"; "a" ]

  [<TestMethod>]
  member _.``Up stays at the oldest line``() =
    lines [ "a" ] @ [ upKey; upKey; enterKey ] |> assertRead [ "a"; "a" ]

  [<TestMethod>]
  member _.``Down goes back to a newer line``() =
    lines [ "a"; "b" ] @ [ upKey; upKey; downKey; enterKey ]
    |> assertRead [ "a"; "b"; "b" ]

  [<TestMethod>]
  member _.``Down past the newest line leaves the line empty``() =
    lines [ "a" ] @ [ upKey; downKey; enterKey ] |> assertRead [ "a"; "" ]

  [<TestMethod>]
  member _.``Ctrl+P and Ctrl+N move like Up and Down``() =
    lines [ "a"; "b" ] @ [ ctrl 'p'; ctrl 'p'; ctrl 'n'; enterKey ]
    |> assertRead [ "a"; "b"; "b" ]

  [<TestMethod>]
  member _.``Up after a recalled line runs starts from the newest line``() =
    lines [ "a"; "b"; "c" ] @ [ upKey; upKey; enterKey; upKey; upKey; enterKey ]
    |> assertRead [ "a"; "b"; "c"; "b"; "c" ]

  [<TestMethod>]
  member _.``Down after a recalled line runs finds nothing newer``() =
    lines [ "a"; "b" ] @ [ upKey; upKey; enterKey; downKey; enterKey ]
    |> assertRead [ "a"; "b"; "a"; "" ]

  [<TestMethod>]
  member _.``Up after a blank line starts from the newest line``() =
    lines [ "a"; "b" ] @ [ upKey; ctrl 'u'; enterKey; upKey; enterKey ]
    |> assertRead [ "a"; "b"; ""; "b" ]

  [<TestMethod>]
  member _.``Blank lines stay out of the history``() =
    lines [ "a"; " " ] @ [ upKey; enterKey ] |> assertRead [ "a"; ""; "a" ]
