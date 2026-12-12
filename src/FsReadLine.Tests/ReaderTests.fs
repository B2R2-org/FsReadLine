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

module B2R2.FsReadLine.Tests.Reader

open Microsoft.VisualStudio.TestTools.UnitTesting
open B2R2.FsReadLine
open B2R2.FsReadLine.Tests.Keys

[<TestClass>]
type ReaderTests() =

  [<TestMethod>]
  member _.``ReadLine shows the prompt before the line``() =
    let term, reader = typed "ab" @ [ enterKey ] |> Session.start 40 []
    reader.ReadLine() |> ignore
    Assert.AreEqual<string list>([ "> ab" ], term.Screen)

  [<TestMethod>]
  member _.``A line wider than the terminal wraps``() =
    let term, reader =
      typed "abcdefghijkl" @ [ homeKey ] @ typed "X" @ [ enterKey ]
      |> Session.start 10 []
    Assert.AreEqual<string>("Xabcdefghijkl", reader.ReadLine())
    Assert.AreEqual<string list>([ "> Xabcdefg"; "hijkl" ], term.Screen)

  [<TestMethod>]
  member _.``Enter in a wrapped line leaves what follows below the line``() =
    let term, reader =
      typed "abcdefghijkl" @ [ homeKey; enterKey ] |> Session.start 10 []
    reader.ReadLine() |> ignore
    (term :> ITerminal).Write "out"
    Assert.AreEqual<string list>([ "> abcdefgh"; "ijkl"; "out" ], term.Screen)

  [<TestMethod>]
  member _.``ReadLine reads redirected input line by line``() =
    let _, reader = Session.startRedirected [ "a"; " "; "b" ]
    let lines = List.init 4 (fun _ -> reader.ReadLine())
    Assert.AreEqual<string list>([ "a"; ""; "b"; null ], lines)

  [<TestMethod>]
  member _.``ReadLine shows no prompt for redirected input``() =
    let term, reader = Session.startRedirected [ "a" ]
    reader.ReadLine() |> ignore
    Assert.AreEqual<string list>([], term.Screen)

  [<TestMethod>]
  member _.``Prompt changes the prompt of the next line``() =
    let term, reader =
      typed "a" @ [ enterKey ] @ typed "b" @ [ enterKey ] |> Session.start 40 []
    reader.ReadLine() |> ignore
    reader.Prompt <- "$ "
    reader.ReadLine() |> ignore
    Assert.AreEqual<string>("$ ", reader.Prompt)
    Assert.AreEqual<string list>([ "> a"; "$ b" ], term.Screen)

  [<TestMethod>]
  member _.``Ctrl+D on an empty line ends the input``() =
    let term, reader =
      typed "a" @ [ backspaceKey; ctrl 'd' ] |> Session.start 40 []
    Assert.IsNull(reader.ReadLine())
    (term :> ITerminal).Write "out"
    Assert.AreEqual<string list>([ ">"; "out" ], term.Screen)

  [<TestMethod>]
  member _.``ReadLine hands the line to OnReadLine``() =
    let lines = ResizeArray<string>()
    let callback =
      { new ICallback with
          member _.OnReadLine line = lines.Add line

          member _.OnTabComplete(_, _, _) = ()

          member _.OnClearScreen _ = () }
    let _, reader =
      typed "hi" @ [ enterKey ] |> Session.startWith 40 [] callback
    reader.ReadLine() |> ignore
    Assert.AreEqual<string list>([ "hi" ], List.ofSeq lines)

  [<TestMethod>]
  member _.``Ctrl+C drops the line and shows the prompt again``() =
    let term, reader =
      typed "abc" @ [ ctrl 'c' ] @ typed "xy" @ [ enterKey ]
      |> Session.start 40 []
    reader.SetCancelKeyHandler(fun () -> true)
    Assert.AreEqual<string>("xy", reader.ReadLine())
    Assert.AreEqual<string list>([ "> abc"; "> xy" ], term.Screen)

  [<TestMethod>]
  member _.``SetCancelKeyHandler replaces the handler set before``() =
    let calls = ResizeArray<string>()
    let handler name () =
      calls.Add name
      true
    let term, reader =
      typed "abc" @ [ ctrl 'c' ] @ typed "xy" @ [ enterKey ]
      |> Session.start 40 []
    reader.SetCancelKeyHandler(handler "first")
    reader.SetCancelKeyHandler(handler "second")
    Assert.AreEqual<string>("xy", reader.ReadLine())
    Assert.AreEqual<string list>([ "second" ], List.ofSeq calls)
    Assert.AreEqual<string list>([ "> abc"; "> xy" ], term.Screen)

  [<TestMethod>]
  member _.``Ctrl+L clears the screen and keeps the line``() =
    let term, reader =
      typed "one" @ [ enterKey ] @ typed "ab" @ [ ctrl 'l' ] @ typed "c"
      @ [ enterKey ]
      |> Session.start 40 []
    reader.ReadLine() |> ignore
    Assert.AreEqual<string>("abc", reader.ReadLine())
    Assert.AreEqual<string list>([ "> abc" ], term.Screen)
