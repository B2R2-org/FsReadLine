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

module B2R2.FsReadLine.Tests.Completion

open Microsoft.VisualStudio.TestTools.UnitTesting
open B2R2.FsReadLine
open B2R2.FsReadLine.Tests.Keys

let private cmds = [ "help"; "hello"; "world" ]

let private recordCompletions () =
  let log = ResizeArray<string[]>()
  let callback =
    { new ICallback with
        member _.OnReadLine _ = ()

        member _.OnTabComplete(_, _, candidates) = log.Add candidates

        member _.OnClearScreen _ = () }
  callback, log

(* Types the input and Tab, and returns the line read along with the
   candidates handed to OnTabComplete. *)
let private complete cmds input =
  let callback, log = recordCompletions ()
  let _, reader =
    typed input @ [ tabKey; enterKey ] |> Session.startWith 40 cmds callback
  let line = reader.ReadLine()
  line, List.ofArray (Seq.exactlyOne log)

[<TestClass>]
type CompletionTests() =

  [<TestMethod>]
  member _.``Tab completes the only candidate``() =
    let line, candidates = complete cmds "wo"
    Assert.AreEqual<string>("world", line)
    Assert.AreEqual<string list>([ "world" ], candidates)

  [<TestMethod>]
  member _.``Tab completes the commands of any sequence``() =
    let _, reader =
      typed "wo" @ [ tabKey; enterKey ] |> Session.start 40 [| "world" |]
    Assert.AreEqual<string>("world", reader.ReadLine())

  [<TestMethod>]
  member _.``Tab keeps the input when several commands match``() =
    let line, candidates = complete cmds "he"
    Assert.AreEqual<string>("he", line)
    Assert.AreEqual<string list>([ "hello"; "help" ], List.sort candidates)

  [<TestMethod>]
  member _.``Tab offers the candidates in the order of the commands``() =
    let _, candidates = complete [ "help"; "hello"; "hex" ] "he"
    Assert.AreEqual<string list>([ "help"; "hello"; "hex" ], candidates)

  [<TestMethod>]
  member _.``Tab keeps the input when no command matches``() =
    let line, candidates = complete cmds "x"
    Assert.AreEqual<string>("x", line)
    Assert.AreEqual<string list>([], candidates)

  [<TestMethod>]
  member _.``Tab matches the input character by character``() =
    (* A culture-aware comparison would ignore the soft hyphen in front and
       take the input for the start of help. *)
    let line, candidates = complete [ "help" ] "\u00ADhe"
    Assert.AreEqual<string>("\u00ADhe", line)
    Assert.AreEqual<string list>([], candidates)

  [<TestMethod>]
  member _.``Tab leaves out the command that the input spells``() =
    let line, _ = complete [ "git"; "git add" ] "git"
    Assert.AreEqual<string>("git add", line)

  [<TestMethod>]
  member _.``Tab leaves out empty and null commands``() =
    let line, candidates = complete [ ""; null; "help" ] "he"
    Assert.AreEqual<string>("help", line)
    Assert.AreEqual<string list>([ "help" ], candidates)

  [<TestMethod>]
  member _.``The default callback lists the candidates under the line``() =
    let term, reader =
      typed "he" @ [ tabKey; enterKey ] |> Session.start 40 cmds
    reader.ReadLine() |> ignore
    let screen = term.Screen
    Assert.AreEqual<string list>([ "help"; "hello" ], screen[1..2])
    Assert.AreEqual<string>("> he", List.last screen)
