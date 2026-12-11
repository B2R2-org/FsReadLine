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

module B2R2.FsReadLine.Tests.Edit

open System
open Microsoft.VisualStudio.TestTools.UnitTesting
open B2R2.FsReadLine.Tests.Keys

let private assertRead expected keys =
  let _, reader = Session.start 40 [] (keys @ [ enterKey ])
  Assert.AreEqual<string>(expected, reader.ReadLine())

[<TestClass>]
type EditTests() =

  [<TestMethod>]
  member _.``ReadLine returns the typed line``() =
    typed "hello" |> assertRead "hello"

  [<TestMethod>]
  member _.``ReadLine returns a blank line as an empty one``() =
    typed "  " |> assertRead ""

  [<TestMethod>]
  member _.``Backspace removes the character before the cursor``() =
    typed "abc" @ [ backspaceKey ] |> assertRead "ab"

  [<TestMethod>]
  member _.``Delete removes the character at the cursor``() =
    typed "abc" @ [ homeKey; deleteKey ] |> assertRead "bc"

  [<TestMethod>]
  member _.``Ctrl+D removes the character at the cursor``() =
    typed "abc" @ [ homeKey; ctrl 'd' ] |> assertRead "bc"

  [<TestMethod>]
  member _.``A character typed in the middle goes in at the cursor``() =
    typed "ac" @ [ leftKey ] @ typed "b" |> assertRead "abc"

  [<TestMethod>]
  member _.``Home and End move to the ends of the line``() =
    typed "bc" @ [ homeKey ] @ typed "a" @ [ endKey ] @ typed "d"
    |> assertRead "abcd"

  [<TestMethod>]
  member _.``Ctrl+A and Ctrl+E move to the ends of the line``() =
    typed "bc" @ [ ctrl 'a' ] @ typed "a" @ [ ctrl 'e' ] @ typed "d"
    |> assertRead "abcd"

  [<TestMethod>]
  member _.``Ctrl+B and Ctrl+F move by a character``() =
    typed "abd" @ [ ctrl 'b'; ctrl 'b'; ctrl 'f' ] @ typed "c"
    |> assertRead "abcd"

  [<TestMethod>]
  member _.``Right moves by a character``() =
    typed "acd" @ [ homeKey; rightKey ] @ typed "b" |> assertRead "abcd"

  [<TestMethod>]
  member _.``Ctrl+W removes the word before the cursor``() =
    typed "git add" @ [ ctrl 'w' ] |> assertRead "git "

  [<TestMethod>]
  member _.``Ctrl+Backspace removes the word before the cursor``() =
    typed "git add" @ [ ctrlKey ConsoleKey.Backspace ] |> assertRead "git "

  [<TestMethod>]
  member _.``Ctrl+U removes the line before the cursor``() =
    typed "abc def" @ [ leftKey; leftKey; leftKey; ctrl 'u' ]
    |> assertRead "def"

  [<TestMethod>]
  member _.``Ctrl+K removes the line from the cursor``() =
    typed "abc def" @ [ homeKey; rightKey; rightKey; rightKey; ctrl 'k' ]
    |> assertRead "abc"

  [<TestMethod>]
  member _.``Ctrl+Left moves to the start of the word``() =
    typed "abc def" @ [ ctrlKey ConsoleKey.LeftArrow ] @ typed "X"
    |> assertRead "abc Xdef"

  [<TestMethod>]
  member _.``Ctrl+Right moves to the start of the next word``() =
    typed "abc def" @ [ homeKey; ctrlKey ConsoleKey.RightArrow ] @ typed "X"
    |> assertRead "abc Xdef"

  [<TestMethod>]
  member _.``Keys bound to nothing leave the line as it is``() =
    let unbound =
      [ key ConsoleKey.F1; key ConsoleKey.Insert; key ConsoleKey.PageDown ]
    typed "ab" @ unbound @ [ ctrl 'g' ] @ typed "c" |> assertRead "abc"

  [<TestMethod>]
  member _.``Escape leaves the line as it is``() =
    typed "ab" @ [ escapeKey ] @ typed "c" |> assertRead "abc"
