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

namespace B2R2.FsReadLine

open System

/// Represents the commands that Tab completes.
type internal TabCompletion
  /// <summary>
  /// Creates the completion of the given commands.
  /// </summary>
  /// <param name="cmds">The commands; empty and null ones are left out.</param>
  (cmds: seq<string>) =
  let cmds =
    cmds
    |> Seq.filter (String.IsNullOrEmpty >> not)
    |> Seq.toArray

  let cmdFilter input cmd =
    if String.length input >= String.length cmd then false
    else cmd.StartsWith(input, StringComparison.Ordinal)

  /// <summary>
  /// Finds the commands that start with the input and are longer than it.
  /// </summary>
  /// <param name="input">The line to complete.</param>
  /// <returns>The commands found, in the order given, or none for an empty
  /// input.</returns>
  member _.Candidates input =
    if String.length input = 0 then
      [||]
    else
      cmds |> Array.filter (cmdFilter input)
