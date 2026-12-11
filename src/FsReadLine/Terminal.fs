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

/// Represents the terminal that a line is read from and drawn on.
type internal ITerminal =
  /// Gets the column of the cursor.
  abstract CursorLeft: int

  /// Gets the row of the cursor.
  abstract CursorTop: int

  /// Gets the number of columns.
  abstract BufferWidth: int

  /// Tells whether the input comes from a file or a pipe rather than from the
  /// keyboard.
  abstract IsInputRedirected: bool

  /// Reads a key without showing it.
  abstract ReadKey: unit -> ConsoleKeyInfo

  /// Reads a line from redirected input, or returns null at its end.
  abstract ReadLine: unit -> string

  /// Writes the string at the cursor.
  abstract Write: str: string -> unit

  /// Clears the screen and moves the cursor to the top left.
  abstract Clear: unit -> unit

  /// Moves the cursor to the given column and row.
  abstract SetCursorPosition: left: int * top: int -> unit

  /// Adds a handler of Ctrl+C, which takes the sender of the event and tells
  /// whether to keep the process running.
  abstract AddCancelKeyHandler: handler: (obj -> bool) -> unit

/// Represents the console of the process as a terminal.
type internal ConsoleTerminal() =
  interface ITerminal with
    member _.CursorLeft = Console.CursorLeft

    member _.CursorTop = Console.CursorTop

    member _.BufferWidth = Console.BufferWidth

    member _.IsInputRedirected = Console.IsInputRedirected

    member _.ReadKey() = Console.ReadKey(true)

    member _.ReadLine() = Console.In.ReadLine()

    member _.Write str = Console.Write str

    member _.Clear() = Console.Clear()

    member _.SetCursorPosition(left, top) = Console.SetCursorPosition(left, top)

    member _.AddCancelKeyHandler handler =
      Console.CancelKeyPress.AddHandler(fun sender args ->
        args.Cancel <- handler sender)

/// Holds the terminal that every line is read through. It is the console,
/// which the whole process shares, so a single one serves every reader; the
/// tests put a fake one in its place.
module internal Terminal =
  /// The terminal in use.
  let mutable current = ConsoleTerminal() :> ITerminal
