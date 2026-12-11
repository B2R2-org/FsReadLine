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

namespace B2R2.FsReadLine.Tests

open System
open System.Collections.Generic
open B2R2.FsReadLine

/// Represents a terminal of the given width that reads the given keys, or the
/// given lines when its input is redirected. It keeps what is written on rows
/// that wrap at the last column, and on Ctrl+C runs the handlers in place of
/// returning the key, as the console does.
type internal FakeTerminal(width, keys: ConsoleKeyInfo list, input) =
  let rows = List<char[]>()

  let keys = Queue<ConsoleKeyInfo>(keys)

  let input = input |> Option.map (fun (lines: string list) -> Queue lines)

  let handlers = List<obj -> bool>()

  let mutable left = 0

  let mutable top = 0

  let put (ch: char) =
    while rows.Count <= top do rows.Add(Array.create width ' ')
    rows[top][left] <- ch
    if left = width - 1 then
      left <- 0
      top <- top + 1
    else
      left <- left + 1

  let write (ch: char) =
    match ch with
    | '\n' ->
      left <- 0
      top <- top + 1
    | '\r' ->
      left <- 0
    | _ ->
      put ch

  let isCtrlC (key: ConsoleKeyInfo) =
    key.Key = ConsoleKey.C && key.Modifiers = ConsoleModifiers.Control

  (* The console runs every handler, and the last one decides whether the
     process goes on; without any, Ctrl+C ends the process. *)
  let cancel () =
    let keepsRunning = handlers |> Seq.map (fun h -> h null) |> List.ofSeq
    match List.tryLast keepsRunning with
    | Some true -> ()
    | _ -> failwith "Ctrl+C ends the process"

  let rec readKey () =
    if Option.isSome input then
      raise <| InvalidOperationException "Cannot read keys from a redirect"
    elif keys.Count = 0 then
      failwith "No key is left to read"
    else
      let key = keys.Dequeue()
      if isCtrlC key then
        cancel ()
        readKey ()
      else
        key

  let readLine () =
    match input with
    | Some lines when lines.Count > 0 -> lines.Dequeue()
    | Some _ -> null
    | None -> failwith "The input is not redirected"

  /// Gets the rows on the screen, without trailing blanks.
  member _.Screen with get() =
    rows |> Seq.map (fun row -> String(row).TrimEnd()) |> List.ofSeq

  interface ITerminal with
    member _.CursorLeft = left

    member _.CursorTop = top

    member _.BufferWidth = width

    member _.IsInputRedirected = Option.isSome input

    member _.ReadKey() = readKey ()

    member _.ReadLine() = readLine ()

    member _.Write str = String.iter write str

    member _.Clear() =
      rows.Clear()
      left <- 0
      top <- 0

    member _.SetCursorPosition(l, t) =
      if l < 0 || l >= width || t < 0 then
        raise <| ArgumentOutOfRangeException(nameof l)
      else
        left <- l
        top <- t

    member _.AddCancelKeyHandler handler = handlers.Add handler

/// Makes the keys that the tests press.
module internal Keys =

  let private keyOf (ch: char) =
    if ch >= 'a' && ch <= 'z' then
      enum<ConsoleKey> (int ConsoleKey.A + int ch - int 'a')
    elif ch >= 'A' && ch <= 'Z' then
      enum<ConsoleKey> (int ConsoleKey.A + int ch - int 'A')
    elif ch >= '0' && ch <= '9' then
      enum<ConsoleKey> (int ConsoleKey.D0 + int ch - int '0')
    elif ch = ' ' then
      ConsoleKey.Spacebar
    else
      enum<ConsoleKey> 0

  let private plain ch key = ConsoleKeyInfo(ch, key, false, false, false)

  let private typedKey ch =
    ConsoleKeyInfo(ch, keyOf ch, Char.IsUpper ch, false, false)

  /// Gets the keys that type the text.
  let typed (text: string) = [ for ch in text -> typedKey ch ]

  /// Gets the given letter pressed along with Ctrl.
  let ctrl (letter: char) =
    let ch = char (int letter - int 'a' + 1)
    ConsoleKeyInfo(ch, keyOf letter, false, false, true)

  /// Gets the given key that types no character.
  let key (k: ConsoleKey) = plain '\000' k

  /// Gets the given key that types no character, pressed along with Ctrl.
  let ctrlKey (k: ConsoleKey) = ConsoleKeyInfo('\000', k, false, false, true)

  let enterKey = plain '\r' ConsoleKey.Enter

  let tabKey = plain '\t' ConsoleKey.Tab

  let backspaceKey = plain '\b' ConsoleKey.Backspace

  let escapeKey = plain '\027' ConsoleKey.Escape

  let deleteKey = key ConsoleKey.Delete

  let leftKey = key ConsoleKey.LeftArrow

  let rightKey = key ConsoleKey.RightArrow

  let upKey = key ConsoleKey.UpArrow

  let downKey = key ConsoleKey.DownArrow

  let homeKey = key ConsoleKey.Home

  let endKey = key ConsoleKey.End

/// Starts readers on a fake terminal.
module internal Session =

  let private install width keys input =
    let term = FakeTerminal(width, keys, input)
    Terminal.current <- term
    term

  /// Makes a reader of the given commands with the default callback, which
  /// reads the given keys on a fake terminal of the given width. Returns the
  /// terminal along with the reader.
  let start width cmds keys =
    let term = install width keys None
    term, B2R2.FsReadLine.Console("> ", cmds)

  /// Makes a reader as start does, with the given callback.
  let startWith width cmds (callback: ICallback) keys =
    let term = install width keys None
    term, B2R2.FsReadLine.Console("> ", cmds, callback)

  /// Makes a reader whose input is redirected to come from the given lines.
  let startRedirected lines =
    let term = install 40 [] (Some lines)
    term, B2R2.FsReadLine.Console("> ", [])
