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

module internal B2R2.FsReadLine.ReadLine

open System

let inline incCursorPos ctx = ctx.CursorPos <- ctx.CursorPos + 1

let inline decCursorPos ctx = ctx.CursorPos <- ctx.CursorPos - 1

let inline incCursorLim ctx = ctx.CursorLim <- ctx.CursorLim + 1

let inline decCursorLim ctx = ctx.CursorLim <- ctx.CursorLim - 1

let inline isStartOfLine ctx = ctx.CursorPos = 0

let inline isEndOfLine ctx = ctx.CursorPos = ctx.CursorLim

let inline isStartOfTerminal ctx = ctx.Terminal.CursorLeft = 0

let inline isEndOfTerminal ctx =
  ctx.Terminal.CursorLeft = ctx.Terminal.BufferWidth - 1

let inline getSubstrLeftOfCursor ctx =
  ctx.Builder.ToString().Substring(ctx.CursorPos)

let moveCursorEndOfAboveLine ctx =
  let t = ctx.Terminal
  t.SetCursorPosition(t.BufferWidth - 1, t.CursorTop - 1)

let moveCursorJustLeft ctx =
  let t = ctx.Terminal
  t.SetCursorPosition(t.CursorLeft - 1, t.CursorTop)

let moveCursorLeft ctx =
  if isStartOfLine ctx then ()
  elif isStartOfTerminal ctx then moveCursorEndOfAboveLine ctx; decCursorPos ctx
  else moveCursorJustLeft ctx; decCursorPos ctx

let moveCursorStartOfNextLine ctx =
  let t = ctx.Terminal
  t.SetCursorPosition(0, t.CursorTop + 1)

let moveCursorJustRight ctx =
  let t = ctx.Terminal
  t.SetCursorPosition(t.CursorLeft + 1, t.CursorTop)

let moveCursorRight ctx =
  if isEndOfLine ctx then ()
  elif isEndOfTerminal ctx then moveCursorStartOfNextLine ctx; incCursorPos ctx
  else moveCursorJustRight ctx; incCursorPos ctx

let rec moveCursorHome ctx =
  if isStartOfLine ctx then ()
  else moveCursorLeft ctx; moveCursorHome ctx

let rec moveCursorEnd ctx =
  if isEndOfLine ctx then ()
  else moveCursorRight ctx; moveCursorEnd ctx

let writeCharEndOfLine ctx (ch: char) =
  ctx.Terminal.Write(ch.ToString())
  ctx.Builder.Append(ch) |> ignore
  incCursorPos ctx
  incCursorLim ctx

let writeCharMiddle ctx (ch: char) =
  let t = ctx.Terminal
  let left = t.CursorLeft
  let top = t.CursorTop
  let str = getSubstrLeftOfCursor ctx
  ctx.Builder.Insert(ctx.CursorPos, ch) |> ignore
  t.Write(ch.ToString() + str)
  t.SetCursorPosition(left, top)
  moveCursorRight ctx
  incCursorLim ctx

let writeChar ctx ch =
  if isEndOfLine ctx then writeCharEndOfLine ctx ch
  else writeCharMiddle ctx ch

let removeCharAtCursor ctx =
  let _ = ctx.Builder.Remove(ctx.CursorPos, 1)
  let replacement = getSubstrLeftOfCursor ctx
  let t = ctx.Terminal
  let left = t.CursorLeft
  let top = t.CursorTop
  t.Write(replacement + " ")
  t.SetCursorPosition(left, top)
  decCursorLim ctx

let backspace ctx =
  if isStartOfLine ctx then ()
  else moveCursorLeft ctx; removeCharAtCursor ctx

let delete ctx =
  if isEndOfLine ctx then ()
  else removeCharAtCursor ctx

let getPrevWordPosition ctx =
  let mutable pos = ctx.CursorPos - 1
  while pos > 0 && ctx.Builder[pos] = ' ' do pos <- pos - 1
  while pos >= 0 && ctx.Builder[pos] <> ' ' do pos <- pos - 1
  pos + 1

let wordLeft ctx action =
  let targetPos = getPrevWordPosition ctx
  let rec loop ctx =
    if not (isStartOfLine ctx) && ctx.CursorPos > targetPos then
      action ctx
      loop ctx
    else
      ()
  loop ctx

let getNextWordPosition ctx =
  let mutable pos = ctx.CursorPos
  while pos < ctx.CursorLim && ctx.Builder[pos] <> ' ' do pos <- pos + 1
  while pos < ctx.CursorLim && ctx.Builder[pos] = ' ' do pos <- pos + 1
  pos

let wordRight ctx action =
  let targetPos = getNextWordPosition ctx
  let rec loop ctx =
    if not (isEndOfLine ctx) && ctx.CursorPos < targetPos then
      action ctx
      loop ctx
    else
      ()
  loop ctx

let rec removeFromBeginToCursor ctx =
  if isStartOfLine ctx then ()
  else backspace ctx; removeFromBeginToCursor ctx

let clearLine ctx =
  moveCursorEnd ctx
  removeFromBeginToCursor ctx

let rec removeFromCursorToEnd ctx =
  if isEndOfLine ctx then ()
  else removeCharAtCursor ctx; removeFromCursorToEnd ctx

let writeStr ctx str =
  str |> String.iter (writeChar ctx)

let prevHistory ctx =
  let h = ctx.History
  match h.BwdList with
  | cmd :: rest ->
    clearLine ctx
    writeStr ctx cmd
    ctx.History <- { h with FwdList = cmd :: h.FwdList; BwdList = rest }
  | [] ->
    ()

let nextHistory ctx =
  let h = ctx.History
  match h.FwdList with
  | hd :: cmd :: rest ->
    clearLine ctx
    writeStr ctx cmd
    ctx.History <- { h with FwdList = cmd :: rest; BwdList = hd :: h.BwdList }
  | [ cmd ] ->
    ctx.History <- { h with FwdList = []; BwdList = cmd :: h.BwdList }
    clearLine ctx
  | [] ->
    ()

let clearScreen ctx =
  let input = ctx.Builder.ToString()
  clearLine ctx
  ctx.Callback.OnClearScreen ctx.Prompt
  writeStr ctx input

let tabComplete ctx =
  let input = ctx.Builder.ToString()
  let candidates = input |> ctx.TabCompletion.Candidates
  match candidates with
  | [||] ->
    ctx.Callback.OnTabComplete(ctx.Prompt, input, candidates)
  | [| candidate |] ->
    clearLine ctx
    ctx.Callback.OnTabComplete(ctx.Prompt, input, candidates)
    writeStr ctx candidate
  | _ ->
    clearLine ctx
    ctx.Callback.OnTabComplete(ctx.Prompt, input, candidates)
    writeStr ctx input

let keyHandle ctx (info: ConsoleKeyInfo) =
  let isCtrlPushed = info.Modifiers = ConsoleModifiers.Control
  match info.Key with
  | ConsoleKey.Tab -> tabComplete ctx
  | ConsoleKey.Backspace when isCtrlPushed -> wordLeft ctx backspace
  | ConsoleKey.Backspace -> backspace ctx
  | ConsoleKey.Delete -> delete ctx
  | ConsoleKey.LeftArrow when isCtrlPushed -> wordLeft ctx moveCursorLeft
  | ConsoleKey.LeftArrow -> moveCursorLeft ctx
  | ConsoleKey.RightArrow when isCtrlPushed -> wordRight ctx moveCursorRight
  | ConsoleKey.RightArrow -> moveCursorRight ctx
  | ConsoleKey.Home -> moveCursorHome ctx
  | ConsoleKey.End -> moveCursorEnd ctx
  | ConsoleKey.UpArrow -> prevHistory ctx
  | ConsoleKey.DownArrow -> nextHistory ctx
  | ConsoleKey.W when isCtrlPushed -> wordLeft ctx backspace
  | ConsoleKey.A when isCtrlPushed -> moveCursorHome ctx
  | ConsoleKey.E when isCtrlPushed -> moveCursorEnd ctx
  | ConsoleKey.B when isCtrlPushed -> moveCursorLeft ctx
  | ConsoleKey.F when isCtrlPushed -> moveCursorRight ctx
  | ConsoleKey.D when isCtrlPushed -> delete ctx
  | ConsoleKey.U when isCtrlPushed -> removeFromBeginToCursor ctx
  | ConsoleKey.P when isCtrlPushed -> prevHistory ctx
  | ConsoleKey.N when isCtrlPushed -> nextHistory ctx
  | ConsoleKey.K when isCtrlPushed -> removeFromCursorToEnd ctx
  | ConsoleKey.L when isCtrlPushed -> clearScreen ctx
  (* A key bound to nothing, such as F1 or Esc, types nothing unless it types
     a printable character. *)
  | _ when Char.IsControl info.KeyChar -> ()
  | _ -> info.KeyChar |> writeChar ctx

(* Moves back past the newest line, where the next Up starts. The front of
   FwdList is the line on screen, and the rest are newer ones. *)
let private rewindHistory ctx =
  let h = ctx.History
  ctx.History <- { FwdList = []; BwdList = List.rev h.FwdList @ h.BwdList }

let private updateHistory ctx cmdline =
  ctx.History <- ctx.History.Add cmdline

(* Ctrl+D ends the input on an empty line, as it does in GNU readline, and
   deletes a character otherwise. *)
let private isEndOfInput ctx (info: ConsoleKeyInfo) =
  info.Key = ConsoleKey.D
  && info.Modifiers = ConsoleModifiers.Control
  && ctx.CursorLim = 0

(* Reads keys until Enter finishes the line or the input ends, and tells
   whether there is a line. *)
let rec private readLoop ctx =
  let info = ctx.Terminal.ReadKey()
  if info.Key = ConsoleKey.Enter then
    true
  elif isEndOfInput ctx info then
    false
  else
    keyHandle ctx info
    readLoop ctx

(* OnReadLine writes from the end of the line, so that what follows goes
   below all of it even when the line wraps. *)
let private finishLine ctx =
  let str = ctx.Builder.ToString()
  moveCursorEnd ctx
  ctx.Callback.OnReadLine str
  ReadLineContext.Clear ctx
  str

let private endInput ctx =
  ctx.Terminal.Write Environment.NewLine
  null

let private readFromKeyboard ctx =
  ctx.Terminal.Write ctx.Prompt
  let cmdline = if readLoop ctx then finishLine ctx else endInput ctx
  rewindHistory ctx
  if isNull cmdline then null
  elif String.IsNullOrWhiteSpace cmdline then ""
  else updateHistory ctx cmdline; cmdline

(* A redirect has no keys to read and no user to prompt, so the line is taken
   as it comes, and null marks the end of the input. *)
let private readFromRedirect ctx =
  match ctx.Terminal.ReadLine() with
  | null -> null
  | line when String.IsNullOrWhiteSpace line -> ""
  | line -> line

let read ctx =
  if ctx.Terminal.IsInputRedirected then readFromRedirect ctx
  else readFromKeyboard ctx

let addCancelEventHandler ctx handler =
  let myhandler () =
    let cancel = handler ()
    ctx.Terminal.Write Environment.NewLine
    ctx.Terminal.Write ctx.Prompt
    ReadLineContext.Clear ctx
    cancel
  ctx.Terminal.AddCancelKeyHandler myhandler
