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
open System.Runtime.InteropServices

/// Represents a reader of lines typed at the console, in the manner of GNU
/// readline: it edits a line with Emacs-style keys, recalls the lines read
/// before with Up and Down, and completes the given commands with Tab.
type LineReader internal(terminal: ITerminal, prompt, cmds, callback) =
  static let defaultCallback (terminal: ITerminal) =
    { new ICallback with
        member _.OnReadLine _ = terminal.Write Environment.NewLine

        member _.OnTabComplete(prompt, _input, lst) =
          match lst with
          | [||]
          | [| _ |] ->
            ()
          | lst ->
            terminal.Write Environment.NewLine
            for cand in lst do terminal.Write(cand + Environment.NewLine)
            terminal.Write prompt

        member _.OnClearScreen(prompt) =
          terminal.Clear()
          terminal.Write prompt }

  let callback =
    if isNull callback then defaultCallback terminal else callback

  let ctx = ReadLineContext.Init(prompt, cmds, callback, terminal)

  let mutable cancelKeyHandler: (unit -> bool) option = None

  (* The terminal gets one handler, which runs the one set last. *)
  let handleCancelKey () =
    match cancelKeyHandler with
    | Some handler -> handler ()
    | None -> false

  /// <summary>
  /// Creates a reader.
  /// </summary>
  /// <param name="prompt">The prompt shown before a line.</param>
  /// <param name="cmds">The commands that Tab completes; empty and null ones
  /// are left out.</param>
  /// <param name="callback">What the reader calls on its events, or null for
  /// the default one, which moves to the next line once a line is read, lists
  /// the candidates of Tab when there are several, and clears the screen on
  /// Ctrl+L.</param>
  new(prompt, cmds, [<Optional>] callback: ICallback) =
    LineReader(ConsoleTerminal(), prompt, cmds, callback)

  /// Gets or sets the prompt, which shows from the next line on.
  member _.Prompt
    with get() = ctx.Prompt
    and set(prompt) = ctx.Prompt <- prompt

  /// <summary>
  /// Sets the handler of Ctrl+C, in place of the one set before. Without a
  /// handler, Ctrl+C ends the program as usual.
  /// </summary>
  /// <param name="handler">The function that tells whether to keep the program
  /// running. When it does, the reader drops the line being typed and shows
  /// the prompt again.</param>
  member _.SetCancelKeyHandler handler =
    if Option.isNone cancelKeyHandler then
      ReadLine.addCancelEventHandler ctx handleCancelKey
    else
      ()
    cancelKeyHandler <- Some handler

  /// <summary>
  /// Reads a line typed after the prompt, and adds it to the history unless it
  /// is blank. When the input is redirected from a file or a pipe, it reads the
  /// next line of the input as it is, without the prompt.
  /// </summary>
  /// <returns>The line, which is empty when it is blank, or null at the end of
  /// the input: when Ctrl+D is pressed on an empty line, or when redirected
  /// input ends.</returns>
  member _.ReadLine() =
    ReadLine.read ctx
