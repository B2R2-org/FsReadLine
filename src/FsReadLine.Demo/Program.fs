(*
  B2R2.FsReadLine - a GNU readline implementation in F#.

  Author: Sang Kil Cha <sangkilc@kaist.ac.kr>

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

open System
open B2R2.FsReadLine

[<EntryPoint>]
let main _ =
  (* The commands that Tab completes. *)
  let cmds = [ "help"; "hello"; "world"; "git"; "git init"; "git add" ]
  (* A reader that shows "> " before each line. *)
  let reader = LineReader("> ", cmds)
  (* Ctrl+C drops the line being typed, and keeps the program running. *)
  reader.SetCancelKeyHandler(fun () -> true)
  let rec loop () =
    match reader.ReadLine() with
    | null ->
      (* Ctrl+D on an empty line, or the end of redirected input. *)
      ()
    | line ->
      Console.WriteLine $" [{line}]"
      if line = "q" then () else loop ()
  loop ()
  0
