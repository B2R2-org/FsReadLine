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

/// Represents what a reader calls on its events, which lets the caller draw
/// them in its own way.
[<AllowNullLiteral>]
type ICallback =
  /// <summary>
  /// Handles a line that Enter finishes, with the cursor at the end of the
  /// line. The default callback moves to the next line.
  /// </summary>
  /// <param name="line">The line read.</param>
  abstract OnReadLine: line: string -> unit

  /// <summary>
  /// Handles Tab. When any command matches, the reader erases the line before
  /// the call, and afterwards writes the only candidate, or the input again
  /// when there are several. The default callback lists several candidates
  /// below the line and writes the prompt again.
  /// </summary>
  /// <param name="prompt">The prompt of the reader.</param>
  /// <param name="input">The line that Tab completes.</param>
  /// <param name="candidates">The commands that start with the input and are
  /// longer than it, in the order given.</param>
  abstract OnTabComplete:
       prompt: string
     * input: string
     * candidates: string[]
    -> unit

  /// <summary>
  /// Handles Ctrl+L, after the reader erases the line, which it writes again
  /// afterwards. The default callback clears the screen and writes the prompt.
  /// </summary>
  /// <param name="prompt">The prompt of the reader.</param>
  abstract OnClearScreen: prompt: string -> unit
