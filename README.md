![](https://img.shields.io/github/license/B2R2-org/FsReadLine.svg?style=flat)
[![](https://img.shields.io/nuget/vpre/B2R2.FsReadLine.svg?style=flat)](https://www.nuget.org/packages/B2R2.FsReadLine)

# B2R2.FsReadLine

This is a GNU readline implementation written purely in F#, which is inspired by
[this project](https://github.com/tonerdo/readline).

FsReadLine reads the lines that a user types at the console. While the user
types a line, it edits the line with Emacs-style keys, recalls the lines read
before with Up and Down, and completes commands with Tab. When the input is
redirected from a file or a pipe, it reads the lines as they are. It supports
these features minimally, so we are widely open for PRs.

## Build

FsReadLine targets .NET Standard 2.1 as well as .NET 8.0, 10.0, and 11.0.
Type `dotnet build` to build it, and `dotnet test` to run the unit tests.

## Example

The demo project shows how to use the library. Run it with
`dotnet run --project src/FsReadLine.Demo`.

```fsharp
[<EntryPoint>]
let main _ =
  (* The commands that Tab completes. *)
  let cmds = [ "help"; "hello"; "world"; "git"; "git init"; "git add" ]
  (* A reader that shows "> " before each line. *)
  let console = B2R2.FsReadLine.Console("> ", cmds)
  (* Ctrl+C drops the line being typed, and keeps the program running. *)
  console.SetCancelKeyHandler(fun _ -> true)
  let rec loop () =
    match console.ReadLine() with
    | null ->
      (* The input, redirected from a file or a pipe, has ended. *)
      ()
    | line ->
      System.Console.WriteLine $" [{line}]"
      if line = "q" then () else loop ()
  loop ()
  0
```

`ReadLine` returns the line typed, which is empty when it is blank, and adds it
to the history unless it is blank. When the input is redirected, it reads the
next line of the input without the prompt, and returns null at its end.
`UpdatePrompt` changes the prompt from the next line on.

## Keys

| Key                    | Action                                           |
| ---------------------- | ------------------------------------------------ |
| Left, Ctrl+B           | Move back a character                            |
| Right, Ctrl+F          | Move forward a character                         |
| Ctrl+Left              | Move to the start of the word                    |
| Ctrl+Right             | Move to the start of the next word               |
| Home, Ctrl+A           | Move to the start of the line                    |
| End, Ctrl+E            | Move to the end of the line                      |
| Backspace              | Delete the character before the cursor           |
| Delete, Ctrl+D         | Delete the character at the cursor               |
| Ctrl+W, Ctrl+Backspace | Delete the word before the cursor                |
| Ctrl+U                 | Delete from the start of the line to the cursor  |
| Ctrl+K                 | Delete from the cursor to the end of the line    |
| Up, Ctrl+P             | Recall the line before                           |
| Down, Ctrl+N           | Recall the line after                            |
| Tab                    | Complete a command                               |
| Ctrl+L                 | Clear the screen                                 |
| Ctrl+C                 | Drop the line, when a cancel key handler is set  |
| Enter                  | Finish the line                                  |

Any other key types its character, unless the character is a control one.

Tab looks for the commands that start with the line and are longer than it.
When it finds one, the command replaces the line; when it finds several, it
lists them below the line, in the order given.

## Callbacks

A reader calls an `ICallback` when it reads a line, when Tab looks for
candidates, and when Ctrl+L clears the screen. The default one moves to the
next line, lists several candidates one per line, and clears the screen. Give
the reader your own callback to draw these events in your own way. This one
lists the candidates on a single line, and leaves the screen as it is:

```fsharp
open B2R2.FsReadLine

let callback =
  { new ICallback with
      member _.OnReadLine _ = System.Console.WriteLine()

      member _.OnTabComplete(prompt, _, candidates) =
        if candidates.Length > 1 then
          System.Console.WriteLine()
          System.Console.WriteLine(String.concat "  " candidates)
          System.Console.Write prompt
        else
          ()

      member _.OnClearScreen _ = () }

let console = Console("> ", [ "help"; "hello" ], callback)
```

After `OnTabComplete`, the reader writes the line again where the callback
leaves the cursor, so a callback that writes below the line writes the prompt
again, as this one does.
