{
  TextScript FreePascal Interpreter & CLI
  Copyright (c) 2026 TextScript Contributors
  SPDX-License-Identifier: MIT

  Permission is hereby granted, free of charge, to any person obtaining a copy
  of this software and associated documentation files (the "Software"), to deal
  in the Software without restriction, including without limitation the rights
  to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
  copies of the Software, and to permit persons to whom the Software is
  furnished to do so, subject to the following conditions:

  The above copyright notice and this permission notice shall be included in
  all copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
  OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
  THE SOFTWARE.
}
program textscript;

{$mode objfpc}{$H+}

uses
  SysUtils, Classes,
  uBuffer, uAST, uLexer, uParser, uInterpreter;

const
  APP_VERSION = '1.0.0';

procedure PrintHelp;
begin
  WriteLn('TextScript CLI Interpreter v', APP_VERSION, ' (FreePascal)');
  WriteLn;
  WriteLn('Usage:');
  WriteLn('  textscript [options] <script-file> <input-file>');
  WriteLn('  textscript [options] -e "<inline-script>" <input-file>');
  WriteLn;
  WriteLn('Options:');
  WriteLn('  -o, --output <file>   Write resulting text to <file> (default: stdout)');
  WriteLn('  -i, --in-place        Overwrite <input-file> with modified text');
  WriteLn('  -e, --exec <script>   Execute inline TextScript instead of loading a file');
  WriteLn('  --dry-run             Run script without writing output text');
  WriteLn('  --trace               Log executed statements and cursor state to stderr');
  WriteLn('  --max-steps <n>       Set loop step limit (-1 for no limit; default: 1000000)');
  WriteLn('  -v, --version         Print version and exit');
  WriteLn('  -h, --help            Show this help message and exit');
end;

function ReadWholeFile(const FileName: string): string;
var
  SL: TStringList;
begin
  SL := TStringList.Create;
  try
    SL.LoadFromFile(FileName);
    Result := SL.Text;
  finally
    SL.Free;
  end;
end;

var
  I: Integer;
  Arg: string;
  ScriptFile, InputFile, OutputFile, InlineScript, ScriptSource: string;
  InPlace, DryRun, TraceMode, HasInline: Boolean;
  MaxStepsLimit: Int64;
  Positionals: array of string;
  Tokens: TTokenArray;
  Parser: TParser;
  ProgramAST: TStmtArray;
  Buf: TTextBuffer;
  Interp: TInterpreter;
  J: Integer;
  ExitStatus: Integer;

begin
  InPlace := False;
  DryRun := False;
  TraceMode := False;
  HasInline := False;
  MaxStepsLimit := 1000000;
  OutputFile := '';
  InlineScript := '';
  Positionals := nil;

  I := 1;
  while I <= ParamCount do
  begin
    Arg := ParamStr(I);
    if (Arg = '-h') or (Arg = '--help') then
    begin
      PrintHelp;
      Halt(0);
    end
    else if (Arg = '-v') or (Arg = '--version') then
    begin
      WriteLn('textscript ', APP_VERSION);
      Halt(0);
    end
    else if (Arg = '-i') or (Arg = '--in-place') then
      InPlace := True
    else if Arg = '--dry-run' then
      DryRun := True
    else if Arg = '--trace' then
      TraceMode := True
    else if (Arg = '-o') or (Arg = '--output') then
    begin
      Inc(I);
      if I > ParamCount then
      begin
        WriteLn(StdErr, 'Error: ', Arg, ' requires a file path argument.');
        Halt(1);
      end;
      OutputFile := ParamStr(I);
    end
    else if (Arg = '-e') or (Arg = '--exec') then
    begin
      Inc(I);
      if I > ParamCount then
      begin
        WriteLn(StdErr, 'Error: ', Arg, ' requires a script string argument.');
        Halt(1);
      end;
      HasInline := True;
      InlineScript := ParamStr(I);
    end
    else if Arg = '--max-steps' then
    begin
      Inc(I);
      if I > ParamCount then
      begin
        WriteLn(StdErr, 'Error: --max-steps requires an integer argument.');
        Halt(1);
      end;
      if (not TryStrToInt64(ParamStr(I), MaxStepsLimit)) or (MaxStepsLimit < -1) then
      begin
        WriteLn(StdErr, 'Error: --max-steps requires an integer >= -1 (use -1 for no limit).');
        Halt(1);
      end;
    end
    else if (Length(Arg) > 0) and (Arg[1] = '-') then
    begin
      WriteLn(StdErr, 'Error: Unknown option "', Arg, '". Use --help for usage.');
      Halt(1);
    end
    else
    begin
      SetLength(Positionals, Length(Positionals) + 1);
      Positionals[High(Positionals)] := Arg;
    end;
    Inc(I);
  end;

  if HasInline then
  begin
    if Length(Positionals) < 1 then
    begin
      WriteLn(StdErr, 'Error: Missing <input-file>. Use --help for usage.');
      Halt(1);
    end;
    InputFile := Positionals[0];
    ScriptSource := InlineScript;
  end
  else
  begin
    if Length(Positionals) < 2 then
    begin
      WriteLn(StdErr, 'Error: Expected <script-file> and <input-file>. Use --help for usage.');
      Halt(1);
    end;
    ScriptFile := Positionals[0];
    InputFile := Positionals[1];
    if not FileExists(ScriptFile) then
    begin
      WriteLn(StdErr, 'Error: Script file not found: ', ScriptFile);
      Halt(2);
    end;
    ScriptSource := ReadWholeFile(ScriptFile);
  end;

  if not FileExists(InputFile) then
  begin
    WriteLn(StdErr, 'Error: Input text file not found: ', InputFile);
    Halt(2);
  end;

  Buf := TTextBuffer.Create;
  Interp := TInterpreter.Create(Buf);
  Parser := nil;
  ProgramAST := nil;
  ExitStatus := 0;

  try
    try
      Buf.LoadFromFile(InputFile);
      Tokens := Tokenize(ScriptSource);
      Parser := TParser.Create(Tokens);
      ProgramAST := Parser.ParseProgram;

      Interp.MaxSteps := MaxStepsLimit;
      Interp.TraceEnabled := TraceMode;
      Interp.Execute(ProgramAST);

      for J := 0 to Interp.OutputLog.Count - 1 do
        WriteLn(StdErr, Interp.OutputLog[J]);

      if not DryRun then
      begin
        if InPlace then
          Buf.SaveToFile(InputFile)
        else if OutputFile <> '' then
          Buf.SaveToFile(OutputFile)
        else
          Write(Buf.AsString);
      end;
    except
      on E: ELexerError do
      begin
        WriteLn(StdErr, 'Lexer Error: ', E.Message);
        ExitStatus := 3;
      end;
      on E: EParserError do
      begin
        WriteLn(StdErr, 'Syntax Error: ', E.Message);
        ExitStatus := 4;
      end;
      on E: ERuntimeError do
      begin
        WriteLn(StdErr, 'Runtime Error: ', E.Message);
        ExitStatus := 5;
      end;
      on E: Exception do
      begin
        WriteLn(StdErr, 'Error: ', E.Message);
        ExitStatus := 1;
      end;
    end;
  finally
    FreeStmtArray(ProgramAST);
    Parser.Free;
    Interp.Free;
    Buf.Free;
  end;
  if ExitStatus <> 0 then
    ExitCode := ExitStatus;
end.
