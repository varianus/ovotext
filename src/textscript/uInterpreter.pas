{
  TextScript FreePascal Interpreter - Runtime Evaluator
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
unit uInterpreter;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, uAST, uBuffer;

type
  ERuntimeError = class(Exception);
  TFlowSignal = (fsNone, fsBreak, fsContinue);
  TPrintCallback = procedure(const Msg: string) of object;
  TTraceCallback = procedure(Line, Col: Integer; const StmtName: string; BufLine, BufCol: Integer) of object;

  TVarEntry = record
    Name: string;
    Value: TScriptValue;
  end;

  TInterpreter = class
  private
    FBuffer: TTextBuffer;
    FVars: array of TVarEntry;
    FMaxSteps: Int64;
    FSteps: Int64;
    FTrace: Boolean;
    FOutput: TStringList;
    FOnPrint: TPrintCallback;
    FOnTrace: TTraceCallback;

    function GetVar(const Name: string; out Val: TScriptValue): Boolean;
    procedure SetVar(const Name: string; const Val: TScriptValue);
    function GetBuiltinVar(Kind: TBuiltinVarKind): TScriptValue;

    function EvalExpr(E: TExpr): TScriptValue;
    function EvalCall(E: TExpr): TScriptValue;
    function EvalBinary(E: TExpr): TScriptValue;

    function ExecBlock(const Stmts: TStmtArray): TFlowSignal;
    function ExecStmt(S: TStmt): TFlowSignal;
    procedure ExecCommand(S: TStmt);
    procedure EmitPrint(const Msg: string);
  public
    constructor Create(ABuffer: TTextBuffer);
    destructor Destroy; override;
    procedure Execute(const Stmts: TStmtArray);

    property MaxSteps: Int64 read FMaxSteps write FMaxSteps;
    property StepsExecuted: Int64 read FSteps;
    property TraceEnabled: Boolean read FTrace write FTrace;
    property OutputLog: TStringList read FOutput;
    property OnPrint: TPrintCallback read FOnPrint write FOnPrint;
    property OnTrace: TTraceCallback read FOnTrace write FOnTrace;
  end;

implementation

function ParseCodePointValue(const V: TScriptValue; out Code: Int64): Boolean;
var
  S, HexDigits: string;
  I: Integer;
begin
  if V.Kind <> vkStr then
  begin
    Code := ValueToInt(V);
    Result := True;
    Exit;
  end;

  S := Trim(V.StrVal);
  if S = '' then
  begin
    Result := False;
    Exit;
  end;

  HexDigits := '';
  if (Length(S) >= 3) and ((S[1] = 'u') or (S[1] = 'U')) and (S[2] = '+') then
    HexDigits := Copy(S, 3, MaxInt)
  else if (Length(S) >= 3) and (S[1] = '0') and ((S[2] = 'x') or (S[2] = 'X')) then
    HexDigits := Copy(S, 3, MaxInt)
  else if (Length(S) >= 2) and (S[1] = '$') then
    HexDigits := Copy(S, 2, MaxInt)
  else
  begin
    Result := TryStrToInt64(S, Code);
    Exit;
  end;

  if HexDigits = '' then
  begin
    Result := False;
    Exit;
  end;

  for I := 1 to Length(HexDigits) do
    if not (HexDigits[I] in ['0'..'9', 'A'..'F', 'a'..'f']) then
    begin
      Result := False;
      Exit;
    end;

  if Length(HexDigits) > 8 then
  begin
    Code := $110000;
    Result := True;
    Exit;
  end;

  Result := TryStrToInt64('$' + HexDigits, Code);
end;

function EncodeUTF8CodePoint(Code: Int64): string;
begin
  if Code <= $7F then
    Result := Chr(Byte(Code))
  else if Code <= $7FF then
    Result := Chr(Byte($C0 or (Code shr 6))) +
              Chr(Byte($80 or (Code and $3F)))
  else if Code <= $FFFF then
    Result := Chr(Byte($E0 or (Code shr 12))) +
              Chr(Byte($80 or ((Code shr 6) and $3F))) +
              Chr(Byte($80 or (Code and $3F)))
  else
    Result := Chr(Byte($F0 or (Code shr 18))) +
              Chr(Byte($80 or ((Code shr 12) and $3F))) +
              Chr(Byte($80 or ((Code shr 6) and $3F))) +
              Chr(Byte($80 or (Code and $3F)));
end;

function FirstUTF8Char(const S: string): string;
var
  B: Byte;
  CharLen: Integer;
begin
  if S = '' then
  begin
    Result := '';
    Exit;
  end;
  B := Ord(S[1]);
  if B < $80 then
    CharLen := 1
  else if (B and $E0) = $C0 then
    CharLen := 2
  else if (B and $F0) = $E0 then
    CharLen := 3
  else if (B and $F8) = $F0 then
    CharLen := 4
  else
    CharLen := 1;
  Result := Copy(S, 1, CharLen);
end;

constructor TInterpreter.Create(ABuffer: TTextBuffer);
begin
  inherited Create;
  FBuffer := ABuffer;
  FMaxSteps := 1000000;
  FSteps := 0;
  FTrace := False;
  FOutput := TStringList.Create;
end;

destructor TInterpreter.Destroy;
begin
  FOutput.Free;
  inherited Destroy;
end;

procedure TInterpreter.EmitPrint(const Msg: string);
begin
  FOutput.Add(Msg);
  if Assigned(FOnPrint) then
    FOnPrint(Msg);
end;

function TInterpreter.GetVar(const Name: string; out Val: TScriptValue): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(FVars) do
  begin
    if FVars[I].Name = Name then
    begin
      Val := FVars[I].Value;
      Result := True;
      Exit;
    end;
  end;
  Result := False;
end;

procedure TInterpreter.SetVar(const Name: string; const Val: TScriptValue);
var
  I: Integer;
begin
  for I := 0 to High(FVars) do
  begin
    if FVars[I].Name = Name then
    begin
      FVars[I].Value := Val;
      Exit;
    end;
  end;
  SetLength(FVars, Length(FVars) + 1);
  FVars[High(FVars)].Name := Name;
  FVars[High(FVars)].Value := Val;
end;

function TInterpreter.GetBuiltinVar(Kind: TBuiltinVarKind): TScriptValue;
begin
  case Kind of
    bvLine:        Result := MakeInt(FBuffer.CurLine);
    bvCol:         Result := MakeInt(FBuffer.CurCol);
    bvLineCount:   Result := MakeInt(FBuffer.LineCount);
    bvLineLen:     Result := MakeInt(FBuffer.CurrentLineLength);
    bvAtEOF:       Result := MakeBool(FBuffer.AtEOF);
    bvAtEOL:       Result := MakeBool(FBuffer.AtEOL);
    bvAtSOL:       Result := MakeBool(FBuffer.AtSOL);
    bvFound:       Result := MakeBool(FBuffer.Found);
    bvFoundEndCol: Result := MakeInt(FBuffer.FoundEndCol);
    bvReplaced:    Result := MakeInt(FBuffer.ReplacedCount);
    bvCurChar:     Result := MakeStr(FBuffer.CurrentChar);
    bvCurLine:     Result := MakeStr(FBuffer.CurrentLineText);
  else
    Result := MakeInt(0);
  end;
end;

function TInterpreter.EvalExpr(E: TExpr): TScriptValue;
var
  V: TScriptValue;
begin
  case E.Kind of
    ekLiteral:
      Result := E.LitVal;
    ekVar:
      begin
        if E.BuiltinVar <> bvNone then
          Result := GetBuiltinVar(E.BuiltinVar)
        else if not GetVar(E.Name, Result) then
          raise ERuntimeError.CreateFmt('Undefined variable "%s" at line %d, col %d', [E.Name, E.Line, E.Col]);
      end;
    ekUnary:
      begin
        V := EvalExpr(E.Left);
        case E.UnaryOp of
          uopNeg: Result := MakeInt(-ValueToInt(V));
          uopNot: Result := MakeBool(not ValueToBool(V));
        end;
      end;
    ekBinary:
      Result := EvalBinary(E);
    ekCall:
      Result := EvalCall(E);
  end;
end;

function TInterpreter.EvalBinary(E: TExpr): TScriptValue;
var
  L, R: TScriptValue;
  Denom: Int64;
begin
  // Short-circuit logical operators
  case E.BinOp of
    bopAnd:
      begin
        L := EvalExpr(E.Left);
        if not ValueToBool(L) then
          Result := MakeBool(False)
        else
          Result := MakeBool(ValueToBool(EvalExpr(E.Right)));
        Exit;
      end;
    bopOr:
      begin
        L := EvalExpr(E.Left);
        if ValueToBool(L) then
          Result := MakeBool(True)
        else
          Result := MakeBool(ValueToBool(EvalExpr(E.Right)));
        Exit;
      end;
  end;

  L := EvalExpr(E.Left);
  R := EvalExpr(E.Right);

  case E.BinOp of
    bopAdd:
      begin
        if (L.Kind = vkStr) or (R.Kind = vkStr) then
          Result := MakeStr(ValueToString(L) + ValueToString(R))
        else
          Result := MakeInt(ValueToInt(L) + ValueToInt(R));
      end;
    bopSub: Result := MakeInt(ValueToInt(L) - ValueToInt(R));
    bopMul: Result := MakeInt(ValueToInt(L) * ValueToInt(R));
    bopDiv:
      begin
        Denom := ValueToInt(R);
        if Denom = 0 then
          raise ERuntimeError.CreateFmt('Division by zero at line %d, col %d', [E.Line, E.Col]);
        Result := MakeInt(ValueToInt(L) div Denom);
      end;
    bopMod:
      begin
        Denom := ValueToInt(R);
        if Denom = 0 then
          raise ERuntimeError.CreateFmt('Modulo by zero at line %d, col %d', [E.Line, E.Col]);
        Result := MakeInt(ValueToInt(L) mod Denom);
      end;
    bopEq:
      begin
        if (L.Kind = vkStr) or (R.Kind = vkStr) then
          Result := MakeBool(ValueToString(L) = ValueToString(R))
        else if (L.Kind = vkBool) and (R.Kind = vkBool) then
          Result := MakeBool(L.BoolVal = R.BoolVal)
        else
          Result := MakeBool(ValueToInt(L) = ValueToInt(R));
      end;
    bopNeq:
      begin
        if (L.Kind = vkStr) or (R.Kind = vkStr) then
          Result := MakeBool(ValueToString(L) <> ValueToString(R))
        else if (L.Kind = vkBool) and (R.Kind = vkBool) then
          Result := MakeBool(L.BoolVal <> R.BoolVal)
        else
          Result := MakeBool(ValueToInt(L) <> ValueToInt(R));
      end;
    bopLt:
      begin
        if (L.Kind = vkStr) and (R.Kind = vkStr) then
          Result := MakeBool(L.StrVal < R.StrVal)
        else
          Result := MakeBool(ValueToInt(L) < ValueToInt(R));
      end;
    bopLte:
      begin
        if (L.Kind = vkStr) and (R.Kind = vkStr) then
          Result := MakeBool(L.StrVal <= R.StrVal)
        else
          Result := MakeBool(ValueToInt(L) <= ValueToInt(R));
      end;
    bopGt:
      begin
        if (L.Kind = vkStr) and (R.Kind = vkStr) then
          Result := MakeBool(L.StrVal > R.StrVal)
        else
          Result := MakeBool(ValueToInt(L) > ValueToInt(R));
      end;
    bopGte:
      begin
        if (L.Kind = vkStr) and (R.Kind = vkStr) then
          Result := MakeBool(L.StrVal >= R.StrVal)
        else
          Result := MakeBool(ValueToInt(L) >= ValueToInt(R));
      end;
  end;
end;

function TInterpreter.EvalCall(E: TExpr): TScriptValue;
var
  S, Sub: string;
  StartIdx, SubLen, Code: Int64;
  ArgVal: TScriptValue;

  procedure CheckArity(ExpectedMin, ExpectedMax: Integer);
  begin
    if (Length(E.Args) < ExpectedMin) or (Length(E.Args) > ExpectedMax) then
      raise ERuntimeError.CreateFmt('Function %s expects %d..%d argument(s) at line %d, col %d',
        [E.Name, ExpectedMin, ExpectedMax, E.Line, E.Col]);
  end;

begin
  case E.BuiltinFunc of
    bfLen:
      begin
        CheckArity(1, 1);
        Result := MakeInt(Length(ValueToString(EvalExpr(E.Args[0]))));
      end;
    bfUpper:
      begin
        CheckArity(1, 1);
        Result := MakeStr(UpperCase(ValueToString(EvalExpr(E.Args[0]))));
      end;
    bfLower:
      begin
        CheckArity(1, 1);
        Result := MakeStr(LowerCase(ValueToString(EvalExpr(E.Args[0]))));
      end;
    bfTrim:
      begin
        CheckArity(1, 1);
        Result := MakeStr(Trim(ValueToString(EvalExpr(E.Args[0]))));
      end;
    bfSubstr:
      begin
        CheckArity(2, 3);
        S := ValueToString(EvalExpr(E.Args[0]));
        StartIdx := ValueToInt(EvalExpr(E.Args[1]));
        if Length(E.Args) = 3 then
          SubLen := ValueToInt(EvalExpr(E.Args[2]))
        else
          SubLen := Length(S);
        if StartIdx < 1 then StartIdx := 1;
        if SubLen < 0 then SubLen := 0;
        Result := MakeStr(Copy(S, StartIdx, SubLen));
      end;
    bfContains:
      begin
        CheckArity(2, 2);
        S := ValueToString(EvalExpr(E.Args[0]));
        Sub := ValueToString(EvalExpr(E.Args[1]));
        Result := MakeBool(Pos(Sub, S) > 0);
      end;
    bfStartsWith:
      begin
        CheckArity(2, 2);
        S := ValueToString(EvalExpr(E.Args[0]));
        Sub := ValueToString(EvalExpr(E.Args[1]));
        Result := MakeBool(Copy(S, 1, Length(Sub)) = Sub);
      end;
    bfEndsWith:
      begin
        CheckArity(2, 2);
        S := ValueToString(EvalExpr(E.Args[0]));
        Sub := ValueToString(EvalExpr(E.Args[1]));
        if Length(Sub) > Length(S) then
          Result := MakeBool(False)
        else
          Result := MakeBool(Copy(S, Length(S) - Length(Sub) + 1, Length(Sub)) = Sub);
      end;
    bfPos:
      begin
        CheckArity(2, 2);
        Sub := ValueToString(EvalExpr(E.Args[0]));
        S := ValueToString(EvalExpr(E.Args[1]));
        Result := MakeInt(Pos(Sub, S));
      end;
    bfStr:
      begin
        CheckArity(1, 1);
        Result := MakeStr(ValueToString(EvalExpr(E.Args[0])));
      end;
    bfInt:
      begin
        CheckArity(1, 1);
        Result := MakeInt(ValueToInt(EvalExpr(E.Args[0])));
      end;
    bfChr:
      begin
        CheckArity(1, 1);
        Code := ValueToInt(EvalExpr(E.Args[0]));
        if (Code < 0) or (Code > 255) then
          raise ERuntimeError.CreateFmt('CHR code %d out of range [0..255] at line %d, col %d', [Code, E.Line, E.Col]);
        Result := MakeStr(Chr(Byte(Code)));
      end;
    bfUtf8Chr:
      begin
        CheckArity(1, 1);
        ArgVal := EvalExpr(E.Args[0]);
        if not ParseCodePointValue(ArgVal, Code) then
          raise ERuntimeError.CreateFmt('Invalid UTF8_CHR code point "%s" at line %d, col %d',
            [ValueToString(ArgVal), E.Line, E.Col]);
        if (Code < 0) or (Code > $10FFFF) or ((Code >= $D800) and (Code <= $DFFF)) then
          raise ERuntimeError.CreateFmt('UTF8_CHR code point %d out of valid Unicode range [0..$10FFFF, excluding surrogates] at line %d, col %d',
            [Code, E.Line, E.Col]);
        Result := MakeStr(EncodeUTF8CodePoint(Code));
      end;
    bfOrd:
      begin
        CheckArity(1, 1);
        S := ValueToString(EvalExpr(E.Args[0]));
        if S = '' then
          Result := MakeInt(0)
        else
          Result := MakeInt(Ord(S[1]));
      end;
    bfGetLine:
      begin
        CheckArity(1, 1);
        Result := MakeStr(FBuffer.Lines[ValueToInt(EvalExpr(E.Args[0]))]);
      end;
  else
    raise ERuntimeError.CreateFmt('Unknown function "%s" at line %d, col %d', [E.Name, E.Line, E.Col]);
  end;
end;

procedure TInterpreter.Execute(const Stmts: TStmtArray);
begin
  FSteps := 0;
  FOutput.Clear;
  ExecBlock(Stmts);
end;

function TInterpreter.ExecBlock(const Stmts: TStmtArray): TFlowSignal;
var
  I: Integer;
begin
  Result := fsNone;
  for I := 0 to High(Stmts) do
  begin
    Result := ExecStmt(Stmts[I]);
    if Result <> fsNone then
      Exit;
  end;
end;

function TInterpreter.ExecStmt(S: TStmt): TFlowSignal;
var
  I: Integer;
  StartV, EndV, StepV, CurV, RepeatCount: Int64;
  Sig: TFlowSignal;
  LineIdx, CountBefore, Delta: Integer;
begin
  Result := fsNone;
  Inc(FSteps);
  if FSteps > FMaxSteps then
    raise ERuntimeError.CreateFmt('Execution step limit (%d) exceeded — possible infinite loop at line %d',
      [FMaxSteps, S.Line]);

  if FTrace then
  begin
    if Assigned(FOnTrace) then
      FOnTrace(S.Line, S.Col, S.Name, FBuffer.CurLine, FBuffer.CurCol)
    else
      WriteLn(StdErr, Format('[trace] script:%d buf(%d:%d) %s', [S.Line, FBuffer.CurLine, FBuffer.CurCol, S.Name]));
  end;

  case S.Kind of
    skBreak:
      Result := fsBreak;
    skContinue:
      Result := fsContinue;
    skAssign:
      SetVar(S.Name, EvalExpr(S.Args[0]));
    skPrint:
      EmitPrint(ValueToString(EvalExpr(S.Args[0])));
    skCommand:
      ExecCommand(S);
    skIf:
      begin
        for I := 0 to High(S.Branches) do
        begin
          if ValueToBool(EvalExpr(S.Branches[I].Condition)) then
          begin
            Result := ExecBlock(S.Branches[I].Body);
            Exit;
          end;
        end;
        if Length(S.ElseBody) > 0 then
          Result := ExecBlock(S.ElseBody);
      end;
    skWhile:
      begin
        while ValueToBool(EvalExpr(S.Cond)) do
        begin
          Sig := ExecBlock(S.Body);
          if Sig = fsBreak then
            Break;
          Inc(FSteps);
          if FSteps > FMaxSteps then
            raise ERuntimeError.CreateFmt('Execution step limit (%d) exceeded in WHILE loop at line %d',
              [FMaxSteps, S.Line]);
        end;
      end;
    skFor:
      begin
        StartV := ValueToInt(EvalExpr(S.StartExpr));
        EndV := ValueToInt(EvalExpr(S.EndExpr));
        if Assigned(S.StepExpr) then
          StepV := ValueToInt(EvalExpr(S.StepExpr))
        else if StartV <= EndV then
          StepV := 1
        else
          StepV := -1;

        if StepV = 0 then
          raise ERuntimeError.CreateFmt('FOR loop STEP cannot be 0 at line %d', [S.Line]);

        CurV := StartV;
        while ((StepV > 0) and (CurV <= EndV)) or ((StepV < 0) and (CurV >= EndV)) do
        begin
          SetVar(S.Name, MakeInt(CurV));
          Sig := ExecBlock(S.Body);
          if Sig = fsBreak then
            Break;
          CurV := CurV + StepV;
          Inc(FSteps);
          if FSteps > FMaxSteps then
            raise ERuntimeError.CreateFmt('Execution step limit (%d) exceeded in FOR loop at line %d',
              [FMaxSteps, S.Line]);
        end;
      end;
    skRepeat:
      begin
        RepeatCount := ValueToInt(EvalExpr(S.StartExpr));
        CurV := 1;
        while CurV <= RepeatCount do
        begin
          Sig := ExecBlock(S.Body);
          if Sig = fsBreak then
            Break;
          Inc(CurV);
          Inc(FSteps);
          if FSteps > FMaxSteps then
            raise ERuntimeError.CreateFmt('Execution step limit (%d) exceeded in REPEAT loop at line %d',
              [FMaxSteps, S.Line]);
        end;
      end;
    skForEachLine:
      begin
        LineIdx := 1;
        while LineIdx <= FBuffer.LineCount do
        begin
          FBuffer.GotoPos(LineIdx, 1);
          CountBefore := FBuffer.LineCount;
          Sig := ExecBlock(S.Body);
          if Sig = fsBreak then
            Break;
          Delta := FBuffer.LineCount - CountBefore;
          LineIdx := LineIdx + 1 + Delta;
          if LineIdx < 1 then
            LineIdx := 1;
          Inc(FSteps);
          if FSteps > FMaxSteps then
            raise ERuntimeError.CreateFmt('Execution step limit (%d) exceeded in FOREACH_LINE loop at line %d',
              [FMaxSteps, S.Line]);
        end;
      end;
  end;
end;

procedure TInterpreter.ExecCommand(S: TStmt);
var
  Count: Integer;
  Val: TScriptValue;
  StrArg: string;
begin
  case S.CommandKind of
    // Whole-text movement
    cmdTop:
      FBuffer.MoveTop;
    cmdBottom:
      FBuffer.MoveBottom;
    cmdGotoLine:
      FBuffer.GotoLine(ValueToInt(EvalExpr(S.Args[0])));
    cmdGotoCol:
      FBuffer.GotoCol(ValueToInt(EvalExpr(S.Args[0])));
    cmdGoto:
      FBuffer.GotoPos(ValueToInt(EvalExpr(S.Args[0])), ValueToInt(EvalExpr(S.Args[1])));
    cmdMoveUp:
      begin
        if Length(S.Args) = 1 then Count := ValueToInt(EvalExpr(S.Args[0])) else Count := 1;
        FBuffer.MoveUp(Count);
      end;
    cmdMoveDown:
      begin
        if Length(S.Args) = 1 then Count := ValueToInt(EvalExpr(S.Args[0])) else Count := 1;
        FBuffer.MoveDown(Count);
      end;
    cmdNextLine:
      FBuffer.NextLine;
    cmdPrevLine:
      FBuffer.PrevLine;

    // Current-row movement
    cmdLineStart:
      FBuffer.LineStart;
    cmdLineEnd:
      FBuffer.LineEnd;
    cmdMoveLeft:
      begin
        if Length(S.Args) = 1 then Count := ValueToInt(EvalExpr(S.Args[0])) else Count := 1;
        FBuffer.MoveLeft(Count);
      end;
    cmdMoveRight:
      begin
        if Length(S.Args) = 1 then Count := ValueToInt(EvalExpr(S.Args[0])) else Count := 1;
        FBuffer.MoveRight(Count);
      end;
    cmdNextWord:
      begin
        if Length(S.Args) = 1 then Count := ValueToInt(EvalExpr(S.Args[0])) else Count := 1;
        FBuffer.NextWord(Count);
      end;
    cmdPrevWord:
      begin
        if Length(S.Args) = 1 then Count := ValueToInt(EvalExpr(S.Args[0])) else Count := 1;
        FBuffer.PrevWord(Count);
      end;
    cmdSkipWs:
      FBuffer.SkipWhitespace;

    // Insertion & deletion
    cmdInsert:
      FBuffer.InsertText(ValueToString(EvalExpr(S.Args[0])));
    cmdInsertChar:
      begin
        Val := EvalExpr(S.Args[0]);
        if Val.Kind = vkInt then
          FBuffer.InsertChar(Chr(Byte(Val.IntVal and $FF)))
        else
        begin
          StrArg := ValueToString(Val);
          if StrArg <> '' then
            FBuffer.InsertText(FirstUTF8Char(StrArg));
        end;
      end;
    cmdNewline:
      FBuffer.InsertNewline;
    cmdInsertLine:
      FBuffer.InsertLineBelow(ValueToString(EvalExpr(S.Args[0])));
    cmdPrependLine:
      FBuffer.PrependLineAbove(ValueToString(EvalExpr(S.Args[0])));
    cmdAppendLine:
      FBuffer.AppendLineToEnd(ValueToString(EvalExpr(S.Args[0])));
    cmdDeleteChar:
      begin
        if Length(S.Args) = 1 then Count := ValueToInt(EvalExpr(S.Args[0])) else Count := 1;
        FBuffer.DeleteCharsForward(Count);
      end;
    cmdBackspace:
      begin
        if Length(S.Args) = 1 then Count := ValueToInt(EvalExpr(S.Args[0])) else Count := 1;
        FBuffer.BackspaceChars(Count);
      end;
    cmdDeleteLine:
      begin
        if Length(S.Args) = 1 then Count := ValueToInt(EvalExpr(S.Args[0])) else Count := 1;
        FBuffer.DeleteLines(Count);
      end;
    cmdClearLine:
      FBuffer.ClearLine;
    cmdTrimLine:
      FBuffer.TrimCurrentLine;

    // Find & Replace
    cmdFind:
      FBuffer.FindForward(ValueToString(EvalExpr(S.Args[0])));
    cmdFindPrev:
      FBuffer.FindBackward(ValueToString(EvalExpr(S.Args[0])));
    cmdFindInLine:
      FBuffer.FindInLine(ValueToString(EvalExpr(S.Args[0])));
    cmdReplace:
      FBuffer.ReplaceNext(
        ValueToString(EvalExpr(S.Args[0])),
        ValueToString(EvalExpr(S.Args[1]))
      );
    cmdReplaceAll:
      FBuffer.ReplaceAll(
        ValueToString(EvalExpr(S.Args[0])),
        ValueToString(EvalExpr(S.Args[1]))
      );
    cmdReplaceLine:
      FBuffer.ReplaceInLine(
        ValueToString(EvalExpr(S.Args[0])),
        ValueToString(EvalExpr(S.Args[1]))
      );
  else
    raise ERuntimeError.CreateFmt('Unknown command "%s" at line %d, col %d', [S.Name, S.Line, S.Col]);
  end;
end;

end.
