{
  TextScript FreePascal Interpreter - Recursive-Descent Parser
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
unit uParser;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, uAST, uLexer;

type
  EParserError = class(Exception);

  TParser = class
  private
    FTokens: TTokenArray;
    FPos: Integer;
    function Peek(Offset: Integer = 0): TToken;
    function Advance: TToken;
    function Match(Kind: TTokenKind): Boolean;
    procedure Expect(Kind: TTokenKind; const Msg: string);
    procedure SkipNewlines;

    function ParseBlock(StopKinds: TTokenSet): TStmtArray;
    function ParseStatement: TStmt;
    function ParseSet: TStmt;
    function ParseIf: TStmt;
    function ParseWhile: TStmt;
    function ParseFor: TStmt;
    function ParseRepeat: TStmt;
    function ParseForEachLine: TStmt;
    function ParsePrint: TStmt;
    function ParseCommand: TStmt;

    function ParseExpression: TExpr;
    function ParseOr: TExpr;
    function ParseAnd: TExpr;
    function ParseEquality: TExpr;
    function ParseComparison: TExpr;
    function ParseTerm: TExpr;
    function ParseFactor: TExpr;
    function ParseUnary: TExpr;
    function ParsePrimary: TExpr;
  public
    constructor Create(const Tokens: TTokenArray);
    function ParseProgram: TStmtArray;
  end;

implementation

const
  StatementStops: TTokenSet = [
    tkNewline, tkEOF, tkKwEndIf, tkKwElseIf, tkKwElse,
    tkKwEndWhile, tkKwEndFor, tkKwEndRepeat, tkKwEndForEach
  ];
  EqualityTokens: TTokenSet = [tkAssign, tkEq, tkNeq];
  ComparisonTokens: TTokenSet = [tkLt, tkLte, tkGt, tkGte];
  TermTokens: TTokenSet = [tkPlus, tkMinus];
  FactorTokens: TTokenSet = [tkStar, tkSlash, tkKwMod];
  UnaryTokens: TTokenSet = [tkMinus, tkKwNot];

constructor TParser.Create(const Tokens: TTokenArray);
begin
  inherited Create;
  FTokens := Tokens;
  FPos := 0;
end;

function TParser.Peek(Offset: Integer): TToken;
var
  Idx: Integer;
begin
  Idx := FPos + Offset;
  if (Idx >= 0) and (Idx <= High(FTokens)) then
    Result := FTokens[Idx]
  else
    Result := FTokens[High(FTokens)];
end;

function TParser.Advance: TToken;
begin
  Result := Peek(0);
  if FPos < High(FTokens) then
    Inc(FPos);
end;

function TParser.Match(Kind: TTokenKind): Boolean;
begin
  if Peek.Kind = Kind then
  begin
    Advance;
    Result := True;
  end
  else
    Result := False;
end;

procedure TParser.Expect(Kind: TTokenKind; const Msg: string);
var
  T: TToken;
begin
  T := Peek;
  if T.Kind <> Kind then
    raise EParserError.CreateFmt('%s (got "%s" at line %d, col %d)', [Msg, T.Lexeme, T.Line, T.Col]);
  Advance;
end;

procedure TParser.SkipNewlines;
begin
  while Peek.Kind = tkNewline do
    Advance;
end;

function TParser.ParseProgram: TStmtArray;
begin
  Result := ParseBlock([tkEOF]);
end;

function TParser.ParseBlock(StopKinds: TTokenSet): TStmtArray;
var
  Count: Integer;
  S: TStmt;
  EffectiveStops: TTokenSet;
begin
  Result := nil;
  Count := 0;
  EffectiveStops := StopKinds + [tkEOF];
  SkipNewlines;
  try
    while not (Peek.Kind in EffectiveStops) do
    begin
      S := ParseStatement;
      SetLength(Result, Count + 1);
      Result[Count] := S;
      Inc(Count);
      if not (Peek.Kind in EffectiveStops) then
      begin
        if Peek.Kind = tkNewline then
          SkipNewlines
        else
          raise EParserError.CreateFmt('Expected newline after statement (got "%s" at line %d, col %d)',
            [Peek.Lexeme, Peek.Line, Peek.Col]);
      end
      else
        SkipNewlines;
    end;
  except
    FreeStmtArray(Result);
    raise;
  end;
end;

function TParser.ParseStatement: TStmt;
var
  T: TToken;
begin
  T := Peek;
  case T.Kind of
    tkKwSet, tkKwLet: Result := ParseSet;
    tkKwIf: Result := ParseIf;
    tkKwWhile: Result := ParseWhile;
    tkKwFor: Result := ParseFor;
    tkKwRepeat: Result := ParseRepeat;
    tkKwForEachLine: Result := ParseForEachLine;
    tkKwPrint: Result := ParsePrint;
    tkKwBreak:
      begin
        Advance;
        Result := TStmt.Create;
        Result.Kind := skBreak;
        Result.Line := T.Line;
        Result.Col := T.Col;
      end;
    tkKwContinue:
      begin
        Advance;
        Result := TStmt.Create;
        Result.Kind := skContinue;
        Result.Line := T.Line;
        Result.Col := T.Col;
      end;
    tkIdent: Result := ParseCommand;
  else
    raise EParserError.CreateFmt('Unexpected token "%s" at line %d, col %d', [T.Lexeme, T.Line, T.Col]);
  end;
end;

function TParser.ParseSet: TStmt;
var
  Kw, NameTok: TToken;
begin
  Kw := Advance;
  NameTok := Peek;
  if NameTok.Kind <> tkIdent then
    raise EParserError.CreateFmt('Expected variable name after %s at line %d, col %d',
      [Kw.Lexeme, NameTok.Line, NameTok.Col]);
  Advance;
  Expect(tkAssign, 'Expected "=" in variable assignment');
  Result := TStmt.Create;
  try
    Result.Kind := skAssign;
    Result.Line := Kw.Line;
    Result.Col := Kw.Col;
    Result.Name := UpperCase(NameTok.Lexeme);
    SetLength(Result.Args, 1);
    Result.Args[0] := ParseExpression;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseIf: TStmt;
var
  IfTok: TToken;
  BranchCount: Integer;
begin
  IfTok := Advance; // IF
  Result := TStmt.Create;
  try
    Result.Kind := skIf;
    Result.Line := IfTok.Line;
    Result.Col := IfTok.Col;

    BranchCount := 1;
    SetLength(Result.Branches, BranchCount);
    Result.Branches[0].Condition := ParseExpression;
    Expect(tkKwThen, 'Expected THEN after IF condition');
    Result.Branches[0].Body := ParseBlock([tkKwElseIf, tkKwElse, tkKwEndIf]);

    while Match(tkKwElseIf) do
    begin
      Inc(BranchCount);
      SetLength(Result.Branches, BranchCount);
      Result.Branches[BranchCount - 1].Condition := ParseExpression;
      Expect(tkKwThen, 'Expected THEN after ELSEIF condition');
      Result.Branches[BranchCount - 1].Body := ParseBlock([tkKwElseIf, tkKwElse, tkKwEndIf]);
    end;

    if Match(tkKwElse) then
      Result.ElseBody := ParseBlock([tkKwEndIf]);

    Expect(tkKwEndIf, 'Expected ENDIF to close IF block');
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseWhile: TStmt;
var
  WTok: TToken;
begin
  WTok := Advance; // WHILE
  Result := TStmt.Create;
  try
    Result.Kind := skWhile;
    Result.Line := WTok.Line;
    Result.Col := WTok.Col;
    Result.Cond := ParseExpression;
    Expect(tkKwDo, 'Expected DO after WHILE condition');
    Result.Body := ParseBlock([tkKwEndWhile]);
    Expect(tkKwEndWhile, 'Expected ENDWHILE to close WHILE loop');
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseFor: TStmt;
var
  FTok, VarTok: TToken;
begin
  FTok := Advance; // FOR
  VarTok := Peek;
  if VarTok.Kind <> tkIdent then
    raise EParserError.CreateFmt('Expected loop variable after FOR at line %d, col %d',
      [VarTok.Line, VarTok.Col]);
  Advance;
  Expect(tkAssign, 'Expected "=" in FOR loop');
  Result := TStmt.Create;
  try
    Result.Kind := skFor;
    Result.Line := FTok.Line;
    Result.Col := FTok.Col;
    Result.Name := UpperCase(VarTok.Lexeme);
    Result.StartExpr := ParseExpression;
    Expect(tkKwTo, 'Expected TO in FOR loop');
    Result.EndExpr := ParseExpression;
    if Match(tkKwStep) then
      Result.StepExpr := ParseExpression;
    Expect(tkKwDo, 'Expected DO in FOR loop');
    Result.Body := ParseBlock([tkKwEndFor]);
    Expect(tkKwEndFor, 'Expected ENDFOR to close FOR loop');
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseRepeat: TStmt;
var
  RTok: TToken;
begin
  RTok := Advance; // REPEAT
  Result := TStmt.Create;
  try
    Result.Kind := skRepeat;
    Result.Line := RTok.Line;
    Result.Col := RTok.Col;
    Result.StartExpr := ParseExpression;
    Expect(tkKwTimes, 'Expected TIMES after REPEAT count');
    Result.Body := ParseBlock([tkKwEndRepeat]);
    Expect(tkKwEndRepeat, 'Expected ENDREPEAT to close REPEAT loop');
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseForEachLine: TStmt;
var
  FTok: TToken;
begin
  FTok := Advance; // FOREACH_LINE
  Result := TStmt.Create;
  try
    Result.Kind := skForEachLine;
    Result.Line := FTok.Line;
    Result.Col := FTok.Col;
    if Peek.Kind = tkKwDo then
      Advance;
    Result.Body := ParseBlock([tkKwEndForEach]);
    Expect(tkKwEndForEach, 'Expected ENDFOREACH to close FOREACH_LINE loop');
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParsePrint: TStmt;
var
  PTok: TToken;
begin
  PTok := Advance; // PRINT
  Result := TStmt.Create;
  try
    Result.Kind := skPrint;
    Result.Line := PTok.Line;
    Result.Col := PTok.Col;
    SetLength(Result.Args, 1);
    Result.Args[0] := ParseExpression;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseCommand: TStmt;
var
  CmdTok: TToken;
  CmdKind: TCommandKind;
  ArgCount, MinArgs, MaxArgs: Integer;
begin
  CmdTok := Advance;
  CmdKind := LookupCommand(CmdTok.Lexeme);
  if not (CmdKind in ValidCommands) then
    raise EParserError.CreateFmt('Unknown command "%s" at line %d, col %d',
      [CmdTok.Lexeme, CmdTok.Line, CmdTok.Col]);

  Result := TStmt.Create;
  try
    Result.Kind := skCommand;
    Result.CommandKind := CmdKind;
    Result.Line := CmdTok.Line;
    Result.Col := CmdTok.Col;
    Result.Name := UpperCase(CmdTok.Lexeme);
    ArgCount := 0;

    if not (Peek.Kind in StatementStops) then
    begin
      repeat
        SetLength(Result.Args, ArgCount + 1);
        Result.Args[ArgCount] := ParseExpression;
        Inc(ArgCount);
      until not Match(tkComma);
    end;

    if CmdKind in ZeroArgCommands then
    begin
      MinArgs := 0;
      MaxArgs := 0;
    end
    else if CmdKind in OneOptIntCommands then
    begin
      MinArgs := 0;
      MaxArgs := 1;
    end
    else if CmdKind in OneArgCommands then
    begin
      MinArgs := 1;
      MaxArgs := 1;
    end
    else if CmdKind in TwoArgCommands then
    begin
      MinArgs := 2;
      MaxArgs := 2;
    end
    else
    begin
      MinArgs := 0;
      MaxArgs := 0;
    end;

    if (ArgCount < MinArgs) or (ArgCount > MaxArgs) then
      raise EParserError.CreateFmt('Command %s expects %d..%d argument(s), got %d at line %d, col %d',
        [UpperCase(CmdTok.Lexeme), MinArgs, MaxArgs, ArgCount, CmdTok.Line, CmdTok.Col]);
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseExpression: TExpr;
begin
  Result := ParseOr;
end;

function TParser.ParseOr: TExpr;
var
  OpTok: TToken;
  Node: TExpr;
begin
  Result := ParseAnd;
  try
    while Peek.Kind = tkKwOr do
    begin
      OpTok := Advance;
      Node := TExpr.Create;
      Node.Kind := ekBinary;
      Node.Line := OpTok.Line;
      Node.Col := OpTok.Col;
      Node.BinOp := bopOr;
      Node.Left := Result;
      Result := Node;
      Node.Right := ParseAnd;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseAnd: TExpr;
var
  OpTok: TToken;
  Node: TExpr;
begin
  Result := ParseEquality;
  try
    while Peek.Kind = tkKwAnd do
    begin
      OpTok := Advance;
      Node := TExpr.Create;
      Node.Kind := ekBinary;
      Node.Line := OpTok.Line;
      Node.Col := OpTok.Col;
      Node.BinOp := bopAnd;
      Node.Left := Result;
      Result := Node;
      Node.Right := ParseEquality;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseEquality: TExpr;
var
  OpTok: TToken;
  Node: TExpr;
begin
  Result := ParseComparison;
  try
    while Peek.Kind in EqualityTokens do
    begin
      OpTok := Advance;
      Node := TExpr.Create;
      Node.Kind := ekBinary;
      Node.Line := OpTok.Line;
      Node.Col := OpTok.Col;
      if OpTok.Kind = tkNeq then
        Node.BinOp := bopNeq
      else
        Node.BinOp := bopEq;
      Node.Left := Result;
      Result := Node;
      Node.Right := ParseComparison;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseComparison: TExpr;
var
  OpTok: TToken;
  Node: TExpr;
begin
  Result := ParseTerm;
  try
    while Peek.Kind in ComparisonTokens do
    begin
      OpTok := Advance;
      Node := TExpr.Create;
      Node.Kind := ekBinary;
      Node.Line := OpTok.Line;
      Node.Col := OpTok.Col;
      case OpTok.Kind of
        tkLt:  Node.BinOp := bopLt;
        tkLte: Node.BinOp := bopLte;
        tkGt:  Node.BinOp := bopGt;
        tkGte: Node.BinOp := bopGte;
      end;
      Node.Left := Result;
      Result := Node;
      Node.Right := ParseTerm;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseTerm: TExpr;
var
  OpTok: TToken;
  Node: TExpr;
begin
  Result := ParseFactor;
  try
    while Peek.Kind in TermTokens do
    begin
      OpTok := Advance;
      Node := TExpr.Create;
      Node.Kind := ekBinary;
      Node.Line := OpTok.Line;
      Node.Col := OpTok.Col;
      if OpTok.Kind = tkPlus then
        Node.BinOp := bopAdd
      else
        Node.BinOp := bopSub;
      Node.Left := Result;
      Result := Node;
      Node.Right := ParseFactor;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseFactor: TExpr;
var
  OpTok: TToken;
  Node: TExpr;
begin
  Result := ParseUnary;
  try
    while Peek.Kind in FactorTokens do
    begin
      OpTok := Advance;
      Node := TExpr.Create;
      Node.Kind := ekBinary;
      Node.Line := OpTok.Line;
      Node.Col := OpTok.Col;
      case OpTok.Kind of
        tkStar:  Node.BinOp := bopMul;
        tkSlash: Node.BinOp := bopDiv;
        tkKwMod: Node.BinOp := bopMod;
      end;
      Node.Left := Result;
      Result := Node;
      Node.Right := ParseUnary;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TParser.ParseUnary: TExpr;
var
  OpTok: TToken;
begin
  if Peek.Kind in UnaryTokens then
  begin
    OpTok := Advance;
    Result := TExpr.Create;
    try
      Result.Kind := ekUnary;
      Result.Line := OpTok.Line;
      Result.Col := OpTok.Col;
      if OpTok.Kind = tkKwNot then
        Result.UnaryOp := uopNot
      else
        Result.UnaryOp := uopNeg;
      Result.Left := ParseUnary();
    except
      Result.Free;
      raise;
    end;
  end
  else
    Result := ParsePrimary;
end;

function TParser.ParsePrimary: TExpr;
var
  T: TToken;
  ArgCount: Integer;
  FnKind: TBuiltinFuncKind;
begin
  T := Peek;
  case T.Kind of
    tkIntLit:
      begin
        Advance;
        Result := TExpr.Create;
        Result.Kind := ekLiteral;
        Result.Line := T.Line;
        Result.Col := T.Col;
        Result.LitVal := MakeInt(T.IntVal);
      end;
    tkStrLit:
      begin
        Advance;
        Result := TExpr.Create;
        Result.Kind := ekLiteral;
        Result.Line := T.Line;
        Result.Col := T.Col;
        Result.LitVal := MakeStr(T.Lexeme);
      end;
    tkKwTrue:
      begin
        Advance;
        Result := TExpr.Create;
        Result.Kind := ekLiteral;
        Result.Line := T.Line;
        Result.Col := T.Col;
        Result.LitVal := MakeBool(True);
      end;
    tkKwFalse:
      begin
        Advance;
        Result := TExpr.Create;
        Result.Kind := ekLiteral;
        Result.Line := T.Line;
        Result.Col := T.Col;
        Result.LitVal := MakeBool(False);
      end;
    tkLParen:
      begin
        Advance;
        Result := ParseExpression;
        try
          Expect(tkRParen, 'Expected ")" after expression');
        except
          Result.Free;
          raise;
        end;
      end;
    tkIdent:
      begin
        Advance;
        if Match(tkLParen) then
        begin
          FnKind := LookupBuiltinFunc(T.Lexeme);
          if FnKind = bfUnknown then
            raise EParserError.CreateFmt('Unknown function "%s" at line %d, col %d', [T.Lexeme, T.Line, T.Col]);
          Result := TExpr.Create;
          try
            Result.Kind := ekCall;
            Result.Line := T.Line;
            Result.Col := T.Col;
            Result.Name := UpperCase(T.Lexeme);
            Result.BuiltinFunc := FnKind;
            ArgCount := 0;
            if Peek.Kind <> tkRParen then
            begin
              repeat
                SetLength(Result.Args, ArgCount + 1);
                Result.Args[ArgCount] := ParseExpression;
                Inc(ArgCount);
              until not Match(tkComma);
            end;
            Expect(tkRParen, 'Expected ")" after function arguments');
          except
            Result.Free;
            raise;
          end;
        end
        else
        begin
          Result := TExpr.Create;
          Result.Kind := ekVar;
          Result.Line := T.Line;
          Result.Col := T.Col;
          Result.Name := UpperCase(T.Lexeme);
          Result.BuiltinVar := LookupBuiltinVar(T.Lexeme);
        end;
      end;
  else
    raise EParserError.CreateFmt('Unexpected expression token "%s" at line %d, col %d',
      [T.Lexeme, T.Line, T.Col]);
  end;
end;

end.
