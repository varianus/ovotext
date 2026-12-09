{
  TextScript FreePascal Interpreter - AST & Value Definitions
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
unit uAST;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes;

type
  TValueKind = (vkInt, vkStr, vkBool);

  TScriptValue = record
    Kind: TValueKind;
    IntVal: Int64;
    StrVal: string;
    BoolVal: Boolean;
  end;

  TTokenKind = (
    tkEOF, tkNewline,
    tkIdent, tkIntLit, tkStrLit,
    tkAssign, // =
    tkPlus, tkMinus, tkStar, tkSlash,
    tkEq, tkNeq, tkLt, tkLte, tkGt, tkGte,
    tkLParen, tkRParen, tkComma,
    // Keywords
    tkKwSet, tkKwLet,
    tkKwIf, tkKwThen, tkKwElseIf, tkKwElse, tkKwEndIf,
    tkKwWhile, tkKwDo, tkKwEndWhile,
    tkKwFor, tkKwTo, tkKwStep, tkKwEndFor,
    tkKwRepeat, tkKwTimes, tkKwEndRepeat,
    tkKwForEachLine, tkKwEndForEach,
    tkKwBreak, tkKwContinue,
    tkKwAnd, tkKwOr, tkKwNot, tkKwMod,
    tkKwTrue, tkKwFalse,
    tkKwPrint
  );

  TTokenSet = set of TTokenKind;

  TToken = record
    Kind: TTokenKind;
    Lexeme: string;
    IntVal: Int64;
    Line: Integer;
    Col: Integer;
  end;

  TCommandKind = (
    cmdUnknown,
    // Whole-text movement
    cmdTop,
    cmdBottom,
    cmdGotoLine,
    cmdGotoCol,
    cmdGoto,
    cmdMoveUp,
    cmdMoveDown,
    cmdNextLine,
    cmdPrevLine,
    // Current-row movement
    cmdLineStart,
    cmdLineEnd,
    cmdMoveLeft,
    cmdMoveRight,
    cmdNextWord,
    cmdPrevWord,
    cmdSkipWs,
    // Text & character editing
    cmdInsert,
    cmdInsertChar,
    cmdNewline,
    cmdInsertLine,
    cmdPrependLine,
    cmdAppendLine,
    cmdDeleteChar,
    cmdBackspace,
    cmdDeleteLine,
    cmdClearLine,
    cmdTrimLine,
    // Find & replace
    cmdFind,
    cmdFindPrev,
    cmdFindInLine,
    cmdReplace,
    cmdReplaceAll,
    cmdReplaceLine
  );

  TCommandSet = set of TCommandKind;

  TBuiltinVarKind = (
    bvNone,
    bvLine,
    bvCol,
    bvLineCount,
    bvLineLen,
    bvAtEOF,
    bvAtEOL,
    bvAtSOL,
    bvFound,
    bvFoundEndCol,
    bvReplaced,
    bvCurChar,
    bvCurLine
  );

  TBuiltinFuncKind = (
    bfUnknown,
    bfLen,
    bfUpper,
    bfLower,
    bfTrim,
    bfSubstr,
    bfContains,
    bfStartsWith,
    bfEndsWith,
    bfPos,
    bfStr,
    bfInt,
    bfChr,
    bfUtf8Chr,
    bfOrd,
    bfGetLine
  );

  TUnaryOpKind = (
    uopNeg,
    uopNot
  );

  TBinOpKind = (
    bopOr,
    bopAnd,
    bopEq,
    bopNeq,
    bopLt,
    bopLte,
    bopGt,
    bopGte,
    bopAdd,
    bopSub,
    bopMul,
    bopDiv,
    bopMod
  );

  TExprKind = (
    ekLiteral,
    ekVar,
    ekUnary,
    ekBinary,
    ekCall
  );

  TExpr = class
  public
    Kind: TExprKind;
    Line: Integer;
    Col: Integer;
    LitVal: TScriptValue;
    Name: string;
    BuiltinVar: TBuiltinVarKind;
    BuiltinFunc: TBuiltinFuncKind;
    UnaryOp: TUnaryOpKind;
    BinOp: TBinOpKind;
    Left: TExpr;
    Right: TExpr;
    Args: array of TExpr;
    destructor Destroy; override;
  end;

  TStmtKind = (
    skCommand,
    skAssign,
    skIf,
    skWhile,
    skFor,
    skRepeat,
    skForEachLine,
    skBreak,
    skContinue,
    skPrint
  );

  TStmt = class;
  TStmtArray = array of TStmt;

  TIfBranch = record
    Condition: TExpr;
    Body: TStmtArray;
  end;

  TStmt = class
  public
    Kind: TStmtKind;
    CommandKind: TCommandKind;
    Line: Integer;
    Col: Integer;
    Name: string; // command name or variable name
    Args: array of TExpr;
    Branches: array of TIfBranch;
    ElseBody: TStmtArray;
    Cond: TExpr;
    StartExpr: TExpr;
    EndExpr: TExpr;
    StepExpr: TExpr;
    Body: TStmtArray;
    destructor Destroy; override;
  end;

const
  ValidCommands: TCommandSet = [cmdTop..cmdReplaceLine];

  ZeroArgCommands: TCommandSet = [
    cmdTop, cmdBottom, cmdNextLine, cmdPrevLine,
    cmdLineStart, cmdLineEnd, cmdSkipWs,
    cmdNewline, cmdClearLine, cmdTrimLine
  ];

  OneOptIntCommands: TCommandSet = [
    cmdMoveUp, cmdMoveDown, cmdMoveLeft, cmdMoveRight,
    cmdNextWord, cmdPrevWord,
    cmdDeleteChar, cmdBackspace, cmdDeleteLine
  ];

  OneArgCommands: TCommandSet = [
    cmdGotoLine, cmdGotoCol,
    cmdInsert, cmdInsertChar, cmdInsertLine, cmdPrependLine, cmdAppendLine,
    cmdFind, cmdFindPrev, cmdFindInLine
  ];

  TwoArgCommands: TCommandSet = [
    cmdGoto, cmdReplace, cmdReplaceAll, cmdReplaceLine
  ];

function MakeInt(V: Int64): TScriptValue;
function MakeStr(const V: string): TScriptValue;
function MakeBool(V: Boolean): TScriptValue;
function ValueToString(const V: TScriptValue): string;
function ValueToInt(const V: TScriptValue): Int64;
function ValueToBool(const V: TScriptValue): Boolean;

function LookupCommand(const Name: string): TCommandKind;
function LookupBuiltinVar(const Name: string): TBuiltinVarKind;
function LookupBuiltinFunc(const Name: string): TBuiltinFuncKind;
procedure FreeStmtArray(var Stmts: TStmtArray);

implementation

function LookupCommand(const Name: string): TCommandKind;
begin
  case UpperCase(Name) of
    'TOP':          Result := cmdTop;
    'BOTTOM':       Result := cmdBottom;
    'GOTO_LINE',
    'GOTOLINE':     Result := cmdGotoLine;
    'GOTO_COL',
    'GOTOCOL':      Result := cmdGotoCol;
    'GOTO':         Result := cmdGoto;
    'MOVE_UP',
    'UP':           Result := cmdMoveUp;
    'MOVE_DOWN',
    'DOWN':         Result := cmdMoveDown;
    'NEXT_LINE':    Result := cmdNextLine;
    'PREV_LINE':    Result := cmdPrevLine;
    'LINE_START',
    'HOME':         Result := cmdLineStart;
    'LINE_END',
    'END':          Result := cmdLineEnd;
    'MOVE_LEFT',
    'LEFT':         Result := cmdMoveLeft;
    'MOVE_RIGHT',
    'RIGHT':        Result := cmdMoveRight;
    'NEXT_WORD':    Result := cmdNextWord;
    'PREV_WORD':    Result := cmdPrevWord;
    'SKIP_WS':      Result := cmdSkipWs;
    'INSERT':       Result := cmdInsert;
    'INSERT_CHAR':  Result := cmdInsertChar;
    'NEWLINE':      Result := cmdNewline;
    'INSERT_LINE':  Result := cmdInsertLine;
    'PREPEND_LINE': Result := cmdPrependLine;
    'APPEND_LINE':  Result := cmdAppendLine;
    'DELETE_CHAR',
    'DEL_CHAR',
    'DELETE':       Result := cmdDeleteChar;
    'BACKSPACE':    Result := cmdBackspace;
    'DELETE_LINE':  Result := cmdDeleteLine;
    'CLEAR_LINE':   Result := cmdClearLine;
    'TRIM_LINE':    Result := cmdTrimLine;
    'FIND',
    'FIND_NEXT':    Result := cmdFind;
    'FIND_PREV':    Result := cmdFindPrev;
    'FIND_IN_LINE': Result := cmdFindInLine;
    'REPLACE':      Result := cmdReplace;
    'REPLACE_ALL':  Result := cmdReplaceAll;
    'REPLACE_LINE': Result := cmdReplaceLine;
  else
    Result := cmdUnknown;
  end;
end;

function LookupBuiltinVar(const Name: string): TBuiltinVarKind;
begin
  case UpperCase(Name) of
    'LINE':          Result := bvLine;
    'COL':           Result := bvCol;
    'LINE_COUNT',
    'LINES':         Result := bvLineCount;
    'LINE_LEN':      Result := bvLineLen;
    'AT_EOF':        Result := bvAtEOF;
    'AT_EOL':        Result := bvAtEOL;
    'AT_SOL':        Result := bvAtSOL;
    'FOUND':         Result := bvFound;
    'FOUND_END_COL': Result := bvFoundEndCol;
    'REPLACED':      Result := bvReplaced;
    'CUR_CHAR':      Result := bvCurChar;
    'CUR_LINE':      Result := bvCurLine;
  else
    Result := bvNone;
  end;
end;

function LookupBuiltinFunc(const Name: string): TBuiltinFuncKind;
begin
  case UpperCase(Name) of
    'LEN':         Result := bfLen;
    'UPPER':       Result := bfUpper;
    'LOWER':       Result := bfLower;
    'TRIM':        Result := bfTrim;
    'SUBSTR':      Result := bfSubstr;
    'CONTAINS':    Result := bfContains;
    'STARTS_WITH': Result := bfStartsWith;
    'ENDS_WITH':   Result := bfEndsWith;
    'POS':         Result := bfPos;
    'STR':         Result := bfStr;
    'INT':         Result := bfInt;
    'CHR':         Result := bfChr;
    'UTF8_CHR',
    'UCHR':        Result := bfUtf8Chr;
    'ORD':         Result := bfOrd;
    'GET_LINE':    Result := bfGetLine;
  else
    Result := bfUnknown;
  end;
end;

function MakeInt(V: Int64): TScriptValue;
begin
  Result.Kind := vkInt;
  Result.IntVal := V;
  Result.StrVal := '';
  Result.BoolVal := V <> 0;
end;

function MakeStr(const V: string): TScriptValue;
begin
  Result.Kind := vkStr;
  Result.StrVal := V;
  Result.IntVal := 0;
  Result.BoolVal := V <> '';
end;

function MakeBool(V: Boolean): TScriptValue;
begin
  Result.Kind := vkBool;
  Result.BoolVal := V;
  Result.IntVal := Ord(V);
  Result.StrVal := '';
end;

function ValueToString(const V: TScriptValue): string;
begin
  case V.Kind of
    vkInt: Result := IntToStr(V.IntVal);
    vkStr: Result := V.StrVal;
    vkBool: if V.BoolVal then Result := 'true' else Result := 'false';
  end;
end;

function ValueToInt(const V: TScriptValue): Int64;
begin
  case V.Kind of
    vkInt: Result := V.IntVal;
    vkBool: Result := Ord(V.BoolVal);
    vkStr: Result := StrToInt64Def(Trim(V.StrVal), 0);
  end;
end;

function ValueToBool(const V: TScriptValue): Boolean;
begin
  case V.Kind of
    vkBool: Result := V.BoolVal;
    vkInt: Result := V.IntVal <> 0;
    vkStr: Result := V.StrVal <> '';
  end;
end;

destructor TExpr.Destroy;
var
  I: Integer;
begin
  Left.Free;
  Right.Free;
  for I := 0 to High(Args) do
    Args[I].Free;
  inherited Destroy;
end;

destructor TStmt.Destroy;
var
  I, J: Integer;
begin
  for I := 0 to High(Args) do
    Args[I].Free;
  for I := 0 to High(Branches) do
  begin
    Branches[I].Condition.Free;
    for J := 0 to High(Branches[I].Body) do
      Branches[I].Body[J].Free;
  end;
  for I := 0 to High(ElseBody) do
    ElseBody[I].Free;
  Cond.Free;
  StartExpr.Free;
  EndExpr.Free;
  StepExpr.Free;
  for I := 0 to High(Body) do
    Body[I].Free;
  inherited Destroy;
end;

procedure FreeStmtArray(var Stmts: TStmtArray);
var
  I: Integer;
begin
  for I := 0 to High(Stmts) do
    Stmts[I].Free;
  Stmts := nil;
end;

end.
