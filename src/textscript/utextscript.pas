unit uTextScript;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, uBuffer, uAST, uLexer, uParser, uInterpreter;

type

  { TTextScript }

  TTextScript = class
  private
    Buf: TTextBuffer;
    Interp: TInterpreter;
    Parser: TParser;
    ProgramAST: TStmtArray;


  public
    constructor Create;
    destructor Destroy; override;
    function LoadScript(const Script: string): string;
    function Execute(const Input:string): string;

  end;

implementation

{ TTextScript }

constructor TTextScript.Create;
begin
  Buf    := TTextBuffer.Create;
  Interp := TInterpreter.Create(Buf);
  Parser := nil;
  ProgramAST := nil;
end;

destructor TTextScript.Destroy;
begin
  Parser.Free;
  Interp.Free;
  Buf.Free;
  FreeStmtArray(ProgramAST);
  ProgramAST := nil;
  inherited Destroy;
end;

function TTextScript.LoadScript(const Script: string): string;
var
  Tokens: TTokenArray;
begin
  if Assigned(Parser) then
    Parser.Free;
  Tokens     := Tokenize(Script);
  Parser     := TParser.Create(Tokens);
  ProgramAST := Parser.ParseProgram;
  Tokens := nil;

end;

function TTextScript.Execute(const Input: string): string;
begin
  Buf.LoadFromString(Input);
  Interp.MaxSteps := -1;// MaxStepsLimit;
  Interp.TraceEnabled := false;// TraceMode;
  Interp.Execute(ProgramAST);
  Result := Buf.AsString;
end;

end.
