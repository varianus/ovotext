{-------------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either express or implied. See the License for
the specific language governing rights and limitations under the License.

The Original Code is: SynHighlighterSML.pas, released 2000-04-17.
The Original Code is based on the dmMLSyn.pas file from the
mwEdit component suite by Martin Waldenburg and other developers, the Initial
Author of this file is David H. Muir.
All Rights Reserved.

Contributors to the SynEdit and mwEdit projects are listed in the
Contributors.txt file.

Alternatively, the contents of this file may be used under the terms of the
GNU General Public License Version 2 or later (the "GPL"), in which case
the provisions of the GPL are applicable instead of those above.
If you wish to allow use of your version of this file only under the terms
of the GPL and not to allow others to use your version of this file
under the MPL, indicate your decision by deleting the provisions above and
replace them with the notice and other provisions required by the GPL.
If you do not delete the provisions above, a recipient may use your version
of this file under either the MPL or the GPL.

$Id: SynHighlighterSml.pas,v 1.15 2005/01/28 16:53:25 maelh Exp $

You may retrieve the latest version of this file at the SynEdit home page,
located at http://SynEdit.SourceForge.net

Known Issues:
-------------------------------------------------------------------------------}
{
@abstract(Provides SynEdit with a Standard ML syntax highlighter, with extra options for the standard Basis library.)
@author(David H Muir <dhm@dmsoftware.co.uk>)
@created(1999)
@lastmod(2000-06-23)
The SynHighlighterSML.pas unit provides SynEdit text control with a Standard ML highlighter.  Many formatting attributes can
be specified, and there is an option to include extra keywords and operators only found in the Basis library, this option can
be disabled for backwards compatibility with older ML compilers that do not have support for the Basis Library.
}

unit SynHighlighterSml;

  //SynDefines.inc is the synedit.inc from laz 1.2.0 synedit package source if it has changed
  //in newer version you might need to copy it again. REmeber to redclare the syn_lazarus define.
{$I SynDefines.inc}

interface

uses
{$IFDEF SYN_CLX}
  QGraphics,
  QSynEditTypes,
  QSynEditHighlighter,
{$ELSE}
  Graphics,
  SynEditTypes,
  SynEditHighlighter,
  LazEditTextAttributes,
  LazEditHighlighter,
{$ENDIF}
  SysUtils,
  Classes;

Type
  TtkTokenKind = (tkCharacter, tkComment, tkIdentifier, tkKey, tkNull, tkNumber,
    tkOperator, tkSpace, tkString, tkSymbol, tkSyntaxError, tkUnknown);

  TProcTableProc = procedure of object;
  TRangeState = (rsUnknown, rsComment, rsMultilineString);

  PIdentFuncTableFunc = ^TIdentFuncTableFunc;
  TIdentFuncTableFunc = function: TtkTokenKind of object;

type
  TSynSMLSyn = class(TSynCustomHighlighter)
  private type
    TSynSMLAttribute = (
      attribCharacter,
      attribComment,
      attribIdentifier,
      attribKey,
      attribNumber,
      attribOperator,
      attribSpace,
      attribString,
      attribSymbol,
      attribSyntaxError
    );
  private
    fBasis: Boolean;
    fProcTable: array[#0..#255] of TProcTableProc;
    fRange: TRangeState;
    Run: LongInt;
    fStringLen: Integer;
    fToIdent: PChar;
    fTokenPos: Integer;
    FTokenID: TtkTokenKind;
    fIdentFuncTable: array[0..145] of TIdentFuncTableFunc;
    fCharacterAttri: TLazEditHighlighterAttributes;
    fCommentAttri: TLazEditHighlighterAttributes;
    fIdentifierAttri: TLazEditHighlighterAttributes;
    fKeyAttri: TLazEditHighlighterAttributes;
    fNumberAttri: TLazEditHighlighterAttributes;
    fOperatorAttri: TLazEditHighlighterAttributes;
    fSpaceAttri: TLazEditHighlighterAttributes;
    fStringAttri: TLazEditHighlighterAttributes;
    fSymbolAttri: TLazEditHighlighterAttributes;
    fSyntaxErrorAttri: TLazEditHighlighterAttributes;
    procedure SetAttribute(AnIndex: TSynSMLAttribute; AValue: TLazEditHighlighterAttributes);
    function IsValidMLCharacter: Boolean;
    function KeyHash(ToHash: PChar): Integer;
    function KeyComp(const aKey: String): Boolean;
    function Func15: TtkTokenKind;
    function Func19: TtkTokenKind;
    function Func20: TtkTokenKind;
    function Func21: TtkTokenKind;
    function Func23: TtkTokenKind;
    function Func26: TtkTokenKind;
    function Func28: TtkTokenKind;
    function Func31: TtkTokenKind;
    function Func35: TtkTokenKind;
    function Func37: TtkTokenKind;
    function Func41: TtkTokenKind;
    function Func43: TtkTokenKind;
    function Func44: TtkTokenKind;
    function Func47: TtkTokenKind;
    function Func50: TtkTokenKind;
    function Func52: TtkTokenKind;
    function Func57: TtkTokenKind;
    function Func59: TtkTokenKind;
    function Func60: TtkTokenKind;
    function Func62: TtkTokenKind;
    function Func66: TtkTokenKind;
    function Func68: TtkTokenKind;
    function Func74: TtkTokenKind;
    function Func76: TtkTokenKind;
    function Func80: TtkTokenKind;
    function Func82: TtkTokenKind;
    function Func88: TtkTokenKind;
    function Func92: TtkTokenKind;
    function Func97: TtkTokenKind;
    function Func101: TtkTokenKind;
    function Func111: TtkTokenKind;
    function Func114: TtkTokenKind;
    function Func126: TtkTokenKind;
    function Func145: TtkTokenKind;
    procedure CRProc;
    procedure CharacterProc;
    procedure ColonProc;
    procedure CommentProc;
    procedure IdentProc;
    procedure LFProc;
    procedure NullProc;
    procedure NumberProc;
    procedure OperatorProc;
    procedure RoundBracketOpenProc;
    procedure SpaceProc;
    procedure StringProc;
    procedure SymbolProc;
    procedure UnknownProc;
    procedure BasisOpProc;
    function AltFunc: TtkTokenKind;
    procedure InitIdent;
    function IdentKind(MayBe: PChar): TtkTokenKind;
    procedure MakeMethodTables;
    procedure StringEndProc;
    procedure PoundProc;
  protected
    function GetIdentChars: TSynIdentChars; override;
    function GetSampleSource: string; override;
    function GetInitialDefaultFileFilterMask: string; override;
  public
    class function GetLanguageName: string; override;
    function GetRange: Pointer; override;
    procedure ResetRange; override;
    procedure SetRange(Value: Pointer); override;
  public
    constructor Create(AOwner: TComponent); override;
    function GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
      ATkDetails: TLazEditTokenDetails = []): TLazEditTextAttribute; override;
    function GetTokenClass: TLazEditTokenClass; override;
    function GetEol: Boolean; override;
    function GetTokenID: TtkTokenKind;
    procedure InitForScanningLine; override;
    function GetToken: String; override;
    procedure GetTokenEx(out TokenStart: PChar; out TokenLength: integer); override;
    function GetTokenAttribute: TLazEditTextAttribute; override;
    function GetTokenKind: integer; override;
    function GetTokenPos: Integer; override;
    procedure Next; override;
  published
    property CharacterAttri: TLazEditHighlighterAttributes index attribCharacter read fCharacterAttri write SetAttribute;
    property CommentAttri: TLazEditHighlighterAttributes index attribComment read fCommentAttri write SetAttribute;
    property IdentifierAttri: TLazEditHighlighterAttributes index attribIdentifier read fIdentifierAttri write SetAttribute;
    property KeyAttri: TLazEditHighlighterAttributes index attribKey read fKeyAttri write SetAttribute;
    property NumberAttri: TLazEditHighlighterAttributes index attribNumber read fNumberAttri write SetAttribute;
    property OperatorAttri: TLazEditHighlighterAttributes index attribOperator read fOperatorAttri write SetAttribute;
    property SpaceAttri: TLazEditHighlighterAttributes index attribSpace read fSpaceAttri write SetAttribute;
    property StringAttri: TLazEditHighlighterAttributes index attribString read fStringAttri write SetAttribute;
    property SymbolAttri: TLazEditHighlighterAttributes index attribSymbol read fSymbolAttri write SetAttribute;
    property SyntaxErrorAttri: TLazEditHighlighterAttributes index attribSyntaxError read fSyntaxErrorAttri write SetAttribute;
    property Basis: Boolean read FBasis write FBasis default True;
  end;

implementation

uses
{$IFDEF SYN_CLX}
  QSynEditStrConst;
{$ELSE}
  SynEditStrConst, SynEditStrConstExtra;
{$ENDIF}

const
  Identifiers = [#39, '_', '0'..'9', 'a'..'z', 'A'..'Z'];

var
  mHashTable: array[#0..#255] of Integer;

procedure MakeIdentTable;
var
  I: Char;
begin
  for I := #0 to #255 do
  begin
    if I in ['_', 'A'..'Z', 'a'..'z'] then
      mHashTable[I] := Ord(UpCase(I)) - 64
    else
      mHashTable[I] := 0;
  end;
end;

function TSynSMLSyn.IsValidMLCharacter: Boolean;
var
  ASCIIStr: string;
  ASCIICode, Error: Integer;
begin
  Result := False;
  if (LinePtr[Run] = '"') then
    if (Run > 2) and (LinePtr[Run - 1] <> '\') and (LinePtr[Run - 2] = '"') then
      Result := True
    else if (Run > 3) and (LinePtr[Run - 1] = '\') and (LinePtr[Run - 2] = '\')
      and (LinePtr[Run - 3] = '"') then
      Result := True
    else if (Run > 3) and (LinePtr[Run - 1] in ['a', 'b', 'n', 'r', 't']) and
      (LinePtr[Run - 2] = '\') and (LinePtr[Run - 3] = '"') then
      Result := True
    else if (Run > 5) and (LinePtr[Run - 4] = '\') and (LinePtr[Run - 5] = '"') then
    begin
      ASCIIStr := copy(LinePtr, Run - 2, 3);
      Val(ASCIIStr, ASCIICode, Error);
      if (Error = 0) and (ASCIICode >= 0) and (ASCIICode <= 255) then
        Result := True
    end
end;

procedure TSynSMLSyn.InitIdent;
var
  I: Integer;
  pF: PIdentFuncTableFunc;
begin
  pF := PIdentFuncTableFunc(@fIdentFuncTable);
  for I := Low(fIdentFuncTable) to High(fIdentFuncTable) do begin
    pF^ := {$ifdef FPC} @ {$endif}AltFunc;
    Inc(pF);
  end;
  fIdentFuncTable[15] :=  {$IFDEF FPC}@{$ENDIF}  Func15;
  fIdentFuncTable[19] :=  {$IFDEF FPC}@{$ENDIF}  Func19;
  fIdentFuncTable[20] :=  {$IFDEF FPC}@{$ENDIF}  Func20;
  fIdentFuncTable[21] :=  {$IFDEF FPC}@{$ENDIF}  Func21;
  fIdentFuncTable[23] :=  {$IFDEF FPC}@{$ENDIF}  Func23;
  fIdentFuncTable[26] :=  {$IFDEF FPC}@{$ENDIF}  Func26;
  fIdentFuncTable[28] :=  {$IFDEF FPC}@{$ENDIF}  Func28;
  fIdentFuncTable[31] :=  {$IFDEF FPC}@{$ENDIF}  Func31;
  fIdentFuncTable[35] :=  {$IFDEF FPC}@{$ENDIF}  Func35;
  fIdentFuncTable[37] :=  {$IFDEF FPC}@{$ENDIF}  Func37;
  fIdentFuncTable[41] :=  {$IFDEF FPC}@{$ENDIF}  Func41;
  fIdentFuncTable[43] :=  {$IFDEF FPC}@{$ENDIF}  Func43;
  fIdentFuncTable[44] :=  {$IFDEF FPC}@{$ENDIF}  Func44;
  fIdentFuncTable[47] :=  {$IFDEF FPC}@{$ENDIF}  Func47;
  fIdentFuncTable[50] :=  {$IFDEF FPC}@{$ENDIF}  Func50;
  fIdentFuncTable[52] :=  {$IFDEF FPC}@{$ENDIF}  Func52;
  fIdentFuncTable[57] :=  {$IFDEF FPC}@{$ENDIF}  Func57;
  fIdentFuncTable[59] :=  {$IFDEF FPC}@{$ENDIF}  Func59;
  fIdentFuncTable[60] :=  {$IFDEF FPC}@{$ENDIF}  Func60;
  fIdentFuncTable[62] :=  {$IFDEF FPC}@{$ENDIF}  Func62;
  fIdentFuncTable[66] :=  {$IFDEF FPC}@{$ENDIF}  Func66;
  fIdentFuncTable[68] :=  {$IFDEF FPC}@{$ENDIF}  Func68;
  fIdentFuncTable[74] :=  {$IFDEF FPC}@{$ENDIF}  Func74;
  fIdentFuncTable[76] :=  {$IFDEF FPC}@{$ENDIF}  Func76;
  fIdentFuncTable[80] :=  {$IFDEF FPC}@{$ENDIF}  Func80;
  fIdentFuncTable[82] :=  {$IFDEF FPC}@{$ENDIF}  Func82;
  fIdentFuncTable[88] :=  {$IFDEF FPC}@{$ENDIF}  Func88;
  fIdentFuncTable[92] :=  {$IFDEF FPC}@{$ENDIF}  Func92;
  fIdentFuncTable[97] :=  {$IFDEF FPC}@{$ENDIF}  Func97;
  fIdentFuncTable[101] :=  {$IFDEF FPC}@{$ENDIF}  Func101;
  fIdentFuncTable[111] :=  {$IFDEF FPC}@{$ENDIF}  Func111;
  fIdentFuncTable[114] :=  {$IFDEF FPC}@{$ENDIF}  Func114;
  fIdentFuncTable[126] :=  {$IFDEF FPC}@{$ENDIF}  Func126;
  fIdentFuncTable[145] :=  {$IFDEF FPC}@{$ENDIF}  Func145;
end;

function TSynSMLSyn.KeyHash(ToHash: PChar): Integer;
begin
  Result := 0;
  while ToHash^ in Identifiers do
  begin
    inc(Result, mHashTable[ToHash^]);
    inc(ToHash);
  end;
  fStringLen := ToHash - fToIdent;
end;

function TSynSMLSyn.KeyComp(const aKey: String): Boolean;
var
  I: Integer;
  Temp: PChar;
begin
  Temp := fToIdent;
  if Length(aKey) = fStringLen then
  begin
    Result := True;
    for i := 1 to fStringLen do
    begin
      if Temp^ <> aKey[i] then
      begin
        Result := False;
        break;
      end;
      inc(Temp);
    end;
  end else Result := False;
end;

function TSynSMLSyn.Func15: TtkTokenKind;
begin
  if KeyComp('if') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func19: TtkTokenKind;
begin
  if KeyComp('do') then Result := tkKey else
    if KeyComp('and') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func20: TtkTokenKind;
begin
  if KeyComp('as') then Result := tkKey else
    if KeyComp('fn') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func21: TtkTokenKind;
begin
  if KeyComp('of') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func23: TtkTokenKind;
begin
  if KeyComp('in') then Result := tkKey else
    if KeyComp('end') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func26: TtkTokenKind;
begin
  if KeyComp('rec') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func28: TtkTokenKind;
begin
  if KeyComp('case') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func31: TtkTokenKind;
begin
  if KeyComp('op') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func35: TtkTokenKind;
begin
  if KeyComp('val') then Result := tkKey else
    if KeyComp('sig') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func37: TtkTokenKind;
begin
  if KeyComp('let') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func41: TtkTokenKind;
begin
  if KeyComp('fun') then Result := tkKey else
    if KeyComp('else') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func43: TtkTokenKind;
begin
  if KeyComp('local') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func44: TtkTokenKind;
begin
  if KeyComp('handle') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func47: TtkTokenKind;
begin
  if KeyComp('then') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func50: TtkTokenKind;
begin
  if KeyComp('open') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func52: TtkTokenKind;
begin
  if KeyComp('raise') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func57: TtkTokenKind;
begin
  if KeyComp('while') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func59: TtkTokenKind;
begin
  if KeyComp('where') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func60: TtkTokenKind;
begin
  if KeyComp('with') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func62: TtkTokenKind;
begin
  if KeyComp('infix') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func66: TtkTokenKind;
begin
  if KeyComp('andalso') then Result := tkKey else
    if KeyComp('type') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func68: TtkTokenKind;
begin
  if KeyComp('include') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func74: TtkTokenKind;
begin
  if KeyComp('orelse') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func76: TtkTokenKind;
begin
  if KeyComp('sharing') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func80: TtkTokenKind;
begin
  if KeyComp('infixr') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func82: TtkTokenKind;
begin
  if KeyComp('nonfix') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func88: TtkTokenKind;
begin
  if KeyComp('abstype') then Result := tkKey else
    if KeyComp('eqtype') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func92: TtkTokenKind;
begin
  if KeyComp('datatype') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func97: TtkTokenKind;
begin
  if KeyComp('functor') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func101: TtkTokenKind;
begin
  if KeyComp('struct') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func111: TtkTokenKind;
begin
  if KeyComp('exception') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func114: TtkTokenKind;
begin
  if KeyComp('signature') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func126: TtkTokenKind;
begin
  if KeyComp('withtype') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.Func145: TtkTokenKind;
begin
  if KeyComp('structure') then Result := tkKey else Result := tkIdentifier;
end;

function TSynSMLSyn.AltFunc: TtkTokenKind;
begin
  Result := tkIdentifier;
end;

function TSynSMLSyn.IdentKind(MayBe: PChar): TtkTokenKind;
var
  HashKey: Integer;
begin
  fToIdent := MayBe;
  HashKey := KeyHash(MayBe);
  if HashKey < 146 then Result := fIdentFuncTable[HashKey]{$ifdef FPC} () {$endif} else Result := tkIdentifier;
end;

procedure TSynSMLSyn.MakeMethodTables;
var
  I: Char;
begin
  for I := #0 to #255 do
    case I of
      #13: fProcTable[I] := {$ifdef FPC} @ {$endif}CRProc;
      '#': fProcTable[I] := {$ifdef FPC} @ {$endif}PoundProc;
      ':': fProcTable[I] := {$ifdef FPC} @ {$endif}ColonProc;
      'A'..'Z', 'a'..'z', '_': fProcTable[I] := {$ifdef FPC} @ {$endif}IdentProc;
      #10: fProcTable[I] := {$ifdef FPC} @ {$endif}LFProc;
      #0: fProcTable[I] := {$ifdef FPC} @ {$endif}NullProc;
      '0'..'9': fProcTable[I] := {$ifdef FPC} @ {$endif}NumberProc;
      #1..#9, #11, #12, #14..#32: fProcTable[I] := {$ifdef FPC} @ {$endif}SpaceProc;
      '"': fProcTable[I] := {$ifdef FPC} @ {$endif}StringProc;
      '@', '^': fProcTable[I] := {$ifdef FPC} @ {$endif}BasisOpProc;
      '(': fProcTable[I] := {$ifdef FPC} @ {$endif}RoundBracketOpenProc;
      '+', '-', '~', '*', '/', '=', '<', '>':  fProcTable[i] := {$ifdef FPC} @ {$endif}OperatorProc;
      ',', '.',  ';': fProcTable[I] := {$ifdef FPC} @ {$endif}SymbolProc;
    else
      fProcTable[I] := {$ifdef FPC} @ {$endif}UnknownProc;
    end;
end;

procedure TSynSMLSyn.SetAttribute(AnIndex: TSynSMLAttribute;
  AValue: TLazEditHighlighterAttributes);
begin
  case AnIndex of
    attribCharacter: fCharacterAttri.Assign(AValue);
    attribComment: fCommentAttri.Assign(AValue);
    attribIdentifier: fIdentifierAttri.Assign(AValue);
    attribKey: fKeyAttri.Assign(AValue);
    attribNumber: fNumberAttri.Assign(AValue);
    attribOperator: fOperatorAttri.Assign(AValue);
    attribSpace: fSpaceAttri.Assign(AValue);
    attribString: fStringAttri.Assign(AValue);
    attribSymbol: fSymbolAttri.Assign(AValue);
    attribSyntaxError: fSyntaxErrorAttri.Assign(AValue);
  end;
end;

constructor TSynSMLSyn.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  fCharacterAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrCharacter);
  fCharacterAttri.Foreground := clBlue;
  AddAttribute(fCharacterAttri);
  fCommentAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrComment);
  fCommentAttri.Style := [fsItalic];
  fCommentAttri.Foreground := clNavy;
  AddAttribute(fCommentAttri);
  fIdentifierAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrIdentifier);
  AddAttribute(fIdentifierAttri);
  fKeyAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrReservedWord);
  fKeyAttri.Style := [fsBold];
  fKeyAttri.Foreground := clGreen;
  AddAttribute(fKeyAttri);
  fNumberAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrNumber);
  fNumberAttri.Foreground := clRed;
  AddAttribute(fNumberAttri);
  fOperatorAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrOperator);
  fOperatorAttri.Foreground := clMaroon;
  AddAttribute(fOperatorAttri);
  fSpaceAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSpace);
  AddAttribute(fSpaceAttri);
  fStringAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrString);
  fStringAttri.Foreground := clBlue;
  AddAttribute(fStringAttri);
  fSymbolAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSymbol);
  AddAttribute(fSymbolAttri);
  fSyntaxErrorAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSyntaxError);
  fSyntaxErrorAttri.Foreground := clRed;
  fSyntaxErrorAttri.Style := [fsBold];
  AddAttribute(fSyntaxErrorAttri);
  SetAttributesOnChange({$ifdef FPC} @ {$endif}DefHighlightChange);
  InitIdent;        
  MakeMethodTables;
  Basis := True;
end;

procedure TSynSMLSyn.GetTokenEx(out TokenStart: PChar; out TokenLength: integer);
begin
  TokenLength := Run - fTokenPos;
  TokenStart  := LinePtr + fTokenPos;
end;

procedure TSynSMLSyn.InitForScanningLine;
begin
  inherited;
  Run := 0;
  Next;
end;

procedure TSynSMLSyn.CRProc;
begin
  fTokenID := tkSpace;
  Case LinePtr[Run + 1] of
    #10: inc(Run, 2);
  else inc(Run);
  end;
end;

procedure TSynSMLSyn.ColonProc;
begin
  inc(Run);
  if Basis and (LinePtr[Run] = ':') then begin
    fTokenID := tkOperator;
    inc(Run);
  end
  else fTokenID := tkSymbol;
end;

procedure TSynSMLSyn.IdentProc;
begin
  fTokenID := IdentKind((LinePtr + Run));
  inc(Run, fStringLen);
  while LinePtr[Run] in Identifiers do inc(Run);
end;

procedure TSynSMLSyn.LFProc;
begin
  fTokenID := tkSpace;
  inc(Run);
end;

procedure TSynSMLSyn.NullProc;
begin
  fTokenID := tkNull;
end;

procedure TSynSMLSyn.NumberProc;
begin
  inc(Run);
  fTokenID := tkNumber;
  while LinePtr[Run] in
      ['0'..'9', '.', 'u', 'U', 'l', 'L', 'x', 'X', 'e', 'E', 'f', 'F'] do
  begin
    case LinePtr[Run] of
      '.':  if LinePtr[Run + 1] = '.' then break;
    end;
    inc(Run);
  end;
end;

procedure TSynSMLSyn.OperatorProc;
begin
  inc(Run);
  fTokenID := tkOperator;
end;

procedure TSynSMLSyn.SpaceProc;
begin
  inc(Run);
  fTokenID := tkSpace;
  while LinePtr[Run] in [#1..#9, #11, #12, #14..#32] do inc(Run);
end;

procedure TSynSMLSyn.StringProc;
begin
  fTokenID := tkString;
  repeat
    if LinePtr[Run] = '\' then begin
      case LinePtr[Run + 1] of
        '"', '\':
          Inc(Run);
        #00:
          begin
            Inc(Run);
            fRange := rsMultilineString;
            Exit;
          end;
      end;
    end;
    inc(Run);
  until LinePtr[Run] in [#0, #10, #13, '"'];
  if LinePtr[Run] = '"' then
    inc(Run);
end;

procedure TSynSMLSyn.StringEndProc;
begin
  fTokenID := tkString;

  case LinePtr[Run] of
    #0:
      begin
        NullProc;
        Exit;
      end;
    #10:
      begin
        LFProc;
        Exit;
      end;
    #13:
      begin
        CRProc;
        Exit;
      end;
  end;

  fRange := rsUnknown;

  repeat
    case LinePtr[Run] of
      #0, #10, #13: Break;
      '\':
        begin
          case LinePtr[Run + 1] of
            '"', '\':
              Inc(Run);
            #00:
              begin
                Inc(Run);
                fRange := rsMultilineString;
                Exit;
              end;
          end;
        end;
      '"': Break;
    end;
    inc(Run);
  until LinePtr[Run] in [#0, #10, #13, '"'];
  if LinePtr[Run] = '"' then
    inc(Run);
end;

procedure TSynSMLSyn.SymbolProc;
begin
  inc(Run);
  fTokenID := tkSymbol;
end;

procedure TSynSMLSyn.UnknownProc;
begin
{$IFDEF SYN_MBCSSUPPORT}
  if LinePtr[Run] in LeadBytes then
    Inc(Run, 2)
  else
{$ENDIF}
  inc(Run);
  fTokenID := tkUnknown;
end;

procedure TSynSMLSyn.BasisOpProc;
begin
  inc(Run);
  if Basis then fTokenID := tkOperator else fTokenID := tkIdentifier;
end;

procedure TSynSMLSyn.PoundProc;
begin
  Inc(Run);
  if (LinePtr[Run] = '"') then
    CharacterProc
  else
    fTokenID := tkIdentifier;
end;

procedure TSynSMLSyn.CharacterProc;
begin
  case LinePtr[Run] of
     #0: NullProc;
    #10: LFProc;
    #13: CRProc;
  else
    begin
      repeat
        Inc(Run);
      until LinePtr[Run] in [#0, #10, #13, '"'];

      if IsValidMLCharacter then
        fTokenID := tkCharacter
      else
      begin
        if LinePtr[Run] = '"' then Inc(Run);
        fTokenID := tkSyntaxError;
      end;
    end
  end
end;

procedure TSynSMLSyn.RoundBracketOpenProc;
begin
  Inc(Run);
  if (LinePtr[Run] = '*') then
  begin
    fRange := rsComment;
    CommentProc;
    fTokenID := tkComment;
  end
  else
    fTokenID := tkIdentifier;
end;

procedure TSynSMLSyn.CommentProc;
begin
  case LinePtr[Run] of
     #0: NullProc;
    #10: LFProc;
    #13: CRProc;
  else
    begin
      fTokenID := tkComment;
      repeat
        if (LinePtr[Run] = '*') and
           (LinePtr[Run + 1] = ')') then
        begin
          Inc(Run, 2);
          fRange := rsUnknown;
          Break;
        end;
        if not (LinePtr[Run] in [#0, #10, #13]) then
          Inc(Run);
      until LinePtr[Run] in [#0, #10, #13];
    end;
  end;
end;

procedure TSynSMLSyn.Next;
begin
  fTokenPos := Run;
  case fRange of
    rsComment: CommentProc;
    rsMultilineString: StringEndProc; 
  else
    begin
      fRange := rsUnknown;
      fProcTable[LinePtr[Run]];
    end;
  end;
end;

function TSynSMLSyn.GetTokenClass: TLazEditTokenClass;
begin
  case fTokenID of
    tkCharacter,
    tkString: Result := tcString;
    tkComment: Result := tcComment;
    tkIdentifier: Result := tcIdentifier;
    tkKey: Result := tcKeyword;
    tkNumber: Result := tcNumber;
    tkOperator,
    tkSymbol: Result := tcSymbol;
    tkSpace: Result := tcWhiteSpace;
    tkSyntaxError: Result := tcError;
  else
    Result := tcUnknown;
  end;
end;

function TSynSMLSyn.GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
  ATkDetails: TLazEditTokenDetails): TLazEditTextAttribute;
begin
  case ATkClass of
    tcComment: Result := fCommentAttri;
    tcIdentifier: Result := fIdentifierAttri;
    tcKeyword: Result := fKeyAttri;
    tcString: Result := fStringAttri;
    tcWhiteSpace: Result := fSpaceAttri;
    tcSymbol: Result := fSymbolAttri;
  else
    Result := nil;
  end;
end;

function TSynSMLSyn.GetEol: Boolean;
begin
  Result := fTokenID = tkNull;
end;

function TSynSMLSyn.GetToken: String;
var
  Len: LongInt;
begin
  Len := Run - fTokenPos;
  SetString(Result, (LinePtr + fTokenPos), Len);
end;

function TSynSMLSyn.GetTokenID: TtkTokenKind;
begin
  Result := fTokenId;
end;

function TSynSMLSyn.GetTokenAttribute: TLazEditTextAttribute;
begin
  case GetTokenID of
    tkCharacter: Result := fCharacterAttri;
    tkComment: Result := fCommentAttri;
    tkIdentifier: Result := fIdentifierAttri;
    tkKey: Result := fKeyAttri;
    tkNumber: Result := fNumberAttri;
    tkOperator: Result := fOperatorAttri;
    tkSpace: Result := fSpaceAttri;
    tkString: Result := fStringAttri;
    tkSymbol: Result := fSymbolAttri;
    tkSyntaxError: Result := fSyntaxErrorAttri;
    tkUnknown: Result := fIdentifierAttri;
    else Result := nil;
  end;
end;

function TSynSMLSyn.GetTokenKind: integer;
begin
  Result := Ord(fTokenId);
end;

function TSynSMLSyn.GetTokenPos: Integer;
begin
  Result := fTokenPos;
end;

function TSynSMLSyn.GetIdentChars: TSynIdentChars;
begin
  Result := TSynValidStringChars;
end;

function TSynSMLSyn.GetInitialDefaultFileFilterMask: string;
begin
  Result := SYNS_FilterSML;
end;

class function TSynSMLSyn.GetLanguageName: string;
begin
  Result := SYNS_LangSML;
end;

function TSynSMLSyn.GetSampleSource: string;
begin
  Result := '(* Syntax highlighting *)'#13#10 +
            'load "Real";'#13#10 +
            'fun PrintNumber(x: int) ='#13#10 +
            '  let'#13#10 +
            '    val Number = real(x) / 10.0;'#13#10 +
            '    val Text = "The Number is " ^ Real.toString(~Number) ^ "\n";'#13#10 +
            '  in'#13#10 +
            '    print Text;'#13#10 +
            '    if x = 0 then () else PrintNumber(x-1)'#13#10+
            '  end;' 
end;

procedure TSynSMLSyn.ResetRange;
begin
  fRange := rsUnknown;
end;

procedure TSynSMLSyn.SetRange(Value: Pointer);
begin
  fRange := TRangeState(PtrUInt(Value));
end;

function TSynSMLSyn.GetRange: Pointer;
begin
  Result := Pointer(PtrInt(fRange));
end;

initialization
  MakeIdentTable;
{$IFNDEF SYN_CPPB_1}
  RegisterPlaceableHighlighter(TSynSMLSyn);
{$ENDIF}
end.
