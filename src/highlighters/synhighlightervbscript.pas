{-------------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either express or implied. See the License for
the specific language governing rights and limitations under the License.

The Original Code is: SynHighlighterVBScript.pas, released 2000-04-18.
The Original Code is based on the lbVBSSyn.pas file from the
mwEdit component suite by Martin Waldenburg and other developers, the Initial
Author of this file is Luiz C. Vaz de Brito.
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

$Id: SynHighlighterVBScript.pas,v 1.15.2.2 2007/05/24 11:17:58 etrusco Exp $

You may retrieve the latest version of this file at the SynEdit home page,
located at http://SynEdit.SourceForge.net

Known Issues:
-------------------------------------------------------------------------------}
{
@abstract(Provides a VBScript highlighter for SynEdit)
@author(Luiz C. Vaz de Brito, converted to SynEdit by David Muir <david@loanhead45.freeserve.co.uk>)
@created(20 January 1999, converted to SynEdit April 18, 2000)
@lastmod(2000-06-23)
The SynHighlighterVBScript unit provides SynEdit with a VisualBasic Script (.vbs) highlighter.
Thanks to Primoz Gabrijelcic and Martin Waldenburg.
}

{$IFNDEF QSYNHIGHLIGHTERVBSCRIPT}
unit SynHighlighterVBScript;
{$ENDIF}

{.$I synedit.inc}
  //SynDefines.inc is the synedit.inc from laz 1.2.0 synedit package source if it has changed
  //in newer version you might need to copy it again. REmeber to redclare the syn_lazarus define.
{$I SynDefines.inc}

interface

uses
{$IFDEF SYN_CLX}
  QGraphics,
  QSynEditHighlighter,
  QSynEditTypes,
{$ELSE}
  Graphics,
  Registry,
  SynEditHighlighter,
  LazEditTextAttributes,
  LazEditHighlighter,
  SynEditTypes,
{$ENDIF}
  SysUtils,
  Classes;

type
  TtkTokenKind = (tkComment, tkIdentifier, tkKey, tkNull, tkNumber, tkSpace,
    tkString, tkSymbol, tkUnknown);

  TProcTableProc = procedure of object;

  PIdentFuncTableFunc = ^TIdentFuncTableFunc;
  TIdentFuncTableFunc = function: TtkTokenKind of object;

type
  TSynVBScriptSyn = class(TSynCustomHighLighter)
  private type
    TSynVBScriptAttribute = (
      attribComment,
      attribIdentifier,
      attribKey,
      attribNumber,
      attribSpace,
      attribString,
      attribSymbol
    );
  private
    fProcTable: array[#0..#255] of TProcTableProc;
    Run: LongInt;
    fStringLen: Integer;
    fToIdent: PChar;
    fTokenPos: Integer;
    FTokenID: TtkTokenKind;
    fCommentAttri: TLazEditHighlighterAttributes;
    fIdentifierAttri: TLazEditHighlighterAttributes;
    fKeyAttri: TLazEditHighlighterAttributes;
    fNumberAttri: TLazEditHighlighterAttributes;
    fSpaceAttri: TLazEditHighlighterAttributes;
    fStringAttri: TLazEditHighlighterAttributes;
    fSymbolAttri: TLazEditHighlighterAttributes;
    fIdentFuncTable: array[0..133] of TIdentFuncTableFunc;
    procedure SetAttribute(AnIndex: TSynVBScriptAttribute; AValue: TLazEditHighlighterAttributes);
    function KeyHash(ToHash: PChar): Integer;
    function KeyComp(const aKey: String): Boolean;
    function Func15: TtkTokenKind;
    function Func17: TtkTokenKind;
    function Func18: TtkTokenKind;
    function Func19: TtkTokenKind;
    function Func20: TtkTokenKind;
    function Func23: TtkTokenKind;
    function Func26: TtkTokenKind;
    function Func28: TtkTokenKind;
    function Func29: TtkTokenKind;
    function Func32: TtkTokenKind;
    function Func33: TtkTokenKind;
    function Func35: TtkTokenKind;
    function Func36: TtkTokenKind;
    function Func37: TtkTokenKind;
    function Func38: TtkTokenKind;
    function Func39: TtkTokenKind;
    function Func41: TtkTokenKind;
    function Func42: TtkTokenKind;
    function Func43: TtkTokenKind;
    function Func44: TtkTokenKind;
    function Func46: TtkTokenKind;
    function Func47: TtkTokenKind;
    function Func48: TtkTokenKind;
    function Func49: TtkTokenKind;
    function Func52: TtkTokenKind;
    function Func53: TtkTokenKind;
    function Func54: TtkTokenKind;
    function Func55: TtkTokenKind;
    function Func56: TtkTokenKind;
    function Func57: TtkTokenKind;
    function Func58: TtkTokenKind;
    function Func59: TtkTokenKind;
    function Func60: TtkTokenKind;
    function Func62: TtkTokenKind;
    function Func63: TtkTokenKind;
    function Func64: TtkTokenKind;
    function Func66: TtkTokenKind;
    function Func69: TtkTokenKind;
    function Func70: TtkTokenKind;
    function Func71: TtkTokenKind;
    function Func72: TtkTokenKind;
    function Func74: TtkTokenKind;
    function Func76: TtkTokenKind;
    function Func78: TtkTokenKind;
    function Func79: TtkTokenKind;
    function Func81: TtkTokenKind;
    function Func85: TtkTokenKind;
    function Func87: TtkTokenKind;
    function Func89: TtkTokenKind;
    function Func91: TtkTokenKind;
    function Func98: TtkTokenKind;
    function Func102: TtkTokenKind;
    function Func105: TtkTokenKind;
    function Func107: TtkTokenKind;
    function Func108: TtkTokenKind;
    function Func112: TtkTokenKind;
    function Func118: TtkTokenKind;
    function Func126: TtkTokenKind;
    function Func133: TtkTokenKind;
    procedure ApostropheProc;
    procedure CRProc;
    procedure DateProc;
    procedure GreaterProc;
    procedure IdentProc;
    procedure LFProc;
    procedure LowerProc;
    procedure NullProc;
    procedure NumberProc;
    procedure SpaceProc;
    procedure StringProc;
    procedure SymbolProc;
    procedure UnknownProc;
    function AltFunc: TtkTokenKind;
    procedure InitIdent;
    function IdentKind(MayBe: PChar): TtkTokenKind;
    procedure MakeMethodTables;
  protected
    function GetIdentChars: TSynIdentChars; override;
    function GetSampleSource: string; override;
    function GetInitialDefaultFileFilterMask: string; override;
  public
    class function GetLanguageName: string; override;
  public
    constructor Create(AOwner: TComponent); override;
    function GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
      ATkDetails: TLazEditTokenDetails = []): TLazEditTextAttribute; override;
    function GetTokenClass: TLazEditTokenClass; override;
    function GetEol: Boolean; override;
    function GetTokenID: TtkTokenKind;
    procedure GetTokenEx(out TokenStart: PChar; out TokenLength: integer); override;
    procedure InitForScanningLine; override;
    function GetToken: String; override;
    function GetTokenAttribute: TLazEditTextAttribute; override;
    function GetTokenKind: integer; override;
    function GetTokenPos: Integer; override;
    procedure Next; override;
  published
    property CommentAttri: TLazEditHighlighterAttributes index attribComment read fCommentAttri write SetAttribute;
    property IdentifierAttri: TLazEditHighlighterAttributes index attribIdentifier read fIdentifierAttri write SetAttribute;
    property KeyAttri: TLazEditHighlighterAttributes index attribKey read fKeyAttri write SetAttribute;
    property NumberAttri: TLazEditHighlighterAttributes index attribNumber read fNumberAttri write SetAttribute;
    property SpaceAttri: TLazEditHighlighterAttributes index attribSpace read fSpaceAttri write SetAttribute;
    property StringAttri: TLazEditHighlighterAttributes index attribString read fStringAttri write SetAttribute;
    property SymbolAttri: TLazEditHighlighterAttributes index attribSymbol read fSymbolAttri write SetAttribute;
  end;

implementation

uses
{$IFDEF SYN_CLX}
  QSynEditStrConst;
{$ELSE}
  SynEditStrConst, SynEditStrConstExtra;
{$ENDIF}

var
  Identifiers: array[#0..#255] of ByteBool;
  mHashTable: array[#0..#255] of Integer;

procedure MakeIdentTable;
var
  I, J: Char;
begin
  for I := #0 to #255 do
  begin
    Case I of
      '_', '0'..'9', 'a'..'z', 'A'..'Z': Identifiers[I] := True;
    else Identifiers[I] := False;
    end;
    J := UpCase(I);
    Case I in['_', 'a'..'z', 'A'..'Z'] of
      True: mHashTable[I] := Ord(J) - 64
    else mHashTable[I] := 0;
    end;
  end;
end;

procedure TSynVBScriptSyn.InitIdent;
var
  I: Integer;
  pF: PIdentFuncTableFunc;
begin
  pF := PIdentFuncTableFunc(@fIdentFuncTable);
  for I := Low(fIdentFuncTable) to High(fIdentFuncTable) do begin
    pF^ := {$IFDEF FPC}@{$ENDIF}AltFunc;
    Inc(pF);
  end;
  fIdentFuncTable[15] :=  {$IFDEF FPC}@{$ENDIF}  Func15;
  fIdentFuncTable[17] :=  {$IFDEF FPC}@{$ENDIF}  Func17;
  fIdentFuncTable[18] :=  {$IFDEF FPC}@{$ENDIF}  Func18;
  fIdentFuncTable[19] :=  {$IFDEF FPC}@{$ENDIF}  Func19;
  fIdentFuncTable[20] :=  {$IFDEF FPC}@{$ENDIF}  Func20;
  fIdentFuncTable[23] :=  {$IFDEF FPC}@{$ENDIF}  Func23;
  fIdentFuncTable[26] :=  {$IFDEF FPC}@{$ENDIF}  Func26;
  fIdentFuncTable[28] :=  {$IFDEF FPC}@{$ENDIF}  Func28;
  fIdentFuncTable[29] :=  {$IFDEF FPC}@{$ENDIF}  Func29;
  fIdentFuncTable[32] :=  {$IFDEF FPC}@{$ENDIF}  Func32;
  fIdentFuncTable[33] :=  {$IFDEF FPC}@{$ENDIF}  Func33;
  fIdentFuncTable[35] :=  {$IFDEF FPC}@{$ENDIF}  Func35;
  fIdentFuncTable[36] :=  {$IFDEF FPC}@{$ENDIF}  Func36;
  fIdentFuncTable[37] :=  {$IFDEF FPC}@{$ENDIF}  Func37;
  fIdentFuncTable[38] :=  {$IFDEF FPC}@{$ENDIF}  Func38;
  fIdentFuncTable[39] :=  {$IFDEF FPC}@{$ENDIF}  Func39;
  fIdentFuncTable[41] :=  {$IFDEF FPC}@{$ENDIF}  Func41;
  fIdentFuncTable[42] :=  {$IFDEF FPC}@{$ENDIF}  Func42;
  fIdentFuncTable[43] :=  {$IFDEF FPC}@{$ENDIF}  Func43;
  fIdentFuncTable[44] :=  {$IFDEF FPC}@{$ENDIF}  Func44;
  fIdentFuncTable[46] :=  {$IFDEF FPC}@{$ENDIF}  Func46;
  fIdentFuncTable[47] :=  {$IFDEF FPC}@{$ENDIF}  Func47;
  fIdentFuncTable[48] :=  {$IFDEF FPC}@{$ENDIF}  Func48;
  fIdentFuncTable[49] :=  {$IFDEF FPC}@{$ENDIF}  Func49;
  fIdentFuncTable[52] :=  {$IFDEF FPC}@{$ENDIF}  Func52;
  fIdentFuncTable[53] :=  {$IFDEF FPC}@{$ENDIF}  Func53;
  fIdentFuncTable[54] :=  {$IFDEF FPC}@{$ENDIF}  Func54;
  fIdentFuncTable[55] :=  {$IFDEF FPC}@{$ENDIF}  Func55;
  fIdentFuncTable[56] :=  {$IFDEF FPC}@{$ENDIF}  Func56;
  fIdentFuncTable[57] :=  {$IFDEF FPC}@{$ENDIF}  Func57;
  fIdentFuncTable[58] :=  {$IFDEF FPC}@{$ENDIF}  Func58;
  fIdentFuncTable[59] :=  {$IFDEF FPC}@{$ENDIF}  Func59;
  fIdentFuncTable[60] :=  {$IFDEF FPC}@{$ENDIF}  Func60;
  fIdentFuncTable[62] :=  {$IFDEF FPC}@{$ENDIF}  Func62;
  fIdentFuncTable[63] :=  {$IFDEF FPC}@{$ENDIF}  Func63;
  fIdentFuncTable[64] :=  {$IFDEF FPC}@{$ENDIF}  Func64;
  fIdentFuncTable[66] :=  {$IFDEF FPC}@{$ENDIF}  Func66;
  fIdentFuncTable[69] :=  {$IFDEF FPC}@{$ENDIF}  Func69;
  fIdentFuncTable[70] :=  {$IFDEF FPC}@{$ENDIF}  Func70;
  fIdentFuncTable[71] :=  {$IFDEF FPC}@{$ENDIF}  Func71;
  fIdentFuncTable[72] :=  {$IFDEF FPC}@{$ENDIF}  Func72;
  fIdentFuncTable[74] :=  {$IFDEF FPC}@{$ENDIF}  Func74;
  fIdentFuncTable[76] :=  {$IFDEF FPC}@{$ENDIF}  Func76;
  fIdentFuncTable[78] :=  {$IFDEF FPC}@{$ENDIF}  Func78;
  fIdentFuncTable[79] :=  {$IFDEF FPC}@{$ENDIF}  Func79;
  fIdentFuncTable[81] :=  {$IFDEF FPC}@{$ENDIF}  Func81;
  fIdentFuncTable[85] :=  {$IFDEF FPC}@{$ENDIF}  Func85;
  fIdentFuncTable[87] :=  {$IFDEF FPC}@{$ENDIF}  Func87;
  fIdentFuncTable[89] :=  {$IFDEF FPC}@{$ENDIF}  Func89;
  fIdentFuncTable[91] :=  {$IFDEF FPC}@{$ENDIF}  Func91;
  fIdentFuncTable[98] :=  {$IFDEF FPC}@{$ENDIF}  Func98;
  fIdentFuncTable[102] :=  {$IFDEF FPC}@{$ENDIF}  Func102;
  fIdentFuncTable[105] :=  {$IFDEF FPC}@{$ENDIF}  Func105;
  fIdentFuncTable[107] :=  {$IFDEF FPC}@{$ENDIF}  Func107;
  fIdentFuncTable[108] :=  {$IFDEF FPC}@{$ENDIF}  Func108;
  fIdentFuncTable[112] :=  {$IFDEF FPC}@{$ENDIF}  Func112;
  fIdentFuncTable[118] :=  {$IFDEF FPC}@{$ENDIF}  Func118;
  fIdentFuncTable[126] :=  {$IFDEF FPC}@{$ENDIF}  Func126;
  fIdentFuncTable[133] :=  {$IFDEF FPC}@{$ENDIF}  Func133;
end;

function TSynVBScriptSyn.KeyHash(ToHash: PChar): Integer;
begin
  Result := 0;
  while ToHash^ in ['_', '0'..'9', 'a'..'z', 'A'..'Z'] do
  begin
    inc(Result, mHashTable[ToHash^]);
    inc(ToHash);
  end;
  fStringLen := ToHash - fToIdent;
end; { KeyHash }

function TSynVBScriptSyn.KeyComp(const aKey: String): Boolean;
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
      if mHashTable[Temp^] <> mHashTable[aKey[i]] then
      begin
        Result := False;
        break;
      end;
      inc(Temp);
    end;
  end else Result := False;
end; { KeyComp }

function TSynVBScriptSyn.Func15: TtkTokenKind;
begin
  if KeyComp('If') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func17: TtkTokenKind;
begin
  if KeyComp('Each') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func18: TtkTokenKind;
begin
  if KeyComp('Me') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func19: TtkTokenKind;
begin
  if KeyComp('Do') then Result := tkKey else
    if KeyComp('And') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func20: TtkTokenKind;
begin
  if KeyComp('As') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func23: TtkTokenKind;
begin
  if KeyComp('End') then Result := tkKey else
    if KeyComp('In') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func26: TtkTokenKind;
begin
  if KeyComp('Dim') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func28: TtkTokenKind;
begin
  if KeyComp('Case') then Result := tkKey else
    if KeyComp('Call') then Result := tkKey else
      if KeyComp('Is') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func29: TtkTokenKind;
begin
  if KeyComp('On') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func32: TtkTokenKind;
begin
  if KeyComp('Mod') then Result := tkKey else
    if KeyComp('Get') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func33: TtkTokenKind;
begin
  if KeyComp('Or') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func35: TtkTokenKind;
begin
  if KeyComp('To') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func36: TtkTokenKind;
begin
  if KeyComp('Rem') then
  begin
    Result := tkComment;
    fStringLen := 0;
    ApostropheProc;
  end
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func37: TtkTokenKind;
begin
  if KeyComp('Let') then Result := tkKey else
    if KeyComp('Like') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func38: TtkTokenKind;
begin
  if KeyComp('Imp') then Result := tkKey else
    if KeyComp('EndIf') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func39: TtkTokenKind;
begin
  if KeyComp('For') then Result := tkKey else
    if KeyComp('Debug') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func41: TtkTokenKind;
begin
  if KeyComp('Else') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func42: TtkTokenKind;
begin
  if KeyComp('Sub') then Result := tkKey else
    if KeyComp('New') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func43: TtkTokenKind;
begin
  if KeyComp('False') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func44: TtkTokenKind;
begin
  if KeyComp('Eqv') then Result := tkKey else
    if KeyComp('Set') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func46: TtkTokenKind;
begin
  if KeyComp('Wend') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func47: TtkTokenKind;
begin
  if KeyComp('Then') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func48: TtkTokenKind;
begin
  if KeyComp('Erase') then Result := tkKey else
    if KeyComp('Long') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func49: TtkTokenKind;
begin
  if KeyComp('ReDim') then Result := tkKey else
    if KeyComp('Not') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func52: TtkTokenKind;
begin
  if KeyComp('Byte') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func53: TtkTokenKind;
begin
  if KeyComp('Enum') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func54: TtkTokenKind;
begin
  if KeyComp('Class') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func55: TtkTokenKind;
begin
  if KeyComp('Shared') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func56: TtkTokenKind;
begin
  if KeyComp('ByRef') then Result := tkKey else
    if KeyComp('ElseIf') then Result := tkKey else
      if KeyComp('LSet') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func57: TtkTokenKind;
begin
  if KeyComp('Xor') then Result := tkKey else
    if KeyComp('While') then Result := tkKey else
      if KeyComp('GoTo') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func58: TtkTokenKind;
begin
  if KeyComp('Loop') then Result := tkKey else
    if KeyComp('Exit') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func59: TtkTokenKind;
begin
  if KeyComp('Double') then
    Result := tkKey
  else if KeyComp('Null') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func60: TtkTokenKind;
begin
  if KeyComp('With') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func62: TtkTokenKind;
begin
  if KeyComp('ByVal') then Result := tkKey else
    if KeyComp('RSet') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func63: TtkTokenKind;
begin
  if KeyComp('Next') then Result := tkKey else
    if KeyComp('Public') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func64: TtkTokenKind;
begin
  if KeyComp('Select') then Result := tkKey else
    if KeyComp('Boolean') then Result := tkKey else
      if KeyComp('True') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func66: TtkTokenKind;
begin
  if KeyComp('Event') then
     Result := tkKey
  else if KeyComp('Single') then
     Result := tkKey
  else if KeyComp('Type') then
     Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func69: TtkTokenKind;
begin
  if KeyComp('default') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func70: TtkTokenKind;
begin
  if KeyComp('Stop') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func71: TtkTokenKind;
begin
  if KeyComp('Const') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func72: TtkTokenKind;
begin
  if KeyComp('Static') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func74: TtkTokenKind;
begin
  if KeyComp('Error') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func76: TtkTokenKind;
begin
  if KeyComp('Until') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func78: TtkTokenKind;
begin
  if KeyComp('Integer') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func79: TtkTokenKind;
begin
  if KeyComp('Empty') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func81: TtkTokenKind;
begin
  if KeyComp('Resume') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func85: TtkTokenKind;
begin
  if KeyComp('Variant') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func87: TtkTokenKind;
begin
  if KeyComp('Nothing') then
    Result := tkKey
  else if KeyComp('TypeOf') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func89: TtkTokenKind;
begin
  if KeyComp('Option') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func91: TtkTokenKind;
begin
  if KeyComp('Private') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func98: TtkTokenKind;
begin
  if KeyComp('Explicit') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func102: TtkTokenKind;
begin
  if KeyComp('Function') then Result := tkKey else
    if KeyComp('Optional') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func105: TtkTokenKind;
begin
  if KeyComp('Randomize') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func107: TtkTokenKind;
begin
  if KeyComp('Currency') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func108: TtkTokenKind;
begin
  if KeyComp('Preserve') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func112: TtkTokenKind;
begin
  if KeyComp('ParamArray') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func118: TtkTokenKind;
begin
  if KeyComp('RaiseEvent') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func126: TtkTokenKind;
begin
  if KeyComp('Implements') then
    Result := tkKey
  else
    Result := tkIdentifier;
end;

function TSynVBScriptSyn.Func133: TtkTokenKind;
begin
  if KeyComp('property') then Result := tkKey else Result := tkIdentifier;
end;

function TSynVBScriptSyn.AltFunc: TtkTokenKind;
begin
  Result := tkIdentifier;
end;

function TSynVBScriptSyn.IdentKind(MayBe: PChar): TtkTokenKind;
var
  HashKey: Integer;
begin
  fToIdent := MayBe;
  HashKey := KeyHash(MayBe);
  if HashKey < 134 then
    Result := fIdentFuncTable[HashKey] {$IFDEF FPC}(){$ENDIF}
  else
    Result := tkIdentifier;
end;

procedure TSynVBScriptSyn.MakeMethodTables;
var
  I: Char;
begin
  for I := #0 to #255 do
    case I of
      #39: fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  ApostropheProc;
      #13: fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  CRProc;
      '#': fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  DateProc;
      '>': fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  GreaterProc;
      'A'..'Z', 'a'..'z', '_': fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  IdentProc;
      #10: fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  LFProc;
      '<': fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  LowerProc;
      #0: fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  NullProc;
      '0'..'9': fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  NumberProc;
      #1..#9, #11, #12, #14..#32: fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  SpaceProc;
      #34: fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  StringProc;
      '&', '{', '}', ':', ',', '=', '^', '-',
      '+', '.', '(', ')', ';', '/', '*': fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  SymbolProc;
    else
      fProcTable[I] :=  {$IFDEF FPC}@{$ENDIF}  UnknownProc;
    end;
end;

procedure TSynVBScriptSyn.SetAttribute(AnIndex: TSynVBScriptAttribute;
  AValue: TLazEditHighlighterAttributes);
begin
  case AnIndex of
    attribComment: fCommentAttri.Assign(AValue);
    attribIdentifier: fIdentifierAttri.Assign(AValue);
    attribKey: fKeyAttri.Assign(AValue);
    attribNumber: fNumberAttri.Assign(AValue);
    attribSpace: fSpaceAttri.Assign(AValue);
    attribString: fStringAttri.Assign(AValue);
    attribSymbol: fSymbolAttri.Assign(AValue);
  end;
end;

constructor TSynVBScriptSyn.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  fCommentAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrComment);
  fCommentAttri.Style := [fsItalic];
  AddAttribute(fCommentAttri);
  fIdentifierAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrIdentifier);
  AddAttribute(fIdentifierAttri);
  fKeyAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrReservedWord);
  fKeyAttri.Style := [fsBold];
  AddAttribute(fKeyAttri);
  fNumberAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrNumber);
  AddAttribute(fNumberAttri);
  fSpaceAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSpace);
  AddAttribute(fSpaceAttri);
  fStringAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrString);
  AddAttribute(fStringAttri);
  fSymbolAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSymbol);
  AddAttribute(fSymbolAttri);
  SetAttributesOnChange({$IFDEF FPC}@{$ENDIF}DefHighlightChange);
  InitIdent;
  MakeMethodTables;
end;

procedure TSynVBScriptSyn.GetTokenEx(out TokenStart: PChar; out TokenLength: integer);
begin
  TokenLength := Run - fTokenPos;
  TokenStart  := LinePtr + fTokenPos;
end;

procedure TSynVBScriptSyn.InitForScanningLine;
begin
  inherited;
  Run := 0;
  Next;
end;

procedure TSynVBScriptSyn.ApostropheProc;
begin
  fTokenID := tkComment;
  repeat
    inc(Run);
  until LinePtr[Run] in [#0, #10, #13];
end;

procedure TSynVBScriptSyn.CRProc;
begin
  fTokenID := tkSpace;
  inc(Run);
  if LinePtr[Run] = #10 then inc(Run);
end;

procedure TSynVBScriptSyn.DateProc;
begin
  fTokenID := tkString;
  repeat
    case LinePtr[Run] of
      #0, #10, #13: break;
    end;
    inc(Run);
  until LinePtr[Run] = '#';
  if LinePtr[Run] <> #0 then inc(Run);
end;

procedure TSynVBScriptSyn.GreaterProc;
begin
  fTokenID := tkSymbol;
  Inc(Run);
  if LinePtr[Run] = '=' then Inc(Run);
end;

procedure TSynVBScriptSyn.IdentProc;
begin
  fTokenID := IdentKind((LinePtr + Run));
  inc(Run, fStringLen);
  while Identifiers[LinePtr[Run]] do inc(Run);
end;

procedure TSynVBScriptSyn.LFProc;
begin
  fTokenID := tkSpace;
  inc(Run);
end;

procedure TSynVBScriptSyn.LowerProc;
begin
  fTokenID := tkSymbol;
  Inc(Run);
  if LinePtr[Run] in ['=', '>'] then Inc(Run);
end;

procedure TSynVBScriptSyn.NullProc;
begin
  fTokenID := tkNull;
end;

procedure TSynVBScriptSyn.NumberProc;
begin
  inc(Run);
  fTokenID := tkNumber;
  while LinePtr[Run] in ['0'..'9', '.', 'e', 'E'] do inc(Run);
end;

procedure TSynVBScriptSyn.SpaceProc;
begin
  inc(Run);
  fTokenID := tkSpace;
  while LinePtr[Run] in [#1..#9, #11, #12, #14..#32] do inc(Run);
end;

procedure TSynVBScriptSyn.StringProc;
begin
  fTokenID := tkString;
  if (LinePtr[Run + 1] = #34) and (LinePtr[Run + 2] = #34) then inc(Run, 2);
  repeat
    case LinePtr[Run] of
      #0, #10, #13: break;
    end;
    inc(Run);
  until LinePtr[Run] = #34;
  if LinePtr[Run] <> #0 then inc(Run);
end;

procedure TSynVBScriptSyn.SymbolProc;
begin
  inc(Run);
  fTokenID := tkSymbol;
end;

procedure TSynVBScriptSyn.UnknownProc;
begin
{$IFDEF SYN_MBCSSUPPORT}
  if LinePtr[Run] in LeadBytes then
    Inc(Run, 2)
  else
{$ENDIF}
  inc(Run);
  fTokenID := tkIdentifier;
end;

procedure TSynVBScriptSyn.Next;
begin
  fTokenPos := Run;
  fProcTable[LinePtr[Run]];
end;

function TSynVBScriptSyn.GetTokenClass: TLazEditTokenClass;
begin
  case fTokenID of
    tkComment: Result := tcComment;
    tkIdentifier: Result := tcIdentifier;
    tkKey: Result := tcKeyword;
    tkNumber: Result := tcNumber;
    tkSpace: Result := tcWhiteSpace;
    tkString: Result := tcString;
    tkSymbol: Result := tcSymbol;
  else
    Result := tcUnknown;
  end;
end;

function TSynVBScriptSyn.GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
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

function TSynVBScriptSyn.GetEol: Boolean;
begin
  Result := fTokenId = tkNull;
end;

function TSynVBScriptSyn.GetToken: String;
var
  Len: LongInt;
begin
  Len := Run - fTokenPos;
  SetString(Result, (LinePtr + fTokenPos), Len);
end;

function TSynVBScriptSyn.GetTokenID: TtkTokenKind;
begin
  Result := fTokenId;
end;

function TSynVBScriptSyn.GetTokenAttribute: TLazEditTextAttribute;
begin
  case fTokenID of
    tkComment: Result := fCommentAttri;
    tkIdentifier: Result := fIdentifierAttri;
    tkKey: Result := fKeyAttri;
    tkNumber: Result := fNumberAttri;
    tkSpace: Result := fSpaceAttri;
    tkString: Result := fStringAttri;
    tkSymbol: Result := fSymbolAttri;
    tkUnknown: Result := fIdentifierAttri;
    else Result := nil;
  end;
end;

function TSynVBScriptSyn.GetTokenKind: integer;
begin
  Result := Ord(fTokenId);
end;

function TSynVBScriptSyn.GetTokenPos: Integer;
begin
 Result := fTokenPos;
end;

function TSynVBScriptSyn.GetIdentChars: TSynIdentChars;
begin
  Result := TSynValidStringChars;
end;

function TSynVBScriptSyn.GetInitialDefaultFileFilterMask: string;
begin
  Result := SYNS_FilterVBScript;
end;

class function TSynVBScriptSyn.GetLanguageName: string;
begin
  Result := SYNS_LangVBSScript;
end;

function TSynVBScriptSyn.GetSampleSource: string;
begin
  Result := ''' Syntax highlighting'#13#10 +
            'function printNumber()'#13#10 +
            '  number = 12345'#13#10 +
            '  document.write("The number is " + number)'#13#10 +
            '  for i = 0 to 10'#13#10 +
            '    x = x + 1.0'#13#10 +
            '  next'#13#10 +
            'end function';
end;

initialization
  MakeIdentTable;
{$IFNDEF SYN_CPPB_1}
  RegisterPlaceableHighlighter(TSynVBScriptSyn);
{$ENDIF}
end.
