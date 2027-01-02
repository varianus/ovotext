{-------------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either express or implied. See the License for
the specific language governing rights and limitations under the License.

The Original Code is: SynHighlighterJSON.pas, released 2015-01-14.
The Initial Author of this file is Christian-W. Budde.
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

You may retrieve the latest version of this file at the SynEdit home page,
located at http://SynEdit.SourceForge.net
}

unit SynHighlighterJSON;

{$I SynDefines.inc}

interface

uses
  Graphics,
  SynEditTypes,
  SynEditHighlighter,
  LazEditTextAttributes,
  LazEditHighlighter,
  SysUtils,
  Classes;


type
  TtkTokenKind = (tkString, tkReserved, tkNull, tkNumber, tkSpace,
    tkSymbol, tkUnknown);

  TRangeState = (rsUnknown, rsAttribute, rsObjectValue, rsArrayValue);

type

  { TSynJSONSyn }

  TSynJSONSyn = class(TSynCustomHighLighter)
  private type
    TSynJSONAttribute = (
      attribAttribute,
      attribReserved,
      attribNumber,
      attribSpace,
      attribSymbol,
      attribValue
    );
  private
    FRange: TRangeState;
    fTokenPos :Integer;
    FTokenID: TtkTokenKind;
    FReservedAttri: TLazEditHighlighterAttributes;
    FAttributeAttri: TLazEditHighlighterAttributes;
    FValueAttri: TLazEditHighlighterAttributes;
    FNumberAttri: TLazEditHighlighterAttributes;
    FSpaceAttri: TLazEditHighlighterAttributes;
    FSymbolAttri: TLazEditHighlighterAttributes;
    Run :LongInt;
    fLineLen :Integer;

    procedure SetAttribute(AnIndex: TSynJSONAttribute; AValue: TLazEditHighlighterAttributes);
    procedure CloseArrayProc;
    procedure CloseObjectProc;
    procedure ColonProc;
    procedure CommaProc;
    procedure CRProc;
    function IsLineEnd(_Run: Integer): Boolean;
    procedure LFProc;
    procedure NullProc;
    procedure NumberProc;
    procedure OpenArrayProc;
    procedure OpenObjectProc;
    procedure ReservedWordProc;
    procedure SpaceProc;
    procedure StringProc;
    procedure SymbolProc;
    procedure UnknownProc;
  protected
    function GetSampleSource: string; override;
    function GetInitialDefaultFileFilterMask: string; override;
    procedure InitForScanningLine; override;
  public
    class function GetLanguageName: string; override;
    class function GetFriendlyLanguageName: string;
  public
    constructor Create(AOwner: TComponent); override;
    function GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
      ATkDetails: TLazEditTokenDetails = []): TLazEditTextAttribute; override;
    function GetTokenClass: TLazEditTokenClass; override;
    function GetEol: Boolean; override;
    function GetRange: Pointer; override;
    function GetToken: String; override;
    function GetTokenID: TtkTokenKind;
    function GetTokenAttribute: TLazEditTextAttribute; override;
    function GetTokenKind: Integer; override;
    procedure Next; override;
    procedure SetRange(Value: Pointer); override;
    procedure ResetRange; override;
    procedure GetTokenEx(out TokenStart: PChar; out TokenLength: integer); override;
    function GetTokenPos: Integer; override;
  published
    property AttributeAttri: TLazEditHighlighterAttributes index attribAttribute read FAttributeAttri write SetAttribute;
    property ReservedAttri: TLazEditHighlighterAttributes index attribReserved read FReservedAttri write SetAttribute;
    property NumberAttri: TLazEditHighlighterAttributes index attribNumber read FNumberAttri write SetAttribute;
    property SpaceAttri: TLazEditHighlighterAttributes index attribSpace read FSpaceAttri write SetAttribute;
    property SymbolAttri: TLazEditHighlighterAttributes index attribSymbol read FSymbolAttri write SetAttribute;
    property ValueAttri: TLazEditHighlighterAttributes index attribValue read FValueAttri write SetAttribute;
  end;

implementation

uses
  SynEditStrConst,
  SynEditStrConstExtra;


{ TSynJSONSyn }
function TSynJSONSyn.IsLineEnd(_Run: Integer): Boolean;
begin
  Result := (_Run >= FLineLen) or (LinePtr[_Run] = #10) or (LinePtr[_Run] = #13);
end;

procedure TSynJSONSyn.SetAttribute(AnIndex: TSynJSONAttribute;
  AValue: TLazEditHighlighterAttributes);
begin
  case AnIndex of
    attribAttribute: FAttributeAttri.Assign(AValue);
    attribReserved: FReservedAttri.Assign(AValue);
    attribNumber: FNumberAttri.Assign(AValue);
    attribSpace: FSpaceAttri.Assign(AValue);
    attribSymbol: FSymbolAttri.Assign(AValue);
    attribValue: FValueAttri.Assign(AValue);
  end;
end;

constructor TSynJSONSyn.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  //FCaseSensitive := True;

  // Attribute
  FAttributeAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrAttributeName);
  FAttributeAttri.Foreground := clNavy;
  AddAttribute(FAttributeAttri);

  // reserved words ("true", "false", "null")
  FReservedAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrReservedWord);
  FReservedAttri.Style := [fsBold];
  AddAttribute(FReservedAttri);

  // numbers
  FNumberAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrNumber);
  FNumberAttri.Foreground := clRed;
  AddAttribute(FNumberAttri);

  // spaces
  FSpaceAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSpace);
  AddAttribute(FSpaceAttri);

  // symbols
  FSymbolAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSymbol);
  FSymbolAttri.Foreground := clGreen;
  AddAttribute(FSymbolAttri);

  // Value
  FValueAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrValue);
  FValueAttri.Foreground := clBlue;
  AddAttribute(FValueAttri);

  SetAttributesOnChange(@DefHighlightChange);
  FRange := rsUnknown;
end;

procedure TSynJSONSyn.CloseArrayProc;
begin
  SymbolProc;
  FRange := rsUnknown;
end;

procedure TSynJSONSyn.CloseObjectProc;
begin
  SymbolProc;
  FRange := rsUnknown;
end;

procedure TSynJSONSyn.ColonProc;
begin
  SymbolProc;
  FRange := rsObjectValue;
end;

procedure TSynJSONSyn.CommaProc;
begin
  SymbolProc;
  if FRange = rsObjectValue then
    FRange := rsAttribute;
end;

procedure TSynJSONSyn.CRProc;
begin
  FTokenID := tkSpace;
  Inc(Run);
  if LinePtr[Run] = #10 then Inc(Run);
end;

procedure TSynJSONSyn.LFProc;
begin
  FTokenID := tkSpace;
  Inc(Run);
end;

procedure TSynJSONSyn.NullProc;
begin
  FTokenID := tkNull;
  Inc(Run);
end;

procedure TSynJSONSyn.NumberProc;

  function ExpectDigit: Boolean;
  begin
    Result := LinePtr[Run] in  ['0'..'9'];
    while LinePtr[Run] in  ['0'..'9'] do
      Inc(Run);
  end;

begin
  FTokenID := tkNumber;

  if LinePtr[Run] = '-' then
    Inc(Run);

  // ensure that a zero is followed by a dot
  if LinePtr[Run] = '0' then
    if LinePtr[Run + 1] <> '.' then
    begin
      FTokenID := tkUnknown;
      while (LinePtr[Run] <> #32) and not IsLineEnd(Run) do Inc(Run);
      Exit;
    end;

  // at least any digit must appear here
  if not ExpectDigit then
  begin
    FTokenID := tkUnknown;
    while (LinePtr[Run] <> #32) and not IsLineEnd(Run) do Inc(Run);
    Exit;
  end;

  // check for dot
  if LinePtr[Run] = '.' then
  begin
    // advance
    Inc(Run);

    // at least any digit must appear after a dot!
    if not ExpectDigit then
    begin
      FTokenID := tkUnknown;
      while (LinePtr[Run] <> #32) and not IsLineEnd(Run) do Inc(Run);
      Exit;
    end;
  end;

  // check for an exponent
  if LinePtr[Run] in ['e', 'E'] then
  begin
    Inc(Run);

    // allow +/- here
    if (LinePtr[Run] in ['+', '-']) then
      Inc(Run);

    // at least any digit must appear here
    if not ExpectDigit then
    begin
      FTokenID := tkUnknown;
      while (LinePtr[Run] <> #32) and not IsLineEnd(Run) do Inc(Run);
      Exit;
    end;
  end;
end;

procedure TSynJSONSyn.OpenArrayProc;
begin
  SymbolProc;
  FRange := rsArrayValue;
end;

procedure TSynJSONSyn.OpenObjectProc;
begin
  SymbolProc;
  FRange := rsAttribute;
end;

procedure TSynJSONSyn.ReservedWordProc;

  procedure SkipToken;
  begin
    while (LinePtr[Run] <> #32) and (LinePtr[Run] <> ',') and not IsLineEnd(Run) do
      Inc(Run);
  end;

begin
  FTokenID := tkUnknown;
  case LinePtr[Run] of
    'n':
      if (LinePtr[Run + 1] = 'u') and
         (LinePtr[Run + 2] = 'l') and
         (LinePtr[Run + 3] = 'l') then
      begin
        FTokenID := tkReserved;
        Inc(Run, 4);
      end
      else
        SkipToken;
    't':
      if (LinePtr[Run + 1] = 'r') and
         (LinePtr[Run + 2] = 'u') and
         (LinePtr[Run + 3] = 'e') then
      begin
        FTokenID := tkReserved;
        Inc(Run, 4);
      end
      else
        SkipToken;
    'f':
      if (LinePtr[Run + 1] = 'a') and
         (LinePtr[Run + 2] = 'l') and
         (LinePtr[Run + 3] = 's') and
         (LinePtr[Run + 4] = 'e') then
      begin
        FTokenID := tkReserved;
        Inc(Run, 5);
      end
      else
        SkipToken;
    else
      SkipToken;
  end;
end;

procedure TSynJSONSyn.SpaceProc;
begin
  Inc(Run);
  FTokenID := tkSpace;
  while (LinePtr[Run] <= #32) and not IsLineEnd(Run) do Inc(Run);
end;

procedure TSynJSONSyn.StringProc;

  function IsHex(Digit: AnsiChar): Boolean; overload;
  begin
    Result := (Digit in ['0'..'9', 'A'..'F', 'a'..'f']);
  end;

  function IsHex(Digit: WideChar): Boolean; overload;
  begin
    Result := (Digit in ['0'..'9', 'A'..'F', 'a'..'f']);
  end;

begin
  FTokenID := tkString;

  repeat
    Inc(Run);
    case LinePtr[Run] of
      '"':
        begin
          Inc(Run);
          Break;
        end;
      '\':
        case LinePtr[Run + 1] of
          '"', '/', '\', 'b', 'f', 'n', 'r', 't':
            Inc(Run);
          'u':
            begin
              Inc(Run);
              if not (IsHex(LinePtr[Run + 1]) and IsHex(LinePtr[Run + 2]) and
                IsHex(LinePtr[Run + 3]) and IsHex(LinePtr[Run + 4])) then
              begin
                // a 4 hex digit is expected
                FTokenID := tkUnknown;
                while not (LinePtr[Run] in [#32, '"']) and not IsLineEnd(Run) do
                  Inc(Run);
                Exit;
              end;
              Inc(Run, 4);
            end;
        end;
    end;
  until IsLineEnd(Run);
end;

procedure TSynJSONSyn.SymbolProc;
begin
  Inc(Run);
  FTokenID := tkSymbol;
end;

procedure TSynJSONSyn.UnknownProc;
begin
  Inc(Run);
  FTokenID := tkUnknown;
end;

procedure TSynJSONSyn.InitForScanningLine;
begin
  inherited;
  fLineLen := StrLen(LinePtr);
  Run := 0;
  Next;
end;

procedure TSynJSONSyn.Next;
begin
  FTokenPos := Run;
  case LinePtr[Run] of
    #0: NullProc;
    #1..#9, #11, #12, #14..#32: SpaceProc;
    #10: LFProc;
    #13: CRProc;
    '0'..'9', '-': NumberProc;
    't',
    'f',
    'n' : ReservedWordProc;
    '"': StringProc;
    ':': ColonProc;
    '{': OpenObjectProc;
    '[': OpenArrayProc;
    '}': CloseObjectProc;
    ']': CloseArrayProc;
    ',' : CommaProc;
    else UnknownProc;
  end;

end;

function TSynJSONSyn.GetTokenClass: TLazEditTokenClass;
begin
  case fTokenID of
    tkString: Result := tcString;
    tkReserved: Result := tcKeyword;
    tkNumber: Result := tcNumber;
    tkSpace: Result := tcWhiteSpace;
    tkSymbol: Result := tcSymbol;
  else
    Result := tcUnknown;
  end;
end;

function TSynJSONSyn.GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
  ATkDetails: TLazEditTokenDetails): TLazEditTextAttribute;
begin
  case ATkClass of
    tcKeyword: Result := FReservedAttri;
    tcIdentifier: Result := FAttributeAttri;
    tcWhiteSpace: Result := FSpaceAttri;
    tcSymbol: Result := FSymbolAttri;
    tcString: Result := FValueAttri;
  else
    Result := nil;
  end;
end;

function TSynJSONSyn.GetEol: Boolean;
begin
  Result := Run = FLineLen + 1;
end;

function TSynJSONSyn.GetRange: Pointer;
begin
  Result := Pointer(PtrUInt(FRange));
end;

function TSynJSONSyn.GetTokenID: TtkTokenKind;
begin
  Result := FTokenID;
end;

function TSynJSONSyn.GetTokenAttribute: TLazEditTextAttribute;
begin
  case GetTokenID of
    tkString:
      if FRange in [rsObjectValue, rsArrayValue] then
        Result := FValueAttri
      else
        Result := FAttributeAttri;
    tkReserved: Result := FReservedAttri;
    tkNumber: Result := FNumberAttri;
    tkSpace: Result := FSpaceAttri;
    tkSymbol: Result := FSymbolAttri;
    tkUnknown: Result := FAttributeAttri;
    else Result := nil;
  end;
end;

function TSynJSONSyn.GetTokenKind: Integer;
begin
  Result := Ord(FTokenID);
end;

procedure TSynJSONSyn.ResetRange;
begin
  FRange := rsUnknown;
end;

procedure TSynJSONSyn.SetRange(Value: Pointer);
begin
  FRange := TRangeState(UIntPtr(Value));
end;

procedure TSynJSONSyn.GetTokenEx(out TokenStart :PChar; out TokenLength :integer);
begin
  TokenLength := Run - fTokenPos;
  TokenStart  := LinePtr + fTokenPos;
end;

function TSynJSONSyn.GetTokenPos: Integer;
begin
  Result := fTokenPos;
end;

function TSynJSONSyn.GetToken: String;
var
  Len: LongInt;
begin
  Len := Run - fTokenPos;
  SetString(Result, (LinePtr + fTokenPos), Len);
end;


function TSynJSONSyn.GetInitialDefaultFileFilterMask: string;
begin
  Result := SYNS_FilterJSON;
end;

class function TSynJSONSyn.GetLanguageName: string;
begin
  Result := SYNS_LangJSON;
end;

function TSynJSONSyn.GetSampleSource: String;
begin
  Result :=
    '{'#13#10 +
    '  "firstName": "John",'#13#10 +
    '  "lastName": "Smith",'#13#10 +
    '  "isAlive": true,'#13#10 +
    '  "age": 25,'#13#10 +
    '  "height_cm": 167.6,'#13#10 +
    '  "address": {'#13#10 +
    '    "streetAddress": "21 2nd Street",'#13#10 +
    '    "city": "New York",'#13#10 +
    '    "state": "NY",'#13#10 +
    '    "postalCode": "10021-3100"'#13#10 +
    '  },'#13#10 +
    '  "phoneNumbers": ['#13#10 +
    '    {'#13#10 +
    '      "type": "home",'#13#10 +
    '      "number": "212 555-1234"'#13#10 +
    '    },'#13#10 +
    '    {'#13#10 +
    '      "type": "office",'#13#10 +
    '      "number": "646 555-4567"'#13#10 +
    '    }'#13#10 +
    '  ],'#13#10 +
    '  "face": "\uD83D\uDE02",'#13#10 +
    '  "children": [],'#13#10 +
    '  "spouse": null'#13#10 +
    '}';
end;

class function TSynJSONSyn.GetFriendlyLanguageName: string;
begin
  Result := SYNS_LangJSON;
end;

initialization
{$IFNDEF SYN_CPPB_1}
  RegisterPlaceableHighlighter(TSynJSONSyn);
{$ENDIF}
end.

