//
// Nitro EDitor
// version 1.0
//
// Author: Grzegorz Molenda
// Created: 2024-12-27
// Modified: 2027-01
// All rights reserved.
//

unit ned_editor_highlighter;

interface

uses
  Classes,
  Graphics,
  Generics.Collections,
  ned_editor_lexer,
  ned_editor_texer,
  ned_editor_parser;

type
  TNEDHighlightStyleEnum = (
    hsDefault,
    //
    // lexical styles
    hsKeyword,
    hsIdentifier,
    hsCharacter,
    hsString,
    hsNumber,
    hsPunctuation,
    hsComment,
    hsOperator,
    //
    // semantic styles
    hsNamespace,
    //
    hsConstant,
    hsVariable,
    hsDeclaration,
    hsReference,
    hsType,
    hsFunction,
    hsProcedure,
    hsParameter,
    hsStatement,
    hsExpression,
    hsLabel,
    hsAttribute,
    hsDirective,
    hsDirectiveKeyword,
    hsCompilerVariable,
    hsAnnotation,
    // operators
    hsAssignment,
    hsComparison,
    hsArithmetic,
    hsLogical,
    hsBitwise,
    hsPointer,
    //
    // types
    hsNil,
    hsBoolean,
    hsInteger,
    hsFloating,
    hsEnum,
    hsEnumValue,
    hsSet,
    hsSetItem,
    hsRecord,
    hsStructure,
    // structures
    hsModule,
    hsBlock,
    hsClass,
    hsInterface,
    hsField,
    hsProperty,
    hsMethod,
    hsConstructor,
    hsDestructor,
    //
    // diagnostics
    hsHint,
    hsInformation,
    hsWarning,
    hsError,
    hsDeprecated,
    hsUnresolved,
    hsInvalid
  );

  TNEDFontDetails = packed record
    Background: TColor;
    Foreground: TColor;
    //FontSize: Integer;
    FontStyle: TFontStyles;
  end;

  TNEDHighlightRule = class
  private
    FStyle: TNEDHighlightStyleEnum;
    //
    FBackground: TColor;
    FForeground: TColor;
    FFontStyle: TFontStyles;
    //
    FEnabled: Boolean;
    //
    FOnChange: TNotifyEvent;
    //
    procedure SetBackground(const Value: TColor);
    procedure SetForeground(const Value: TColor);
    procedure SetFontStyle(const Value: TFontStyles);
    procedure SetEnabled(const Value: Boolean);
    //
    procedure Changed;
  public
    constructor Create(const AStyle: TNEDHighlightStyleEnum; const ADefaultFont: TFont);
    destructor Destroy; override;
    procedure Assign(Source: TNEDHighlightRule);
    //
    property Style: TNEDHighlightStyleEnum read FStyle;
    property FontBackground: TColor read FBackground write SetBackground;
    property FontForeground: TColor read FForeground write SetForeground;
    property FontStyle: TFontStyles read FFontStyle write SetFontStyle;
    property Enabled: Boolean read FEnabled write SetEnabled;
    //
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

  TNEDHighlightConfig = class
  private
    FRules: TObjectList<TNEDHighlightRule>;
    FDefaultFont: TFont;
    //
    function GetRulesCount: Integer;
    function GetRule(const AStyle: TNEDHighlightStyleEnum): TNEDHighlightRule;
    function GetRules(const AIndex: Integer): TNEDHighlightRule;
  public
    constructor Create(const ADefaultFont: TFont);
    destructor Destroy; override;
    procedure Assign(const ASource: TNEDHighlightConfig);
    //
    procedure Clear;
    //
    function AddRule(const AStyle: TNEDHighlightStyleEnum; const ADefaultFont: TFont): TNEDHighlightRule;
    function FindRule(const AStyle: TNEDHighlightStyleEnum): TNEDHighlightRule;
    function FindRuleIndex(const AStyle: TNEDHighlightStyleEnum): Integer;
    procedure ApplyTo(const AIndex: Integer; var AFormat: TNEDTokenFormat); overload;
    procedure ApplyTo(const AIndex: Integer; var ADetails: TNEDFontDetails); overload;
    //
    procedure SetDefaultRules(const ADefaultFont: TFont);
    //
    property RulesCount: Integer read GetRulesCount;
    property Rule[const AStyle: TNEDHighlightStyleEnum]: TNEDHighlightRule read GetRule;
    property Rules[const AIndex: Integer]: TNEDHighlightRule read GetRules;
  end;

implementation

uses
  Windows;

{ TNEDHighlightRule }

constructor TNEDHighlightRule.Create(const AStyle: TNEDHighlightStyleEnum; const ADefaultFont: TFont);
begin
  inherited Create;
  FStyle := AStyle;

  FBackground := clDefault;
  FForeground := clDefault;
  FFontStyle := ADefaultFont.Style;
  FEnabled := True;
end;

destructor TNEDHighlightRule.Destroy;
begin
  inherited;
end;

procedure TNEDHighlightRule.SetBackground(const Value: TColor);
begin
  if FBackground <> Value then begin
    FBackground := Value;
    Changed;
  end;
end;

procedure TNEDHighlightRule.SetForeground(const Value: TColor);
begin
  if FForeground <> Value then begin
    FForeground := Value;
    Changed;
  end;
end;

procedure TNEDHighlightRule.SetFontStyle(const Value: TFontStyles);
begin
  if FFontStyle <> Value then begin
    FFontStyle := Value;
    Changed;
  end;
end;

procedure TNEDHighlightRule.SetEnabled(const Value: Boolean);
begin
  if FEnabled <> Value then begin
    FEnabled := Value;
    Changed;
  end;
end;

procedure TNEDHighlightRule.Assign(Source: TNEDHighlightRule);
begin
  if Source = Nil then
    Exit;

  FStyle := Source.FStyle;

  FBackground := Source.FBackground;
  FForeground := Source.FForeground;
  FFontStyle := Source.FFontStyle;
  FEnabled := Source.FEnabled;
end;

procedure TNEDHighlightRule.Changed;
begin
  if Assigned(FOnChange) then
    FOnChange(Self);
end;

{ TNEDHighlightConfig }

constructor TNEDHighlightConfig.Create(const ADefaultFont: TFont);
begin
  inherited Create;
  FRules := TObjectList<TNEDHighlightRule>.Create(True);
  FDefaultFont := ADefaultFont;
  SetDefaultRules(ADefaultFont);
end;

destructor TNEDHighlightConfig.Destroy;
begin
  Clear;
  FRules.Free;
  inherited Destroy;
end;

procedure TNEDHighlightConfig.Assign(const ASource: TNEDHighlightConfig);
var
  I: Integer;
  Rule: TNEDHighlightRule;
begin
  if ASource = Nil then
    Exit;

  Clear;

  for I := 0 to ASource.RulesCount - 1 do begin
    Rule := AddRule(ASource.Rules[I].Style, FDefaultFont);
    Rule.Assign(ASource.Rules[I]);
  end;
end;

function TNEDHighlightConfig.GetRulesCount: Integer;
begin
  Result := FRules.Count;
end;

function TNEDHighlightConfig.GetRule(const AStyle: TNEDHighlightStyleEnum): TNEDHighlightRule;
begin
  Result := FindRule(AStyle);
end;

function TNEDHighlightConfig.GetRules(const AIndex: Integer): TNEDHighlightRule;
begin
  Result := FRules.Items[AIndex];
end;

procedure TNEDHighlightConfig.Clear;
begin
  FRules.Clear;
end;

function TNEDHighlightConfig.AddRule(const AStyle: TNEDHighlightStyleEnum; const ADefaultFont: TFont): TNEDHighlightRule;
begin
  Result := FindRule(AStyle);
  if Result <> Nil then
    Exit;

  Result := TNEDHighlightRule.Create(AStyle, ADefaultFont);
  FRules.Add(Result);
end;

function TNEDHighlightConfig.FindRule(const AStyle: TNEDHighlightStyleEnum): TNEDHighlightRule;
var
  I: Integer;
begin
  Result := Nil;

  for I := 0 to FRules.Count - 1 do begin
    if FRules[I].Style = AStyle then begin
      Result := FRules[I];
      Exit;
    end;
  end;
end;

function TNEDHighlightConfig.FindRuleIndex(const AStyle: TNEDHighlightStyleEnum): Integer;
begin
  for Result := 0 to FRules.Count - 1 do begin
    if FRules[Result].Style = AStyle then begin
      Exit;
    end;
  end;
  Result := -1;
end;

procedure TNEDHighlightConfig.ApplyTo(const AIndex: Integer; var AFormat: TNEDTokenFormat);
var
  Rule: TNEDHighlightRule;
begin
  Rule := Rules[AIndex];
  if not Rule.Enabled then
    Exit;

  AFormat.StyleID := AIndex;
//  AFormat.FontBackground := FBackground;
//  AFormat.FontForeground := FForeground;
//  AFormat.FontStyle := FFontStyle;
end;

procedure TNEDHighlightConfig.ApplyTo(const AIndex: Integer; var ADetails: TNEDFontDetails);
var
  Rule: TNEDHighlightRule;
begin
  Rule := Rules[AIndex];
  if not Rule.Enabled then
    Exit;

//  ADetails.StyleID := AIndex;
  ADetails.Background := Rule.FontBackground;
  ADetails.Foreground := Rule.FontForeground;
  ADetails.FontStyle := Rule.FontStyle;
end;

procedure TNEDHighlightConfig.SetDefaultRules(const ADefaultFont: TFont);
var
  Rule: TNEDHighlightRule;
begin
  Clear;
  //
  Rule := AddRule(hsDefault, ADefaultFont);
  Rule.FontForeground := clWhite;

  //
  // lexical styles
  Rule := AddRule(hsComment, ADefaultFont);
  Rule.FontForeground := clDkGray; // clGray;
  //Rule.FontStyle := [fsItalic];

  Rule := AddRule(hsKeyword, ADefaultFont);
  Rule.FontForeground := clLime; // clMoneyGreen; // clBlue;
  Rule.FontStyle := [fsBold];

  Rule := AddRule(hsIdentifier, ADefaultFont);
  Rule.FontForeground := clSkyBlue;

  Rule := AddRule(hsCharacter, ADefaultFont);
  Rule.FontForeground := clWebBlanchedAlmond;

  Rule := AddRule(hsString, ADefaultFont);
  Rule.FontForeground := clAqua; // clGreen;

  Rule := AddRule(hsNumber, ADefaultFont);
  Rule.FontForeground := clFuchsia; // clPurple;

  Rule := AddRule(hsPunctuation, ADefaultFont);
  Rule.FontForeground := clYellow;

  Rule := AddRule(hsDirective, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsDirectiveKeyword, ADefaultFont);
  Rule.FontForeground := clWebSandyBrown;

  Rule := AddRule(hsCompilerVariable, ADefaultFont);
  Rule.FontForeground := clWebLightPink;

  Rule := AddRule(hsOperator, ADefaultFont);
  Rule.FontForeground := clWebOrange;

  Rule := AddRule(hsAnnotation, ADefaultFont);
  Rule.FontForeground := clWhite;

  //
  // semantic styles
  Rule := AddRule(hsNamespace, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsType, ADefaultFont);
  Rule.FontForeground := clWebOrange; // clTeal;
  Rule.FontStyle := [fsBold];

  Rule := AddRule(hsConstant, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsVariable, ADefaultFont);
  Rule.FontForeground := clWhite;

//  FDeclarationFont.Color := clGreen;
  Rule := AddRule(hsDeclaration, ADefaultFont);
  Rule.FontForeground := RGB(255, 92, 92);
  Rule.FontStyle := [fsBold];

  Rule := AddRule(hsReference, ADefaultFont);
  Rule.FontForeground := clTeal;

  Rule := AddRule(hsFunction, ADefaultFont);
  Rule.FontForeground := clBlue; // clOlive;

  Rule := AddRule(hsProcedure, ADefaultFont);
  Rule.FontForeground := clBlue;

  Rule := AddRule(hsParameter, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsStatement, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsExpression, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsLabel, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsAttribute, ADefaultFont);
  Rule.FontForeground := clWhite;

  // operators
  Rule := AddRule(hsAssignment, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsComparison, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsArithmetic, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsLogical, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsBitwise, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsPointer, ADefaultFont);
  Rule.FontForeground := clWhite;

  //
  // types
  Rule := AddRule(hsNil, ADefaultFont);
  Rule.FontForeground := clGreen;

  Rule := AddRule(hsBoolean, ADefaultFont);
  Rule.FontForeground := clGreen;

  Rule := AddRule(hsInteger, ADefaultFont);
  Rule.FontForeground := clGreen;

  Rule := AddRule(hsFloating, ADefaultFont);
  Rule.FontForeground := clGreen;

  Rule := AddRule(hsEnum, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsEnumValue, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsSet, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsSetItem, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsRecord, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsStructure, ADefaultFont);
  Rule.FontForeground := clWebGold; // clPurple;
  Rule.FontStyle := [fsBold];

  //
  // structures

  Rule := AddRule(hsModule, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsBlock, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsClass, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsInterface, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsField, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsProperty, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsMethod, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsConstructor, ADefaultFont);
  Rule.FontForeground := clWhite;

  Rule := AddRule(hsDestructor, ADefaultFont);
  Rule.FontForeground := clWhite;

  //
  // diagnostics
  Rule := AddRule(hsHint, ADefaultFont);
  Rule.FontForeground := clWebLightGreen;
  Rule.FontStyle := [fsUnderline];

  Rule := AddRule(hsInformation, ADefaultFont);
  Rule.FontForeground := clWebLightCyan;
  Rule.FontStyle := [fsUnderline];

  Rule := AddRule(hsWarning, ADefaultFont);
  Rule.FontForeground := clWebLightPink;
  Rule.FontStyle := [fsUnderline];

//  FErrorFont.Color := clRed;
  Rule := AddRule(hsError, ADefaultFont);
  Rule.FontForeground := clRed;
  Rule.FontStyle := [fsUnderline];

  Rule := AddRule(hsDeprecated, ADefaultFont);
  Rule.FontForeground := clWebDarkViolet;
  Rule.FontStyle := [fsUnderline];

  Rule := AddRule(hsUnresolved, ADefaultFont);
  Rule.FontForeground := clWebDarkOrchid;
  Rule.FontStyle := [fsUnderline];

  Rule := AddRule(hsInvalid, ADefaultFont);
  Rule.FontForeground := clWebDarkMagenta;
  Rule.FontStyle := [fsUnderline];
end;

end.

