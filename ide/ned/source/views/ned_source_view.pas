//
// Nitro EDitor
// version 1.0
//
// Author: Grzegorz Molenda
// Created: 2024-12-27
// Modified: 2027-01
// All rights reserved.
//

unit ned_source_view;

interface

uses
  SysUtils,
  Classes,
  Messages,
  Controls,
  ExtCtrls,
  Forms,
  Menus,
  Generics.Collections,
  UCL.Form,
  UCL.ThemeManager,
  UCL.SymbolButton,
  UCL.ScrollBox,
  UCL.Panel,
  UCL.PopupMenu,
  ned_common_simple_types,
  ned_splitview_manager,
  ned_editor_buffer,
  ned_editor_view,
  ned_editor_context,
  ned_source_editor;

type
  TNEDViewForm = class(TUForm)
    pnlBaseView: TUPanel;
    //
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormActivate(Sender: TObject);
    procedure FormDeactivate(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: Char);
    procedure FormKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormResize(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    SplitManager: TNEDSplittingManager;
    Buffers: TObjectList<TNEDEditorBuffer>;
    Views: TObjectList<TNEDEditorForm>;
    MainView: TNEDEditorForm;
    //
    function FindBuffer(const FilePath: TNEDString; out FoundBuffer: TNEDEditorBuffer): Boolean;
    function FindView(const Buffer: TNEDEditorBuffer; out View: TNEDEditorForm; out Info: TNEDEditorInfo): Boolean;
    function OpenNewBuffer(const FilePath: TNEDString; out Buffer: TNEDEditorBuffer; const HostControl: TWinControl; var View: TNEDEditorForm; out Info: TNEDEditorInfo): Boolean;
    function OpenExistingBuffer(const Buffer: TNEDEditorBuffer; const HostControl: TWinControl; var View: TNEDEditorForm; out Info: TNEDEditorInfo): Boolean; // TNEDEditorView;
  public
    // OpenFile creates EditorContext, but not owns it
    function OpenFile(const FilePath: TNEDString; out EditorContext: TNEDEditorContext; const SplitType: TNEDSplitViewTypeEnum = stSplitNone): Boolean;
    procedure CloseEditorViews;
    procedure DisposeEditorForm(var EditorForm: TNEDEditorForm);
  end;

implementation

{$R *.dfm}

uses
  ned_home_page;

procedure TNEDViewForm.FormCreate(Sender: TObject);
begin
  SplitManager := TNEDSplittingManager.Create(pnlBaseView);
  Buffers := TObjectList<TNEDEditorBuffer>.Create(True);
  Views := TObjectList<TNEDEditorForm>.Create(False);
  MainView := Nil;
end;

procedure TNEDViewForm.FormDestroy(Sender: TObject);
begin
  FreeAndNil(Views);
  FreeAndNil(Buffers);
  FreeAndNil(SplitManager);
end;

procedure TNEDViewForm.FormActivate(Sender: TObject);
begin
//
end;

procedure TNEDViewForm.FormDeactivate(Sender: TObject);
begin
//
end;

procedure TNEDViewForm.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
//
end;

procedure TNEDViewForm.FormClose(Sender: TObject; var Action: TCloseAction);
begin
//
end;

procedure TNEDViewForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
//
end;

procedure TNEDViewForm.FormKeyPress(Sender: TObject; var Key: Char);
begin
//
end;

procedure TNEDViewForm.FormKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
//
end;

procedure TNEDViewForm.FormResize(Sender: TObject);
begin
//
end;

procedure TNEDViewForm.FormShow(Sender: TObject);
begin
//
end;

function TNEDViewForm.OpenFile(const FilePath: TNEDString; out EditorContext: TNEDEditorContext; const SplitType: TNEDSplitViewTypeEnum = stSplitNone): Boolean;
var
  SplitWindow: Boolean;
  Buffer: TNEDEditorBuffer;
  View: TNEDEditorForm;
  Info: TNEDEditorInfo;
  host_ctrl: TWinControl;
begin
  Result := False;
  EditorContext := Nil;
  View := MainView;
  host_ctrl := pnlBaseView;
  SplitWindow := SplitType > stSplitNone;
  if SplitWindow then begin
    host_ctrl:= SplitManager.Split(SplitType);
    View := Nil;
  end;
  //
  Info := Nil;
  if FindBuffer(FilePath, Buffer) then begin
    if FindView(Buffer, View, Info) then begin
      Assert(View <> Nil);
      Assert(Info <> Nil);
      View.SelectEditorByThumbstone(Info.Thumbstone);
      Result := False;
      Exit;
    end
    else begin
      if OpenExistingBuffer(Buffer, host_ctrl, View, Info) then begin
        if not Views.Contains(View) then
          Views.Add(View);
        if MainView = Nil then
          MainView := View;
      end;
    end;
  end
  else begin
    if OpenNewBuffer(FilePath, Buffer, host_ctrl, View, Info) then begin
      Buffers.Add(Buffer);
      if not Views.Contains(View) then
        Views.Add(View);
      if MainView = Nil then
        MainView := View;
    end;
  end;
  //
  Assert(Info <> Nil);
  EditorContext := TNEDEditorContext.Create(Buffer, Info);
  Result := True;
end;

procedure TNEDViewForm.CloseEditorViews;
var
  i: Integer;
  View: TNEDEditorForm;
begin
  for i := 0 to Views.Count - 1 do begin
    View := Views[i];
    Views[i] := Nil;
    View.Free;
  end;
end;

procedure TNEDViewForm.DisposeEditorForm(var EditorForm: TNEDEditorForm);
var
  i: Integer;
begin
  if EditorForm = Nil then
    Exit;
  //
  i := Views.IndexOf(EditorForm);
  if i > -1 then begin
    Views.Delete(i);
    if MainView = EditorForm then begin
      MainView := Nil;
      if not NEDHomeForm.Visible then
        NEDHomeForm.Show;
      NEDHomeForm.BringToFront;
    end;
    EditorForm.Free;
    EditorForm := Nil;
  end;
end;

function TNEDViewForm.FindBuffer(const FilePath: TNEDString; out FoundBuffer: TNEDEditorBuffer): Boolean;
var
  i: Integer;
  Buffer: TNEDEditorBuffer;
begin
  Result := False;
  FoundBuffer := Nil;
  for i := 0 to Buffers.Count - 1 do begin
    Buffer := Buffers.Items[i];
    if SameText(Buffer.FilePath, FilePath) then begin
      FoundBuffer := Buffer;
      Result := True;
      Exit;
    end;
  end;
end;

function TNEDViewForm.FindView(const Buffer: TNEDEditorBuffer; out View: TNEDEditorForm; out Info: TNEDEditorInfo): Boolean;
var
  EditorInfo: TNEDEditorInfo;
begin
  Result := False;
  Info := Nil;
  for EditorInfo in NEDEditorsInfo do begin
    if EditorInfo.Editor.Document = Buffer then begin
      View := TNEDEditorForm(GetParentForm(EditorInfo.Editor, False));
      Info := EditorInfo;
      Result := True;
      Exit;
    end;
  end;
end;

function TNEDViewForm.OpenNewBuffer(const FilePath: TNEDString; out Buffer: TNEDEditorBuffer; const HostControl: TWinControl; var View: TNEDEditorForm; out Info: TNEDEditorInfo): Boolean;
var
  Editor: TNEDEditorView;
begin
  try
    Buffer := TNEDEditorBuffer.Create;
    if View = Nil then begin
      View := TNEDEditorForm.Create(Self);
      View.Parent := HostControl;
      View.Align := alClient;
      View.Show;
      View.BringToFront;
    end;
    //
    Buffer.LoadFromFile(FilePath);
    Editor := View.NewEditor(Buffer, Info);
    Editor.Invalidate;
    Application.ProcessMessages;
    //
    //Buffer.LoadFromFile(FilePath);
    Buffer.Analyze; // send notification to the attached editor
    //
    Editor.SetFocus;
    //
    Result := True;
  except
    Result := False;
  end;
end;

function TNEDViewForm.OpenExistingBuffer(const Buffer: TNEDEditorBuffer; const HostControl: TWinControl; var View: TNEDEditorForm; out Info: TNEDEditorInfo): Boolean;
var
  Editor: TNEDEditorView;
begin
  try
    if View = Nil then begin
      View := TNEDEditorForm.Create(Self);
      View.Parent := HostControl;
      View.Align := alClient;
      View.Show;
      View.BringToFront;
    end;
    //
    Editor := View.NewEditor(Buffer, Info);
    Editor.Invalidate;
    Application.ProcessMessages;
    //
    Buffer.Reload;
    //
    Editor.SetFocus;
    //
    Result := True;
  except
    Result := False;
  end;
end;

end.

