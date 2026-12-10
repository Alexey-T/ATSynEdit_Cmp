{
Copyright (C) Alexey Torgashin, uvviewsoft.com
License: MPL 2.0 or LGPL
}
unit ATSynEdit_Cmp_Form;

{$mode objfpc}{$H+}
{$ScopedEnums on}

interface

uses
  Classes, SysUtils, Types, Forms, Controls, Graphics,
  Dialogs, ExtCtrls,
  LCLType,
  ATSynEdit,
  ATListbox;

type
  TATCompletionPropEvent = procedure (Sender: TObject;
    AContent: TStringList; out ACharsLeft, ACharsRight: integer) of object;
  TATCompletionResultEvent = procedure (Sender: TObject;
    const ASnippetId: string; ASnippetIndex: integer) of object;

{
AContent is a list of strings. Each string is '|'-separated items.
Usually item_0 is prefix to show,
        item_1 is actual text (inserted on Enter),
        item_2, item_3 etc are only to show in listbox.
e.g. 'func|FuncOne|'
     'func|FuncTwo|(param1, param2)'#9'Function help'
     'var|VarName1|'
     'var|VarName2|'#9'Some description'
Also item_1 can have suffixes after chr(1): text+#1+suffix_before_caret+#1+suffix_after_caret.
Also you can append #9'Text' to show a description in a tooltip out of the listbox.
}

procedure EditorShowCompletionListbox(AEd: TATSynEdit;
  AOnGetProp: TATCompletionPropEvent;
  AOnResult: TATCompletionResultEvent = nil;
  AOnChoose: TATCompletionResultEvent = nil;
  const ASnippetId: string = '';
  ASelectedIndex: integer = 0;
  AAllowCarets: boolean = false);

procedure EditorGetCurrentWord(Ed: TATSynEdit;
  APosX, APosY: integer;
  const ANonWordChars: UnicodeString;
  out AWord: UnicodeString;
  out ACharsLeft, ACharsRight: integer);

type
  TATCompletionUpdateReason = (
    CharTyped,
    CaretMoved,
    CharDeletedLeft,
    CharDeletedRight,
    WordDeleted,
    ShowInitial,
    ShowAgainByTrailingChar,
    ShowAgainByTimer
  );

type
  { TFormATSynEditComplete }

  TFormATSynEditComplete = class(TForm)
    Listbox: TATListbox;
    TimerUpdater: TTimer;
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormDeactivate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormShow(Sender: TObject);
    procedure FormUTF8KeyPress(Sender: TObject; var UTF8Key: TUTF8Char);
    procedure ListboxClick(Sender: TObject);
    procedure ListboxDrawItem(Sender: TObject; C: TCanvas; AIndex: integer; const ARect: TRect);
    procedure TimerUpdaterTimer(Sender: TObject);
  private
    { private declarations }
    FTimerClosing: TTimer;
    SList: TStringlist;
    FOnGetProp: TATCompletionPropEvent;
    FOnResult: TATCompletionResultEvent;
    FOnChoose: TATCompletionResultEvent;
    FEdit: TATSynEdit;
    FCharsLeft,
    FCharsRight: integer;
    FHintWnd: THintWindow;
    FLastHint: string;
    FSnippetId: string;
    FSelectedIndex: integer;
    FOldCaretStopUnfocused: boolean;
    FOldDimUnfocusedBack: integer;
    FOldSaved: boolean;
    FUpdateForCaret: TPoint;
    procedure DoHintHide;
    procedure DoHintShow(const AHint: string);
    procedure DoReplaceTo(const AStr: string; AWithBracket: boolean);
    procedure DoResult;
    procedure UpdateData(AReason: TATCompletionUpdateReason);
    function GetItemText(const AText: string; AIndex: integer): string;
    procedure GetResultText(out AText: string; out AWithBracket: boolean);
    procedure EditorOptionsSave;
    procedure EditorOptionsRestore;
    procedure SetEditor(AValue: TATSynEdit);
    procedure TimerClosingTimer(Sender: TObject);
    {$ifdef windows}
    procedure CreateParams(var Params: TCreateParams); override;
    {$endif}
    procedure UpdateListboxItemHeight;
  public
    { public declarations }
    property Editor: TATSynEdit read FEdit write SetEditor;
    property OnGetProp: TATCompletionPropEvent read FOnGetProp write FOnGetProp;

    //OnResult must handle: insertion of final result (and anything after insertion)
    //if OnResult is set, OnChoose won't be called
    property OnResult: TATCompletionResultEvent read FOnResult write FOnResult;

    //OnChoose must handle: moment _after_ insertion of final result
    property OnChoose: TATCompletionResultEvent read FOnChoose write FOnChoose;

    property SnippetId: string read FSnippetId write FSnippetId;
    property SelectedIndex: integer read FSelectedIndex write FSelectedIndex;
  end;

const
  cCompletionColumnCount = 5;

type
  TATCompletionUpDownAtEdge = (
    Ignore,
    Wrap,
    CloseForm
    );

  TATCompletionOptions = record
    MonoFont: boolean;
    CommitIfSingleItem: boolean;
    ColorFontPrefix: TColor;
    ColorFontParams: TColor;
    CommitChars: string;
    CommitOnEnter: boolean;
    CommitOnTab: boolean;
    CloseChars: string;
    IndexOfText: integer;
    IndexOfDesc: integer;
    ColumnsSep: char;
    HintSep: char;
    HintMultiLineSep: char;
    HintOnlyInTooltip: boolean;
    SuffixSep: char; //after completion value it can be 2 suffixes: value+sep+suffix1+sep+suffix2; and suffix2 won't shift caret.X
    AppendOpeningBracket: boolean;
    TrailingCharToShowAgain: char;
    ListSort: boolean;
    UpDownAtEdge: TATCompletionUpDownAtEdge;
    BorderSize: integer;
    FormWidth: integer;
    FormMaxVisibleItems: integer;
    HintWidth: integer;
    TextIndentLeftCol: integer;
    TextIndentRightCol: integer;
    TextIndent: integer;
    ClosingTimerInverval: integer;
    ReplaceOnRight: boolean;
    ShortcutForAutocomplete: TShortCut;
    CommandForShitchTab: integer;
    SymbolsAllowedBeforeCaret: string;
  end;

const
  CompletionSignatureHTML = '<html>';

var
  CompletionOps: TATCompletionOptions;

var
  FormAutoCompletion: TFormATSynEditComplete = nil;

procedure CloseFormAutoCompletion;

implementation

uses
  Math,
  LCLIntf, //SetWindowPos()
  ATCanvasPrimitives,
  ATStrings,
  ATStringProc,
  ATStringProc_Separator,
  ATSynEdit_Carets,
  ATSynEdit_Commands,
  ATSynEdit_Cmp_RenderHTML,
  ATSynEdit_Keymap,
  ATFlatThemes;

{$R *.lfm}

procedure SDeleteHtmlTags(var S: string);
var
  i, j, Len: SizeInt;
  InTag: Boolean;
begin
  Len := Length(S);
  if Len = 0 then Exit;

  UniqueString(S);
  j := 1;
  InTag := False;

  for i := 1 to Len do
  begin
    case S[i] of
      '<': InTag := True;
      '>': InTag := False;
    else
      if not InTag then
      begin
        S[j] := S[i];
        Inc(j);
      end;
    end;
  end;

  if j <= Len then
    SetLength(S, j - 1);
end;


procedure CloseFormAutoCompletion;
begin
  if Assigned(FormAutoCompletion) and FormAutoCompletion.Visible then
    FormAutoCompletion.Close;
end;

function EditorGetLefterWordChars(Ed: TATSynEdit; AX, AY: integer): integer;
var
  St: TATStrings;
  i: integer;
  SLine: UnicodeString;
begin
  Result:= 0;
  St:= Ed.Strings;
  if not St.IsIndexValid(AY) then exit;
  if AX>St.LinesLen[AY] then exit;
  SLine:= St.LineSub(AY, 1, AX);
  for i:= AX-1 downto 0 do
  begin
    if not IsCharWord(SLine[i+1], Ed.OptNonWordChars) then
      Break;
    Inc(Result);
  end;
end;

function EditorGetLefterWord(Ed: TATSynEdit): UnicodeString;
var
  Caret: TATCaretItem;
  NChars: integer;
begin
  Result:= '';
  if Ed.Carets.Count<>1 then exit;
  Caret:= Ed.Carets[0];
  if not Ed.Strings.IsIndexValid(Caret.PosY) then exit;

  NChars:= EditorGetLefterWordChars(Ed, Caret.PosX, Caret.PosY);
  if NChars=0 then exit;
  Result:= Ed.Strings.LineSub(Caret.PosY, Max(1, Caret.PosX+1-NChars), NChars);
end;

function EditorSupportsCompletionAtCaret(Ed: TATSynEdit): boolean;
var
  Caret: TATCaretItem;
  NChars: integer;
  ch: WideChar;
begin
  Result:= false;
  if Ed.Carets.Count<>1 then exit;
  Caret:= Ed.Carets[0];
  if not Ed.Strings.IsIndexValid(Caret.PosY) then exit;

  //allow completion at line start: needed for Codeium plugin
  if Caret.PosX=0 then exit(true);

  NChars:= EditorGetLefterWordChars(Ed, Caret.PosX, Caret.PosY);
  if NChars>0 then
    Result:= true
  else
  begin
    ch:= Ed.Strings.LineCharAt(Caret.PosY, Caret.PosX);
    Result:= Pos(ch, CompletionOps.SymbolsAllowedBeforeCaret)>0;
  end;
end;

procedure EditorShowCompletionListbox(AEd: TATSynEdit;
  AOnGetProp: TATCompletionPropEvent;
  AOnResult: TATCompletionResultEvent = nil;
  AOnChoose: TATCompletionResultEvent = nil;
  const ASnippetId: string = '';
  ASelectedIndex: integer = 0;
  AAllowCarets: boolean = false);
begin
  if AEd.ModeReadOnly then exit;
  if AEd.Carets.Count>1 then
    if not AAllowCarets then exit;

  if FormAutoCompletion=nil then
    FormAutoCompletion:= TFormATSynEditComplete.Create(nil);

  FormAutoCompletion.Listbox.ItemIndex:= 0;
  FormAutoCompletion.Listbox.ItemTop:= 0;
  FormAutoCompletion.Editor:= AEd;
  FormAutoCompletion.SelectedIndex:= ASelectedIndex;
  FormAutoCompletion.SnippetId:= ASnippetId;
  FormAutoCompletion.OnGetProp:= AOnGetProp;
  FormAutoCompletion.OnResult:= AOnResult;
  FormAutoCompletion.OnChoose:= AOnChoose;
  FormAutoCompletion.UpdateData(TATCompletionUpdateReason.ShowInitial);
end;

procedure TFormATSynEditComplete.DoReplaceTo(const AStr: string; AWithBracket: boolean);
var
  Caret: TATCaretItem;
  Pos, Shift, PosAfter: TPoint;
  StrText, Str1, Str2, StrToInsert: atString;
  Sep: TATStringSeparator;
  NCharsLeftNew: integer;
  iCaret: integer;
begin
  if AStr='' then exit;
  if Editor.Carets.Count=0 then exit;

  Sep.Init(AStr, CompletionOps.SuffixSep);
  Sep.GetItemStr(StrText);
  Sep.GetItemStr(Str1);
  Sep.GetItemStr(Str2);

  //must support multi-carets, for HTML
  Editor.Strings.BeginUndoGroup;
  try
    for iCaret:= 0 to Editor.Carets.Count-1 do
    begin
      Caret:= Editor.Carets[iCaret];
      Pos.X:= Caret.PosX;
      Pos.Y:= Caret.PosY;

      //updated count of word-chars lefter than caret;
      //it is different, when in CudaText user types fast and auto-completion auto-show triggers
      NCharsLeftNew:= EditorGetLefterWordChars(Editor, Pos.X, Pos.Y);

      FCharsLeft:= Min(Pos.X, FCharsLeft);
      if FCharsLeft<NCharsLeftNew then
        FCharsLeft:= NCharsLeftNew;
      Dec(Pos.X, FCharsLeft);

      Editor.Strings.TextDeleteRight(Pos.X, Pos.Y, FCharsLeft+FCharsRight, Shift, PosAfter, false);

      StrToInsert:= StrText+Str1+Str2;

      if AWithBracket then
        if Editor.Strings.TextSubstring(Pos.X, Pos.Y, Pos.X+1, Pos.Y)<>'(' then
        begin
          StrToInsert+= '()';
          Str2:= ')';
        end;

      Editor.Strings.TextInsert(Pos.X, Pos.Y, StrToInsert, false, Shift, PosAfter);

      //adjust markers/attrs
      Editor.UpdateCaretsAndMarkersOnEditing(iCaret+1,
        Pos,
        Pos,
        Point(Length(StrToInsert) - FCharsLeft-FCharsRight, 0),
        PosAfter
        );

      Caret.PosX:= Pos.X+Length(StrToInsert)-Length(Str2);
      Caret.EndX:= -1;
      Caret.EndY:= -1;
    end;
  finally
    Editor.Strings.EndUndoGroup;
    Editor.DoEventChange(Editor.Carets[0].PosY);
    Editor.Update(true);
  end;
end;

{ TFormATSynEditComplete }

procedure TFormATSynEditComplete.FormCreate(Sender: TObject);
begin
  SList:= TStringList.Create;
  SList.TextLineBreakStyle:= tlbsLF;
  FHintWnd:= THintWindow.Create(Self);
end;

{$ifdef windows}
procedure TFormATSynEditComplete.CreateParams(var Params: TCreateParams);
begin
  inherited CreateParams(Params);
  //fix CudaText issue #6267: completion listbox must not participate in any
  //focus/activation switch on show/hide; every focus churn generates
  //WM_KILLFOCUS/WM_SETFOCUS cascades and repaints of custom-drawn sibling
  //controls (themed scrollbar, sidebar). $08000000 = WS_EX_NOACTIVATE.
  Params.ExStyle:= Params.ExStyle or $08000000;
end;
{$endif}

procedure TFormATSynEditComplete.FormDeactivate(Sender: TObject);
begin
  Close;
  EditorOptionsRestore;
end;

procedure TFormATSynEditComplete.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  DoHintHide;
  TimerUpdater.Enabled:= false;

  CloseAction:= caHide;

  //force focus to editor, fix CudaText issue #4111
  if FEdit.Visible and FEdit.Enabled and FEdit.CanFocus then
    FEdit.SetFocus;

  {
  //fix stopped caret blinking (could not find the real reason why blinking stops),
  //if pressing Esc with auto-completion opened
  FEdit.DoCommand(1{some not existing command}, TATCommandInvoke.Internal);
  }
  //above commented block is not needed after the fix in CudaText #5054
  //CudaText #6267: don't force the _synchronous_ full repaint of the editor here
  //(Update = repaint right now, inside the hide sequence; it repaints the editor
  //and cascades into scrollbar updates in one visible flash). Asynchronous
  //Invalidate is enough to restore the caret state which #5054 was about.
  FEdit.Invalidate;
end;

procedure TFormATSynEditComplete.FormDestroy(Sender: TObject);
begin
  SList.Free;
end;

procedure TFormATSynEditComplete.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  NShortCut: TShortCut;
  KeyHistory: TATKeyArray;
  NCommand: integer;
begin
  case Key of
    VK_CONTROL,
    VK_SHIFT:
      Exit;
    VK_MENU:
      begin
        Key:= 0; //fix mainform loosing focus after pressing Alt/Alt in completion form
        Exit;
      end;
  end;

  if (Key=VK_UP) and (Shift=[]) then
  begin
    if Listbox.ItemIndex>0 then
      Listbox.ItemIndex:= Listbox.ItemIndex-1
    else
    case CompletionOps.UpDownAtEdge of
      TATCompletionUpDownAtEdge.Wrap:
        Listbox.ItemIndex:= Listbox.ItemCount-1;
      TATCompletionUpDownAtEdge.CloseForm:
        Close;
    end;
    Key:= 0;
    exit
  end;

  if (Key=VK_DOWN) and (Shift=[]) then
  begin
    if Listbox.ItemIndex<Listbox.ItemCount-1 then
      Listbox.ItemIndex:= Listbox.ItemIndex+1
    else
    case CompletionOps.UpDownAtEdge of
      TATCompletionUpDownAtEdge.Wrap:
        Listbox.ItemIndex:= 0;
      TATCompletionUpDownAtEdge.CloseForm:
        Close;
    end;
    Key:= 0;
    exit
  end;

  if (Key=VK_PRIOR) and (Shift=[]) then
  begin
    Listbox.ItemIndex:= Max(0, Listbox.ItemIndex-Listbox.VisibleItems);
    Key:= 0;
    exit
  end;

  if (Key=VK_NEXT) and (Shift=[]) then
  begin
    Listbox.ItemIndex:= Min(Listbox.ItemCount-1, Listbox.ItemIndex+Listbox.VisibleItems);
    Key:= 0;
    exit
  end;

  //in many editors, Home/End move caret to edge of the line, w/o listbox navigation
  if (Key=VK_HOME) and (Shift=[]) then
  begin
    Close;
    Editor.DoCommand(cCommand_KeyHome, TATCommandInvoke.Hotkey);
    Key:= 0;
    exit;
  end;

  if (Key=VK_END) and (Shift=[]) then
  begin
    Close;
    Editor.DoCommand(cCommand_KeyEnd, TATCommandInvoke.Hotkey);
    Key:= 0;
    exit;
  end;

  if (Key=VK_ESCAPE) and (Shift=[]) then
  begin
    Close;
    Key:= 0;
    exit
  end;

  if (Key=VK_RETURN) and (Shift=[]) then
  begin
    if CompletionOps.CommitOnEnter then
      DoResult
    else
    begin
      Close;
      Editor.DoCommand(cCommand_KeyEnter, TATCommandInvoke.Hotkey);
    end;
    Key:= 0;
    exit
  end;

  if (Key=VK_TAB) and (Shift=[]) then
  begin
    if CompletionOps.CommitOnTab then
      DoResult
    else
    begin
      Close;
      Editor.DoCommand(cCommand_KeyTab, TATCommandInvoke.Hotkey);
    end;
    Key:= 0;
    exit
  end;

  if (Key=VK_LEFT) and (Shift=[]) then
  begin
    Editor.DoCommand(cCommand_KeyLeft, TATCommandInvoke.Hotkey);
    UpdateData(TATCompletionUpdateReason.CaretMoved);
    Key:= 0;
    exit
  end;

  if (Key=VK_RIGHT) and (Shift=[]) then
  begin
    Editor.DoCommand(cCommand_KeyRight, TATCommandInvoke.Hotkey);
    UpdateData(TATCompletionUpdateReason.CaretMoved);
    Key:= 0;
    exit
  end;

  if (Key=VK_DELETE) and (Shift=[]) then
  begin
    Editor.DoCommand(cCommand_KeyDelete, TATCommandInvoke.Hotkey);
    UpdateData(TATCompletionUpdateReason.CharDeletedRight);
    Key:= 0;
    exit
  end;

  if (Key=VK_BACK) and (Shift=[]) then
  begin
    Editor.DoCommand(cCommand_KeyBackspace, TATCommandInvoke.Hotkey);
    UpdateData(TATCompletionUpdateReason.CharDeletedLeft);
    Key:= 0;
    exit
  end;

  NShortCut:= KeyToShortCut(Key, Shift);
  if NShortCut=0 then exit;

  KeyHistory.Clear;
  NCommand:= Editor.Keymap.GetCommandFromShortcut(NShortcut, KeyHistory);
  case NCommand of
    0:
      exit;
    //some commands must be supported without closing the listbox
    cCommand_TextDeleteWordPrev, //Ctrl+BackSpace
    cCommand_TextDeleteWordNext: //Ctrl+Delete
      begin
        Editor.DoCommand(NCommand, TATCommandInvoke.Hotkey);
        UpdateData(TATCompletionUpdateReason.WordDeleted);
        Key:= 0;
        exit;
      end;

    //some commands must be supported which close the listbox
    cCommand_Undo,
    cCommand_Redo,

    cCommand_KeyLeft_Sel, //Shift+Left
    cCommand_KeyRight_Sel, //Shift+Right
    cCommand_KeyHome_Sel, //Shift+Home
    cCommand_KeyEnd_Sel, //Shift+End

    cCommand_GotoTextBegin,
    cCommand_GotoTextEnd,
    cCommand_GotoWordNext,
    cCommand_GotoWordPrev,
    cCommand_GotoWordEnd,
    cCommand_GotoWordNext_Simple,
    cCommand_GotoWordPrev_Simple,
    cCommand_GotoTextBegin_Sel,
    cCommand_GotoTextEnd_Sel,
    cCommand_GotoWordNext_Sel,
    cCommand_GotoWordPrev_Sel,
    cCommand_GotoWordEnd_Sel,
    cCommand_GotoWordNext_Simple_Sel,
    cCommand_GotoWordPrev_Simple_Sel,

    cCommand_Clipboard_Begin..cCommand_Clipboard_End:
      begin
        Close;
        Editor.DoCommand(NCommand, TATCommandInvoke.Hotkey);
        Key:= 0;
        exit;
      end;
  end;

  if (NCommand=CompletionOps.CommandForShitchTab) then
  begin
    Close;
    Editor.DoCommand(NCommand, TATCommandInvoke.Hotkey);
    Key:= 0;
    exit;
  end;
end;

procedure TFormATSynEditComplete.FormShow(Sender: TObject);
begin
  if (FSelectedIndex>=0) and (FSelectedIndex<Listbox.ItemCount) then
    Listbox.ItemIndex:= FSelectedIndex;
end;

procedure TFormATSynEditComplete.FormUTF8KeyPress(Sender: TObject;
  var UTF8Key: TUTF8Char);
var
  bCommitChar, bCloseChar: boolean;
begin
  inherited;

  //backsp
  if (UTF8Key=#8) then
  begin
    FEdit.DoCommand(cCommand_KeyBackspace, TATCommandInvoke.Hotkey);
    UpdateData(TATCompletionUpdateReason.CharDeletedLeft);
    UTF8Key:= '';
    exit;
  end;

  //skip control Ascii chars
  if Ord(UTF8Key[1])<32 then Exit;

  bCommitChar:= Pos(UTF8Key, CompletionOps.CommitChars)>0;
  bCloseChar:= Pos(UTF8Key, CompletionOps.CloseChars)>0;

  if bCommitChar then
    DoResult;

  FEdit.DoCommand(cCommand_TextInsert, TATCommandInvoke.Hotkey, UTF8Decode(UTF8Key));

  if bCommitChar or bCloseChar then
    Close
  else
    UpdateData(TATCompletionUpdateReason.CharTyped);

  UTF8Key:= '';
end;

procedure TFormATSynEditComplete.ListboxClick(Sender: TObject);
begin
  DoResult;
end;

function TFormATSynEditComplete.GetItemText(const AText: string; AIndex: integer): string;
var
  Sep: TATStringSeparator;
  i: integer;
begin
  if SBeginsWith(AText, CompletionSignatureHTML) then
  begin
    Sep.Init(AText, #9);
    Sep.GetItemStr(Result);
    SDeleteHtmlTags(Result);
  end
  else
  begin
    Sep.Init(AText, CompletionOps.ColumnsSep);
    for i:= 0 to AIndex do
      Sep.GetItemStr(Result);
  end;
end;

procedure TFormATSynEditComplete.GetResultText(out AText: string; out AWithBracket: boolean);
var
  N: integer;
  SDesc: string;
begin
  AText:= '';
  AWithBracket:= false;

  N:= Listbox.ItemIndex;
  if (N>=0) and (N<SList.Count) then
  begin
    AText:= GetItemText(SList[N], CompletionOps.IndexOfText);
    SDesc:= GetItemText(SList[N], CompletionOps.IndexOfDesc);

    AWithBracket:=
      CompletionOps.AppendOpeningBracket and
      SBeginsWith(SDesc, '(');
  end;
end;

procedure TFormATSynEditComplete.EditorOptionsSave;
begin
  if not FOldSaved then
  begin
    FOldSaved:= true;
    FOldCaretStopUnfocused:= Editor.OptCaretStopUnfocused;
    FOldDimUnfocusedBack:= Editor.OptDimUnfocusedBack;
    Editor.OptCaretStopUnfocused:= false;
    Editor.OptDimUnfocusedBack:= 0;
  end;
end;

procedure TFormATSynEditComplete.EditorOptionsRestore;
begin
  if Assigned(FEdit) then
  begin
    if FOldSaved then
    begin
      FOldSaved:= false;
      FEdit.OptCaretStopUnfocused:= FOldCaretStopUnfocused;
      FEdit.OptDimUnfocusedBack:= FOldDimUnfocusedBack;
    end;

    //make caret visible!
    FEdit.DoGotoCaret(TATCaretEdge.Top);
  end;
end;

procedure TFormATSynEditComplete.SetEditor(AValue: TATSynEdit);
begin
  //if FEdit=AValue then Exit; //don't Exit, we need to change the parent even if FEdit is the old one
  FEdit:= AValue;
  if Assigned(FEdit) then
    Parent:= GetParentForm(FEdit)
  else
    Parent:= nil;
end;

procedure _TextOut(C: TCanvas; X, Y: integer; const Text: string);
begin
  if SBeginsWith(Text, CompletionSignatureHTML) then
    CanvasTextOutHTML(C, X, Y, Copy(Text, Length(CompletionSignatureHTML)+1, MaxInt))
  else
  begin
    C.Brush.Style:= bsSolid;
    C.TextOut(X, Y, Text);
  end;
end;

function _TextWidth(C: TCanvas; const Text: string): integer;
begin
  if SBeginsWith(Text, CompletionSignatureHTML) then
    Result:= CanvasTextWidthHTML(C, Copy(Text, Length(CompletionSignatureHTML)+1, MaxInt))
  else
    Result:= C.TextWidth(Text);
end;

procedure TFormATSynEditComplete.ListboxDrawItem(Sender: TObject; C: TCanvas;
  AIndex: integer; const ARect: TRect);
var
  Sep: TATStringSeparator;
  SLongItem, SItem, SHint: string;
  NSize, i: integer;
begin
  if (AIndex<0) or (AIndex>=SList.Count) then exit;
  SLongItem:= SList[AIndex];

  if AIndex=Listbox.ItemIndex then
    C.Brush.Color:= ATFlatTheme.ColorBgListboxSel
  else
    C.Brush.Color:= ATFlatTheme.ColorBgListbox;
  C.FillRect(ARect);

  if CompletionOps.MonoFont then
  begin
    C.Font.Name:= ATFlatTheme.MonoFontName;
    C.Font.Size:= ATFlatTheme.DoScaleFont(ATFlatTheme.MonoFontSize);
  end
  else
  begin
    C.Font.Name:= ATFlatTheme.FontName;
    C.Font.Size:= ATFlatTheme.DoScaleFont(ATFlatTheme.FontSize);
  end;

  //alternate listbox: OnResult is set, then 3 columns, tab-separated:
  //paint column1 at left,
  //paint column2 at right
  if Assigned(FOnResult) then
  begin
    Sep.Init(SLongItem, #9);
    Sep.GetItemStr(SItem);
    Sep.GetItemStr(SHint);

    //text
    C.Font.Color:= ATFlatTheme.ColorFontListbox;
    _TextOut(C,
      ARect.Left+CompletionOps.TextIndentLeftCol,
      ARect.Top,
      SItem
      );

    //prefix
    C.Font.Color:= CompletionOps.ColorFontPrefix;
    _TextOut(C,
      ARect.Left+Listbox.ClientWidth-_TextWidth(C, SHint)-CompletionOps.TextIndentRightCol,
      ARect.Top,
      SHint+' ' //add space to overlap too long left columns
      );

    exit;
  end;

  //usual case, n columns, tab-char separates hint (in hint window)
  SHint:= '';
  if Pos(CompletionOps.HintSep, SLongItem)>0 then
  begin
    SSplitByChar(SLongItem, CompletionOps.HintSep, SItem, SHint);
    if CompletionOps.HintOnlyInTooltip then
      SLongItem:= SItem;
    SHint:= StringReplace(SHint, CompletionOps.HintMultiLineSep, #10, [rfReplaceAll]);
  end;

  if AIndex=Listbox.ItemIndex then
    if SHint<>'' then
      DoHintShow(SHint)
    else
      DoHintHide;

  NSize:= CompletionOps.TextIndentLeftCol;

  Sep.Init(SLongItem, CompletionOps.ColumnsSep);
  for i:= 0 to cCompletionColumnCount-1 do
  begin
    Sep.GetItemStr(SItem);

    if i=CompletionOps.IndexOfText then
      SItem:= SGetItem(SItem, CompletionOps.SuffixSep);

    if i=CompletionOps.IndexOfText then
      C.Font.Color:= ATFlatTheme.ColorFontListbox
    else
    if i=CompletionOps.IndexOfDesc then
      C.Font.Color:= CompletionOps.ColorFontParams
    else
      C.Font.Color:= CompletionOps.ColorFontPrefix;

    _TextOut(C,
      ARect.Left+NSize,
      ARect.Top,
      SItem
      );
    Inc(NSize, _TextWidth(C, SItem)+CompletionOps.TextIndent);
  end;
end;

procedure TFormATSynEditComplete.DoResult;
var
  Str: string;
  bWithBracket: boolean;
begin
  Str:= '';
  bWithBracket:= false;

  if Assigned(FOnResult) then
    FOnResult(Self, FSnippetId, Listbox.ItemIndex)
  else
  begin
    GetResultText(Str, bWithBracket);
    DoReplaceTo(Str, bWithBracket);

    if Assigned(FOnChoose) then
      FOnChoose(Self, Str, Listbox.ItemIndex);
  end;

  //for HTML: if inserted 'value=""' we must move caret lefter
  if SEndsWith(Str, '=""') then
    Editor.DoCommand(cCommand_KeyLeft, TATCommandInvoke.Internal);

  if SEndsWith(Str, CompletionOps.TrailingCharToShowAgain) then
  begin
    UpdateData(TATCompletionUpdateReason.ShowAgainByTrailingChar);
  end
  else
    Close;
end;

procedure TFormATSynEditComplete.UpdateListboxItemHeight;
var
  N: integer;
begin
  if CompletionOps.MonoFont then
  begin
    N:= CanvasFontSizeToPixels(ATFlatTheme.DoScaleFont(ATFlatTheme.MonoFontSize));
    N:= N * Max(96, Screen.PixelsPerInch) div 96;
    Listbox.ItemHeight:= N;
  end
  else
    Listbox.UpdateItemHeight;
end;

procedure TFormATSynEditComplete.UpdateData(AReason: TATCompletionUpdateReason);
var
  Caret: TATCaretItem;
  NewFormWidth, NewFormHeight, TempY: integer;
  NewFormPos: TPoint;
  PntText: TPoint;
  PntCoord: TATPoint;
  SListItem, SEdWord: string;
begin
  //caret left/right (or even up/down) moved out of the word? close.
  if AReason in [TATCompletionUpdateReason.CaretMoved,
                 TATCompletionUpdateReason.CharDeletedLeft,
                 TATCompletionUpdateReason.WordDeleted
                 ] then
    if not EditorSupportsCompletionAtCaret(Editor) then
    begin
      Close;
      exit;
    end;

  //CudaText #6267: set the form color only when it is not shown yet: setting
  //Color on every UpdateData call invalidates the whole form window each time
  if not Visible then
    Color:= ATFlatTheme.ColorBgListbox;

  SList.Clear;
  if Assigned(FOnGetProp) then
  begin
    FOnGetProp(Editor, SList, FCharsLeft, FCharsRight);
    if not CompletionOps.ReplaceOnRight then
      FCharsRight:= 0;
  end;

  Caret:= Editor.Carets[0];
  FUpdateForCaret.X:= Caret.PosX;
  FUpdateForCaret.Y:= Caret.PosY;

  if SList.Count=0 then
  begin
    if CompletionOps.ClosingTimerInverval>0 then
    begin
      //instead of 'Close' run the timer, to avoid hiding/showing when user presses Left/Right arrow in editor
      if FTimerClosing=nil then
      begin
        FTimerClosing:= TTimer.Create(Self);
        FTimerClosing.Interval:= CompletionOps.ClosingTimerInverval;
        FTimerClosing.OnTimer:= @TimerClosingTimer;
      end;
      FTimerClosing.Enabled:= false;
      FTimerClosing.Enabled:= true;
    end
    else
      Close;
    exit
  end;

  if Assigned(FTimerClosing) then
    FTimerClosing.Enabled:= false;

  if SList.Count=1 then
  begin
    if CompletionOps.CommitIfSingleItem then
    begin
      DoResult;
      exit
    end;

    SListItem:= GetItemText(SList[0], CompletionOps.IndexOfText);
    SEdWord:= UTF8Encode(EditorGetLefterWord(Editor));
    if SListItem=SEdWord then
    begin
      Close;
      exit;
    end;
  end;

  if CompletionOps.ListSort then
    SList.Sort;

  Listbox.VirtualItemCount:= SList.Count;
  Listbox.ItemIndex:= 0;
  Listbox.BorderSpacing.Around:= CompletionOps.BorderSize;
  Listbox.Invalidate;
  UpdateListboxItemHeight;

  PntText.X:= Max(0, Caret.PosX-FCharsLeft);
  PntText.Y:= Caret.PosY;
  PntCoord:= Editor.CaretPosToClientPos(PntText);
  Inc(PntCoord.Y, Editor.TextCharSize.Y);

  NewFormPos:= Editor.ClientToScreen(Point(integer(PntCoord.X), integer(PntCoord.Y)));
  NewFormPos:= Parent.ScreenToClient(NewFormPos);

  NewFormWidth:= Min(CompletionOps.FormWidth, Parent.ClientWidth);
  NewFormHeight:= Min(CompletionOps.FormMaxVisibleItems, Listbox.ItemCount)*Listbox.ItemHeight + 2*Listbox.BorderSpacing.Around + 1;

  {
  No-shrink rule. When the form is already visible and the
  filtered list count decreases (the common case as the user types more
  letters and the list narrows), don't shrink the form height.  This is
  the single most effective flicker fix on native Windows: if the form
  never shrinks, there is never an "uncovered area" on the parent that
  would need repainting.
  }
  if Visible and (NewFormHeight < Height) then
    NewFormHeight:= Height;

  //check that form fits on the bottom
  if NewFormPos.Y+NewFormHeight>= Parent.ClientHeight then
  begin
    TempY:= NewFormPos.Y-Editor.TextCharSize.Y-NewFormHeight;
    if TempY>=0 then
      NewFormPos.Y:= TempY
    else
      NewFormHeight:= Parent.ClientHeight-NewFormPos.Y;
  end;

  EditorOptionsSave;

  //check that form fits on the right
  NewFormPos.X:= Max(0, Min(NewFormPos.X, Parent.ClientWidth-NewFormWidth));

  if Application.MainForm.FormStyle in [fsStayOnTop, fsSystemStayOnTop] then
    FormStyle:= Application.MainForm.FormStyle;

  //CudaText #6267: skip the window move/resize entirely when the form is already
  //visible and its geometry is not changing: every SetWindowPos call on Windows
  //can trigger repaint of the parent window's regions and sibling custom-drawn
  //controls (themed scrollbar, sidebar), even with SWP_NOREDRAW/SWP_NOCOPYBITS
  if (not Visible) or
    (NewFormPos.X<>Left) or (NewFormPos.Y<>Top) or
    (NewFormWidth<>Width) or (NewFormHeight<>Height) then
  begin
    {$ifdef windows}
    //on Windows, SetBounds makes flicker of CudaText form's toolbar/sidebar and editor's scrollbar
    //
    // SWP_ flags analysis (Alexey's current set works on Wine, not on native Windows):
    //   SWP_DEFERERASE     - defers erasing the parent's uncovered background.
    //   SWP_NOOWNERZORDER  - don't change Z order.
    //   SWP_NOREDRAW       - don't repaint uncovered areas of the parent.
    //   SWP_NOZORDER       - don't change Z order (redundant with NOOWNERZORDER).
    //   SWP_NOACTIVATE     - don't activate the window.
    //
    // On native Windows, SWP_NOREDRAW alone is NOT enough to prevent the
    // parent's child controls (toolbar, sidebar, statusbar) from repainting.
    // The reason: those child controls have their own window handles and
    // independent update regions.  When the completion form moves/resizes,
    // Windows invalidates the parent AND sends WM_PAINT to child windows
    // whose update regions intersect the uncovered area.
    //
    // The fix combines two approaches:
    // 1. The no-shrink rule above (idea #3) eliminates the "uncovered area"
    //    in the common case.  When the form doesn't shrink, there is no
    //    uncovered area, so SWP_NOREDRAW has nothing to suppress.
    // 2. Add SWP_NOCOPYBITS: tells Windows NOT to copy bits of the parent
    //    that were uncovered by the move.  Without this flag, Windows
    //    copies bits from the parent (which can cause flicker if the parent's
    //    child controls are in the copied region).  With SWP_NOCOPYBITS,
    //    Windows doesn't copy -- it just leaves the existing pixels.
    //
    // SWP_NOCOPYBITS + SWP_NOREDRAW together: don't copy bits, don't repaint.
    // The parent's existing pixels stay as-is.  Combined with the no-shrink
    // rule, this eliminates the parent repaint cascade entirely.
    LCLIntf.SetWindowPos(Self.Handle, 0,
      NewFormPos.X,
      NewFormPos.Y,
      NewFormWidth,
      NewFormHeight,
      SWP_DEFERERASE {important on Alexey's test on Wine}
        or SWP_NOOWNERZORDER
        or SWP_NOREDRAW
        or SWP_NOZORDER
        or SWP_NOACTIVATE
        or SWP_NOCOPYBITS {prevents bit-copy flicker on native Windows}
      );
    {$else}
    SetBounds(NewFormPos.X, NewFormPos.Y, NewFormWidth, NewFormHeight);
    {$endif}
  end;

  if not Visible then
    Visible:= true; //method Show is more heavyweight
end;


procedure EditorGetCurrentWord(Ed: TATSynEdit;
  APosX, APosY: integer;
  const ANonWordChars: UnicodeString;
  out AWord: UnicodeString;
  out ACharsLeft, ACharsRight: integer);
var
  str: atString;
  n: integer;
begin
  AWord:= '';
  ACharsLeft:= 0;
  ACharsRight:= 0;

  if not Ed.Strings.IsIndexValid(APosY) then exit;
  str:= Ed.Strings.Lines[APosY];

  n:= APosX;
  if (n>Length(str)) then exit;

  while (n>0) and (IsCharWord(str[n], ANonWordChars)) do
  begin
    AWord:= str[n]+AWord;
    Dec(n);
    Inc(ACharsLeft);
  end;

  n:= APosX;
  while (n<Length(str)) and (IsCharWord(str[n+1], ANonWordChars)) do
  begin
    Inc(n);
    Inc(ACharsRight);
  end;
end;

procedure TFormATSynEditComplete.DoHintShow(const AHint: string);
var
  P: TPoint;
  R: TRect;
begin
  if FLastHint=AHint then exit;
  FLastHint:= AHint;

  if FHintWnd.Visible then
  begin
    FHintWnd.Caption:= AHint;
    FHintWnd.Repaint;
  end
  else
  begin
    R:= FHintWnd.CalcHintRect(CompletionOps.HintWidth, AHint, nil);
    P:= ClientToScreen(Point(Width, 0));
    OffsetRect(R, P.X, P.Y);

    FHintWnd.ActivateHint(R, AHint);
    FHintWnd.Invalidate; //for Win
    //Editor.Invalidate; //for Win //line commented 2026.08 because it works for user anyway
  end;
end;

procedure TFormATSynEditComplete.DoHintHide;
begin
  FLastHint:= '';
  if Assigned(FHintWnd) then
    FHintWnd.Hide;
end;

procedure TFormATSynEditComplete.TimerClosingTimer(Sender: TObject);
begin
  FTimerClosing.Enabled:= false;
  TimerUpdater.Enabled:= false;
  Close;
end;

procedure TFormATSynEditComplete.TimerUpdaterTimer(Sender: TObject);
{
this timer is needed very much. if user types fast + CudaText autocompletion auto-show works.
on typing 2-3 chars _fast_, form can be shown at the moment of only 1st char typed.
form must detect that additional chars were typed.
}
var
  Caret: TATCaretItem;
  NewPos: TPoint;
begin
  if not Visible then exit;
  if Editor.Carets.Count=0 then exit;

  Caret:= Editor.Carets[0];
  NewPos.X:= Caret.PosX;
  NewPos.Y:= Caret.PosY;
  if NewPos<>FUpdateForCaret then
    UpdateData(TATCompletionUpdateReason.ShowAgainByTimer);
end;



initialization

  FillChar(CompletionOps, SizeOf(CompletionOps), 0);
  with CompletionOps do
  begin
    MonoFont:= true;
    CommitIfSingleItem:= false;
    ColorFontPrefix:= clPurple;
    ColorFontParams:= clGray;
    CommitChars:= ' .,;''"';
    CommitOnEnter:= true;
    CommitOnTab:= true;
    CloseChars:= '<>()[]{}=';
    IndexOfText:= 1;
    IndexOfDesc:= 2;
    ColumnsSep:= '|';
    HintSep:= #9;
    HintMultiLineSep:= #2;
    HintOnlyInTooltip:= true;
    SuffixSep:= #1;
    AppendOpeningBracket:= true;
    TrailingCharToShowAgain:= '/';
    ListSort:= false;
    UpDownAtEdge:= TATCompletionUpDownAtEdge.Wrap;
    BorderSize:= 4;
    FormWidth:= 500;
    FormMaxVisibleItems:= 12;
    HintWidth:= 400;
    TextIndentLeftCol:= 3;
    TextIndentRightCol:= 3;
    TextIndent:= 8;
    ClosingTimerInverval:= 300;
    ReplaceOnRight:= true;
    ShortcutForAutocomplete:= 0;
    SymbolsAllowedBeforeCaret:= '.:>';
      //dot is must have: id.id
      //support :: from C++
      //support -> from C++
      //quotes are for Codeium plugin which can suggest string constants
  end;

finalization

  if Assigned(FormAutoCompletion) then
    FormAutoCompletion.Free;

end.

