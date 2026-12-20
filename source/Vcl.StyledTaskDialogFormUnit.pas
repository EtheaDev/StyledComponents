{******************************************************************************}
{                                                                              }
{  StyledTaskDialogForm: a Task Dialog Form with StyleButtons                  }
{                                                                              }
{  Copyright (c) 2022-2026 (Ethea S.r.l.)                                      }
{  Author: Carlo Barazzetta                                                    }
{  Contributors:                                                               }
{                                                                              }
{  https://github.com/EtheaDev/StyledComponents                                }
{                                                                              }
{******************************************************************************}
{                                                                              }
{  Licensed under the Apache License, Version 2.0 (the "License");             }
{  you may not use this file except in compliance with the License.            }
{  You may obtain a copy of the License at                                     }
{                                                                              }
{      http://www.apache.org/licenses/LICENSE-2.0                              }
{                                                                              }
{  Unless required by applicable law or agreed to in writing, software         }
{  distributed under the License is distributed on an "AS IS" BASIS,           }
{  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.    }
{  See the License for the specific language governing permissions and         }
{  limitations under the License.                                              }
{                                                                              }
{******************************************************************************}
unit Vcl.StyledTaskDialogFormUnit;

interface

{$INCLUDE StyledComponents.inc}
{$WARN SYMBOL_PLATFORM OFF}
uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.Variants,
  System.Classes,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.ComCtrls,
  Vcl.Forms,
  Vcl.Dialogs,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.ImgList,
  System.UITypes,
  Vcl.StyledButton,
  Vcl.StyledTaskDialog,
  Vcl.StandardButtonStyles,
  Vcl.BootstrapButtonStyles,
  Vcl.AngularButtonStyles,
  Vcl.ButtonStylesAttributes,
  Vcl.ColorButtonStyles,
  Vcl.ButtonGroup;

type
  /// <summary>Default implementation of ITaskDialogLauncher interface</summary>
  /// <remarks>Handles the execution and display of styled task dialogs</remarks>
  TTaskDialogLauncherHandler = class(TInterfacedObject, ITaskDialogLauncher)
    /// <summary>Executes and displays the task dialog</summary>
    /// <param name="ParentWnd">Handle to the parent window</param>
    /// <param name="ADialogType">The type of dialog to display</param>
    /// <param name="ATaskDialog">The TStyledTaskDialog instance</param>
    /// <param name="ADialogBtnFamily">The button style family</param>
    /// <returns>True if dialog was executed successfully</returns>
    function DoExecute(ParentWnd: HWND;
      const ADialogType: TMsgDlgType;
      const ATaskDialog: TStyledTaskDialog;
      const ADialogBtnFamily: TStyledButtonFamily): Boolean;
  end;

  /// <summary>
  ///  TLinkLabel for the texts of the dialog: the "&" is shown as it is (LWS_NOPREFIX), as in the
  ///  native task dialog, instead of marking the next character as an accelerator
  /// </summary>
  TStyledDialogLinkLabel = class(TLinkLabel)
  protected
    procedure CreateParams(var Params: TCreateParams); override;
  end;

  /// <summary>Base form class for styled task dialogs</summary>
  /// <remarks>
  ///   TStyledTaskDialogForm is the visual form that displays styled task dialogs.
  ///   It contains all the UI elements including buttons, icons, text labels,
  ///   progress bars, radio buttons, and more. Inherit from this class to create
  ///   custom dialog forms with different visual appearances.
  /// </remarks>
  TStyledTaskDialogForm = class(TForm)
    FooterPanel: TPanel;
    ButtonsPanel: TPanel;
    ExpandedPanel: TPanel;
    VerificationPanel: TPanel;
    CommandLinksPanel: TPanel;
    CenterPanel: TPanel;
    ImagePanel: TPanel;
    FooterIconPanel: TPanel;
    IconContainer: TPanel;
    RadioGroupPanel: TPanel;
    MessageScrollBox: TScrollBox;
    TitleLabel: TLabel;
    TextLabel: TStyledDialogLinkLabel;
    AutoSizeLabel: TLabel;
    YesButton: TStyledButton;
    NoButton: TStyledButton;
    OKButton: TStyledButton;
    CancelButton: TStyledButton;
    AbortButton: TStyledButton;
    RetryButton: TStyledButton;
    IgnoreButton: TStyledButton;
    AllButton: TStyledButton;
    NoToAllButton: TStyledButton;
    YesToAllButton: TStyledButton;
    HelpButton: TStyledButton;
    CloseButton: TStyledButton;
    FooterTextLabel: TStyledDialogLinkLabel;
    VerificationCheckBox: TCheckBox;
    ExpandButton: TStyledButton;
    ExpandLabel: TLabel;
    ProgressBarPanel: TPanel;
    InternalProgressBar: TProgressBar;
    procedure FormCreate(Sender: TObject);
    procedure ButtonClick(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormShow(Sender: TObject);
    procedure TextLabelLinkClick(Sender: TObject; const Link: string;
      LinkType: TSysLinkType);
    procedure FormDestroy(Sender: TObject);
    procedure HelpButtonClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure VerificationCheckBoxClick(Sender: TObject);
    procedure RadioButtonClick(Sender: TObject);
    procedure ExpandButtonClick(Sender: TObject);
  private
    FFocusedButton: TStyledButton;
    FCustomIcons: TStyledDialogIcons;
    FTaskDialog: TCustomTaskDialog;
    FDialogType: TMsgDlgType;
    FButtonsWidth: Integer;
    FButtonsHeight: Integer;
    FDialogBtnFamily: TStyledButtonFamily;
    //Form that launched the dialog: reference for the position, NOT the popup parent
    //(it can be destroyed while the dialog is modal)
    FReferenceForm: TCustomForm;
    //Position requested by the dialog (screen or owner centering): the VCL one is
    //replaced by CenterOverReferenceForm, so Position itself stays poDesigned
    FDesiredPosition: TPosition;
    FDialogBtnDrawType: TStyledButtonDrawType;
    FDialogBtnRadius: Integer;
    FDialogBtnRoundedCorners: TRoundedCorners;
    FDialogBtnShadowSize: Integer;
    FDialogBtnBorderWidth: Integer;
    FCommonButtons: TTaskDialogCommonButtons;
    FDefaultButton: TTaskDialogCommonButton;
    FUseMessageDefaultButton: Boolean;
    FMessageDefaultButton: TMsgDlgBtn;
    FButtons: TTaskDialogButtons;
    FFooterIcon: TTaskDialogIcon;
    FCustomMainIcon: TIcon;
    FCustomFooterIcon: TIcon;
    FMainIcon: TTaskDialogIcon;
    FOnTimer: TTaskDlgTimerEvent;
    FRadioButtons: TTaskDialogButtons;
    FAutoClick: Boolean;
    FAutoClickDelay: Integer;
    FTextBlink: Boolean;
    FTextBlinkColor: TColor;
    FTextBlinkInterval: Integer;
    FTextBlinkLinks: Boolean;
    FTextBlinkOn: Boolean;
    FTextBlinkTimer: TTimer;
    FTextLabelWndProc: TWndMethod;
    FRadioButton: TTaskDialogRadioButtonItem;
    FProgressBar: TTaskDialogProgressBar;
    FFlags: TTaskDialogFlags;
    FExpandButtonCaption: string;
    FText: string;
    FExpandedText: string;
    FTaskDialogExpanded: TNotifyEvent;
    FTimer: TTimer;
    FTickCount: Cardinal;
    FMainIconSize: Integer;
    FAnimationLoop: Boolean;
    FAnimationInverse: Boolean;
    //procedure GetIconNameAndIndex(ATaskDialog: TMsgDlgType;
    //  out AImageName: string; out AImageIndex: Integer); overload;
    procedure TaskDialogExpanded(Sender: TObject);
    procedure GetIconNameAndIndex(ATaskDialogIcon: TTaskDialogIcon;
      out AImageName: string; out AImageIndex: Integer); overload;
    procedure ShowDialogForm;
    procedure SetHelpContext(const AValue: Integer);
    function GetHelpContext: Integer;
    function GetText: string;
    function GetTitle: string;
    procedure SetText(const AValue: string);
    procedure SetTitle(const AValue: string);
    procedure AdjustHeight;
    procedure AdjustWidth;
    procedure AdjustControlsTopPos;
    procedure AdjustButtonsCaption;
    procedure StartTextBlink;
    procedure StopTextBlink;
    procedure SetTextBlinkPhase(const AOn: Boolean);
    procedure SetTextBlinkLinksColours(const AOn: Boolean);
    procedure TextBlinkTimerEvent(Sender: TObject);
    procedure TextLabelWndProc(var Message: TMessage);
    procedure SetButtons(const AValue: TTaskDialogButtons);
    procedure PlayMessageDlgSound;
    procedure FocusDefaultButton;
    procedure LoadDialogImage;
    procedure SetFooterText(const AValue: string);
    function GetFooterText: string;
    procedure SetVerificationText(const AValue: string);
    procedure SetExpandedText(const AValue: string);
    function GetVerificationText: string;
    function GetFocusedButton: TStyledButton;
    procedure CollectOrderedButtons(const AButtons: TList);
    procedure CopyContentToClipboard;
    procedure InitDlgButtonsWithFamily(const AFamily: TStyledButtonFamily);
    procedure UpdateButtonsVisibility;
    procedure UpdateButtonsSize;
    procedure UpdateButtonsStyle;
    procedure SetFooterIcon(const AValue: TTaskDialogIcon);
    procedure SetCustomMainIcon(const AValue: TIcon);
    procedure SetCustomFooterIcon(const AValue: TIcon);
    procedure SetMainIcon(const AValue: TTaskDialogIcon);
    procedure AddCustomButtons(const AButtons: TTaskDialogButtons);
    procedure SetMainIconSize(const AValue: Integer);
    procedure SetRadioButtons(const AValue: TTaskDialogButtons);
    function UsingCommandLinks: Boolean;
    procedure SetFlags(const AValue: TTaskDialogFlags);
    procedure SetExpandButtonCaption(const Value: string);
    function GetExpanded: Boolean;
    procedure CalcMessageText(const AExpanded: Boolean);
    procedure SetProgressBar(const AValue: TTaskDialogProgressBar);
    procedure SetReferenceForm(const AValue: TCustomForm);
    procedure CenterOverReferenceForm;
    function GetDialogBtnFamily: TStyledButtonFamily;
    procedure SetDialogBtnFamily(const AValue: TStyledButtonFamily);
  protected
    procedure WndProc(var Message: TMessage); override;
    procedure TimerEvent(Sender: TObject);
    /// <summary>Window the dialog is positioned relative to (popup parent,
    /// else active form, else the application window)</summary>
    function GetReferenceWnd: HWND; virtual;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  	function GetScaleFactor: Single; virtual;
    class function CanUseAnimations: Boolean; virtual; abstract;
    function GetButtonsHeight: Integer; virtual;
    function GetButtonsWidth: Integer; virtual;
    procedure SetButtonsHeight(const AValue: Integer); virtual;
    procedure SetButtonsWidth(const AValue: Integer); virtual;
    function TaskDialogIconToImageIndex(const ATaskDialogIcon: TTaskDialogIcon): Integer;
    function TaskDialogIconToImageName(const ATaskDialogIcon: TTaskDialogIcon): string;
    procedure Loaded; override;
    procedure LoadImage(const AImageIndex: TImageIndex;
      AImageName: string); virtual; abstract;
    procedure LoadCustomMainIcon(const AIcon: TIcon;
      const ATaskDialogIcon: TTaskDialogIcon); virtual;
    procedure LoadCustomFooterIcon(const AIcon: TIcon;
      const ATaskDialogIcon: TTaskDialogIcon); virtual;
    procedure DefaultDialogSize(out AClientWidth, AClientHeight, AImageSize: Integer); virtual;
    function GetDefaultButton(const ADefaultButton: TTaskDialogCommonButton): TStyledButton; virtual;
    property TaskDialog: TCustomTaskDialog read FTaskDialog;
  public
    /// <summary>Converts a modal result to a task dialog common button</summary>
    /// <param name="AModalResult">The modal result to convert</param>
    /// <param name="ACommonButton">Output: the corresponding common button</param>
    /// <returns>True if conversion was successful</returns>
    function ModalResultToCommonButton(const AModalResult: TModalResult;
      out ACommonButton: TTaskDialogCommonButton): Boolean;
    /// <summary>Finds a button by its modal result value</summary>
    /// <param name="AModalResult">The modal result to search for</param>
    /// <returns>The TStyledButton with the specified modal result, or nil</returns>
    function FindButton(const AModalResult: TModalResult): TStyledButton;
    /// <summary>Sets the font for all dialog elements</summary>
    /// <param name="AFont">The font to apply</param>
    procedure SetDialogFont(const AFont: TFont); virtual;
    /// <summary>Creates a new instance of the dialog form</summary>
    /// <param name="AOwner">The component owner</param>
    constructor Create(AOwner: TComponent); override;
    /// <summary>Destroys the dialog form instance</summary>
    destructor Destroy; override;
    /// <summary>Sets the screen position of the dialog</summary>
    /// <param name="X">X coordinate in screen pixels</param>
    /// <param name="Y">Y coordinate in screen pixels</param>
    procedure SetPosition(const X, Y: Integer); virtual;
    /// <summary>Enables automatic button click after a delay</summary>
    property AutoClick: Boolean read FAutoClick write FAutoClick default False;
    /// <summary>Delay in milliseconds before auto-clicking the default button</summary>
    property AutoClickDelay: Integer read FAutoClickDelay write FAutoClickDelay default DEFAULT_AUTOCLICK_DELAY;
    /// <summary>Width of dialog buttons in pixels</summary>
    property ButtonsWidth: Integer read GetButtonsWidth write SetButtonsWidth;
    /// <summary>Height of dialog buttons in pixels</summary>
    property ButtonsHeight: Integer read GetButtonsHeight write SetButtonsHeight;
    /// <summary>Collection of custom buttons for the dialog</summary>
    property Buttons: TTaskDialogButtons read FButtons write SetButtons;
    /// <summary>Collection of radio buttons for the dialog</summary>
    property RadioButtons: TTaskDialogButtons read FRadioButtons write SetRadioButtons;
    /// <summary>Standard common buttons to display (Ok, Cancel, Yes, No, etc.)</summary>
    property CommonButtons: TTaskDialogCommonButtons read FCommonButtons write FCommonButtons default [tcbOk, tcbCancel];
    /// <summary>The StyleFamily attribute for Dialog Buttons</summary>
    property DialogBtnFamily: TStyledButtonFamily read GetDialogBtnFamily write SetDialogBtnFamily;
    /// <summary>The default button that receives focus</summary>
    property DefaultButton: TTaskDialogCommonButton read FDefaultButton write FDefaultButton default TTaskDialogCommonButton.tcbOk;
    /// <summary>Default button when using message dialog style</summary>
    property MessageDefaultButton: TMsgDlgBtn read FMessageDefaultButton write FMessageDefaultButton default TMsgDlgBtn.mbOK;
    /// <summary>Caption for the expand/collapse button</summary>
    property ExpandButtonCaption: string read FExpandButtonCaption write SetExpandButtonCaption;
    /// <summary>Returns True if the expandable content is currently shown</summary>
    property Expanded: Boolean read GetExpanded;
    /// <summary>Additional text shown when dialog is expanded</summary>
    property ExpandedText: string read FExpandedText write SetExpandedText;
    /// <summary>Progress bar settings for the dialog</summary>
    property ProgressBar: TTaskDialogProgressBar read FProgressBar write SetProgressBar;
(*
    property URL: string read FURL;
*)
    /// <summary>Dialog behavior flags</summary>
    property Flags: TTaskDialogFlags read FFlags write SetFlags default [tfAllowDialogCancellation];
    /// <summary>Main icon displayed in the dialog (tdiWarning, tdiError, tdiInformation, etc.)</summary>
    property MainIcon: TTaskDialogIcon read FMainIcon write SetMainIcon default tdiInformation;
    /// <summary>Custom icon to display instead of standard icons</summary>
    property CustomMainIcon: TIcon read FCustomMainIcon write SetCustomMainIcon;
    /// <summary>Size of the main icon in pixels</summary>
    property MainIconSize: Integer read FMainIconSize write SetMainIconSize default DEFAULT_MAIN_ICON_SIZE;
    /// <summary>Custom icon for the footer area</summary>
    property CustomFooterIcon: TIcon read FCustomFooterIcon write SetCustomFooterIcon;
    /// <summary>Standard icon displayed in the footer</summary>
    property FooterIcon: TTaskDialogIcon read FFooterIcon write SetFooterIcon default tdiNone;
    /// <summary>Text displayed in the footer area</summary>
    property FooterText: string read GetFooterText write SetFooterText;
    /// <summary>Text for the verification checkbox</summary>
    property VerificationText: string read GetVerificationText write SetVerificationText;
    /// <summary>Help context ID for F1 help</summary>
    property HelpContext: Integer read GetHelpContext write SetHelpContext default 0;
    /// <summary>The currently selected radio button item</summary>
    property RadioButton: TTaskDialogRadioButtonItem read FRadioButton;
    /// <summary>The main message text displayed in the dialog</summary>
    property TextMessage: string read GetText write SetText;
    /// <summary>The title/instruction text displayed at the top</summary>
    property TitleMessage: string read GetTitle write SetTitle;
    /// <summary>Timer event fired periodically while dialog is shown</summary>
    property OnTimer: TTaskDlgTimerEvent read FOnTimer write FOnTimer;
    /// <summary>When True, loops the icon animation continuously (requires Skia4Delphi)</summary>
    property AnimationLoop: Boolean read FAnimationLoop write FAnimationLoop;
    /// <summary>When True, plays the icon animation in reverse (requires Skia4Delphi)</summary>
    property AnimationInverse: Boolean read FAnimationInverse write FAnimationInverse;
  end;

  /// <summary>Class reference type for TStyledTaskDialogForm descendants</summary>
  TStyledTaskDialogFormClass = class of TStyledTaskDialogForm;

/// <summary>Activates or deactivates use of styled task dialogs</summary>
/// <param name="AActivate">True to use styled dialogs, False to use standard Windows dialogs</param>
procedure UseStyledDialogForm(const AActivate: Boolean);

/// <summary>Registers a custom styled task dialog form class</summary>
/// <param name="AFormClass">The form class to register (must inherit from TStyledTaskDialogForm)</param>
/// <remarks>Use this to register custom dialog forms or animated dialog forms</remarks>
procedure RegisterTaskDialogFormClass(AFormClass: TStyledTaskDialogFormClass);

/// <summary>Unregisters a previously registered task dialog form class</summary>
/// <param name="AFormClass">The form class to unregister</param>
procedure UnRegisterTaskDialogFormClass(AFormClass: TStyledTaskDialogFormClass);

/// <summary>Returns True if an animated task dialog form is registered</summary>
/// <returns>True if an animated form class (with Skia4Delphi support) is registered</returns>
function AnimatedTaskDialogFormRegistered: Boolean;

/// <summary>The text of a dialog as it is shown: a "&" is literal, as in the native task dialog</summary>
/// <remarks>
///   The labels of the dialog do not process the "&" as the mark of an accelerator. A caller that
///   doubled it (the way it had to be with the old behaviour) still gets one: "&&" is shown as "&".
///   The address of a link (the attributes of the "&lt;a&gt;" tag) is not changed.
/// </remarks>
function LiteralDialogText(const AText: string): string;

implementation

{$R *.dfm}

uses
  System.Math
  , Vcl.Themes
  , System.HelpIntfs
  , Winapi.ShellAPI
  , Winapi.CommCtrl
  , Winapi.MultiMon
  , Vcl.StyledCmpMessages
  , System.Typinfo
  , Vcl.Clipbrd
  , Vcl.Menus
  ;

var
  _DialogLauncher: ITaskDialogLauncher;
  _AnimatedTaskDialogFormClass: TStyledTaskDialogFormClass;
  _TaskDialogFormClass: TStyledTaskDialogFormClass;
  _DlgButtonClasses: TButtonClasses;
  _DialogPosition: Vcl.Forms.TPosition;

function LiteralDialogText(const AText: string): string;
var
  I, LLength: Integer;
  LInTag: Boolean;

  //"<a" or "</a" (a link): its attributes, the address, are not text to show
  function StartsLinkTag(const AIndex: Integer): Boolean;
  begin
    Result := (AText[AIndex] = '<') and (AIndex < LLength) and
      ((UpCase(AText[AIndex + 1]) = 'A') or
       ((AText[AIndex + 1] = '/') and (AIndex + 1 < LLength) and (UpCase(AText[AIndex + 2]) = 'A')));
  end;

begin
  LLength := Length(AText);
  Result := '';
  LInTag := False;
  I := 1;
  while I <= LLength do
  begin
    if LInTag then
    begin
      if AText[I] = '>' then
        LInTag := False;
      Result := Result + AText[I];
    end
    else if StartsLinkTag(I) then
    begin
      LInTag := True;
      Result := Result + AText[I];
    end
    else if (AText[I] = '&') and (I < LLength) and (AText[I + 1] = '&') then
    begin
      //a doubled "&" is one "&" (the way a caller wrote it when it was an accelerator mark)
      Result := Result + '&';
      Inc(I);
    end
    else
      Result := Result + AText[I];
    Inc(I);
  end;
end;

procedure TStyledDialogLinkLabel.CreateParams(var Params: TCreateParams);
begin
  inherited CreateParams(Params);
  //The "&" is a character like the others, not the mark of an accelerator
  //the same condition of TCustomLinkLabel: a SysLink with themes, a STATIC without
  {$IFDEF D10_4+}
  if StyleServices(Self).Available then
  {$ELSE}
  if StyleServices.Available then
  {$ENDIF}
    Params.Style := Params.Style or LWS_NOPREFIX
  else
    Params.Style := Params.Style or SS_NOPREFIX;
end;

function AnimatedTaskDialogFormRegistered: Boolean;
begin
  Result := Assigned(_AnimatedTaskDialogFormClass);
end;

procedure UnRegisterTaskDialogFormClass(
  AFormClass: TStyledTaskDialogFormClass);
begin
  if AFormClass = _AnimatedTaskDialogFormClass then
    _AnimatedTaskDialogFormClass := nil;
  if AFormClass = _TaskDialogFormClass then
    _TaskDialogFormClass := nil;
  //Drop the shared launcher only when no form class remains registered:
  //unregistering one form (e.g. the animated one to fall back to the standard
  //form) must not destroy the launcher the other form still needs.
  if not Assigned(_AnimatedTaskDialogFormClass) and
     not Assigned(_TaskDialogFormClass) then
    _DialogLauncher := nil;
end;

procedure RegisterTaskDialogFormClass(
  AFormClass: TStyledTaskDialogFormClass);
begin
  //Create handler for execute custom TaskDialog Form
  _DialogLauncher := TTaskDialogLauncherHandler.Create;
  if AFormClass.CanUseAnimations then
    _AnimatedTaskDialogFormClass := AFormClass
  else
    _TaskDialogFormClass := AFormClass;
  UseStyledDialogForm(True);
end;

procedure UseStyledDialogForm(const AActivate: Boolean);
begin
  if AActivate then
    RegisterCustomExecute(_DialogLauncher)
  else
    UnregisterCustomExecute;
end;

{ TStyledTaskDialogForm }

procedure TStyledTaskDialogForm.SetRadioButtons(const AValue: TTaskDialogButtons);
var
  I: Integer;
  LTaskDialogRadioButtonItem: TTaskDialogRadioButtonItem;
  LRadioButton, LLastButton, LFirstButton: TRadioButton;
  LHeight: Integer;
  LDefaultAssigned: Boolean;
begin
  LHeight := RadioGroupPanel.Height;
  FRadioButtons := AValue;
  LLastButton := nil;
  LFirstButton := nil;
  LDefaultAssigned := False;
  for I := 0 to FRadioButtons.Count -1 do
  begin
    LTaskDialogRadioButtonItem := FRadioButtons[I] as TTaskDialogRadioButtonItem;
    LRadioButton := TRadioButton.Create(Self);
    if I = 0 then
      LFirstButton := LRadioButton;
    LRadioButton.Tag := 100+I;
    LRadioButton.Caption := LTaskDialogRadioButtonItem.Caption;
    LRadioButton.Parent := RadioGroupPanel;
    LRadioButton.Align := alTop;
    LRadioButton.Height := LHeight;
    if Assigned(LLastButton) then
      LRadioButton.Top := LLastButton.Top + LLastButton.Height;
    LRadioButton.OnClick := RadioButtonClick;
    if LTaskDialogRadioButtonItem.Default then
    begin
      LRadioButton.Checked := True;
      LDefaultAssigned := True;
    end;
    RadioGroupPanel.Visible := True;
    RadioGroupPanel.Height := LHeight * (I+1);
    LLastButton := LRadioButton;
  end;
  if (FRadioButtons.Count > 0) then
  begin
    RadioGroupPanel.Height := RadioGroupPanel.Height + (LHeight div 3);
    if not LDefaultAssigned then
      LFirstButton.Checked := True;
  end;
end;

procedure TStyledTaskDialogForm.SetButtons(const AValue: TTaskDialogButtons);
var
  I: Integer;
  LTaskDialogButtonItem: TTaskDialogBaseButtonItem;
  LStyledButton: TStyledButton;
begin
  FButtons := AValue;
  for I := FButtons.Count -1 downto 0 do
  begin
    LTaskDialogButtonItem := FButtons[I];
    if Assigned(LTaskDialogButtonItem) then
    begin
      case LTaskDialogButtonItem.ModalResult of
        mrYes: LStyledButton := YesButton;
        mrNo: LStyledButton := NoButton;
        mrOk: LStyledButton := OKButton;
        mrCancel: LStyledButton := CancelButton;
        mrAbort: LStyledButton := AbortButton;
        mrRetry: LStyledButton := RetryButton;
        mrIgnore: LStyledButton := IgnoreButton;
        mrAll: LStyledButton := AllButton;
        mrNoToAll: LStyledButton := NoToAllButton;
        mrYesToAll: LStyledButton := YesToAllButton;
        mrClose: LStyledButton := CloseButton;
        mrHelp: LStyledButton := HelpButton;
      else
        begin
          LStyledButton := nil;
        end;
      end;
      if Assigned(LStyledButton) then
      begin
        TabOrder := LStyledButton.TabOrder -1;
        if LTaskDialogButtonItem.Default then
          FFocusedButton := LStyledButton;
      end;
    end;
  end;
end;

procedure TStyledTaskDialogForm.SetButtonsHeight(const AValue: Integer);
begin
  if FButtonsHeight <> AValue then
  begin
    FButtonsHeight := AValue;
    UpdateButtonsSize;
  end;
end;

procedure TStyledTaskDialogForm.SetButtonsWidth(const AValue: Integer);
begin
  //Write the width field: this setter must update FButtonsWidth (FButtonsHeight
  //has its own setter).
  if FButtonsWidth <> AValue then
  begin
    FButtonsWidth := AValue;
    UpdateButtonsSize;
  end;
end;

procedure TStyledTaskDialogForm.SetCustomMainIcon(const AValue: TIcon);
begin
  if FCustomMainIcon <> AValue then
  begin
    FCustomMainIcon := AValue;
    LoadCustomMainIcon(FCustomMainIcon, FMainIcon);
  end;
end;

procedure TStyledTaskDialogForm.SetCustomFooterIcon(const AValue: TIcon);
begin
  if FCustomFooterIcon <> AValue then
  begin
    //Write the footer icon field (not FCustomMainIcon) so the footer icon loads
    //from the new value.
    FCustomFooterIcon := AValue;
    LoadCustomFooterIcon(FCustomFooterIcon, FfooterIcon);
  end;
end;

procedure TStyledTaskDialogForm.SetFlags(const AValue: TTaskDialogFlags);
begin
  if FFlags <> AValue then
  begin
    FFlags := AValue;
    FTaskDialog.Flags := AValue;
    ProgressBarPanel.Visible := (tfShowProgressBar in Flags) or (tfShowMarqueeProgressBar in Flags);
    if tfShowMarqueeProgressBar in Flags then
      InternalProgressBar.Style := pbstMarquee;
  end;
end;

procedure TStyledTaskDialogForm.SetMainIcon(const AValue: TTaskDialogIcon);
begin
  if FMainIcon <> AValue then
  begin
    FMainIcon := AValue;
    LoadCustomMainIcon(FCustomMainIcon, FMainIcon);
  end;
end;

procedure TStyledTaskDialogForm.SetMainIconSize(const AValue: Integer);
begin
  if AValue <> FMainIconSize then
    FMainIconSize := AValue;
end;

procedure TStyledTaskDialogForm.SetProgressBar(
  const AValue: TTaskDialogProgressBar);
begin
  FProgressBar := AValue;
  InternalProgressBar.Min := FProgressBar.Min;
  InternalProgressBar.Max := FProgressBar.Max;
  InternalProgressBar.Position := FProgressBar.Position;
  InternalProgressBar.MarqueeInterval := FProgressBar.MarqueeSpeed;
  InternalProgressBar.State := FProgressBar.State;
end;

procedure TStyledTaskDialogForm.SetFooterIcon(const AValue: TTaskDialogIcon);
begin
  if FFooterIcon <> AValue then
  begin
    FFooterIcon := AValue;
    LoadCustomFooterIcon(FCustomFooterIcon, FFooterIcon);
  end;
end;

procedure TStyledTaskDialogForm.SetFooterText(const AValue: string);
var
  LRows: TStringList;
begin
  if Trim(AValue) <> '' then
  begin
    LRows := TStringList.Create;
    try
      LRows.Text := AValue;
      FooterTextLabel.Caption := LiteralDialogText(AValue);
      if LRows.Count > 1 then
        FooterPanel.Height := FooterPanel.Height * LRows.Count
      else
        FooterPanel.Height := 32;
      FooterPanel.Visible := True;
    finally
      LRows.Free;
    end;
  end
  else
    FooterPanel.Visible := False;
end;

function TStyledTaskDialogForm.GetButtonsHeight: Integer;
begin
  //Assuming all buttons have the same Height
  Result := YesButton.Height;
end;

function TStyledTaskDialogForm.GetButtonsWidth: Integer;
begin
  //Assuming all buttons have the same Width
  Result := YesButton.Width;
end;

function TStyledTaskDialogForm.GetDefaultButton(
  const ADefaultButton :TTaskDialogCommonButton): TStyledButton;
begin
  if FUseMessageDefaultButton then
  begin
    case FMessageDefaultButton of
      mbYes: Result := YesButton;
      mbNo: Result := NoButton;
      mbOK: Result := OKButton;
      mbCancel: Result := CancelButton;
      mbAbort: Result := AbortButton;
      mbRetry: Result := RetryButton;
      mbIgnore: Result := IgnoreButton;
      mbAll: Result := AllButton;
      mbNoToAll: Result := NoToAllButton;
      mbYesToAll: Result := YesToAllButton;
      mbHelp: Result := HelpButton;
      mbClose: Result := CloseButton;
    else
      Result := nil;
    end;
  end
  else
  begin
    case ADefaultButton of
      tcbOk: Result := OKButton;
      tcbYes: Result := YesButton;
      tcbNo: Result := NoButton;
      tcbCancel: Result := CancelButton;
      tcbRetry: Result := RetryButton;
      tcbClose: Result := CloseButton;
    else
      Result := nil;
    end;
  end;
end;

function TStyledTaskDialogForm.GetDialogBtnFamily: TStyledButtonFamily;
begin
  if FDialogBtnFamily <> '' then
    Result := FDialogBtnFamily
  else
    Result := DEFAULT_CLASSIC_FAMILY;
end;

function TStyledTaskDialogForm.GetExpanded: Boolean;
begin
  Result := FTaskDialog.Expanded;
end;

procedure TStyledTaskDialogForm.FocusDefaultButton;
var
  LButton: TStyledButton;
begin
  LButton := GetDefaultButton(DefaultButton);
  if not Assigned(LButton) then
    LButton := FFocusedButton;
  if Assigned(LButton) then
  begin
    if LButton.CanFocus and Self.Visible then
    begin
      LButton.SetFocus;
      LButton.AutoClick := FAutoClick;
      LButton.AutoClickDelay := FAutoClickDelay;
    end;
  end;
end;

procedure TStyledTaskDialogForm.SetDialogBtnFamily(
  const AValue: TStyledButtonFamily);
begin
  if (AValue <> '') and (AValue <> FDialogBtnFamily) then
  begin
    FDialogBtnFamily := AValue;
    UpdateButtonsStyle;
  end;
end;

procedure TStyledTaskDialogForm.SetDialogFont(const AFont: TFont);
begin
  Self.Font.Assign(AFont);
  TextLabel.Font.Name := Font.Name;
  TextLabel.Font.Size := AFont.Size;
  //TitleLabel font attributes
  if not StyleServices.Enabled or StyleServices.IsSystemStyle then
    TitleLabel.Font.Color := clHighlight
  else
    TextLabel.Font.Color := StyleServices.GetSystemColor(clHighlight);
  TitleLabel.Font.Style := [TFontStyle.fsBold];
  TitleLabel.Font.Name := Font.Name;
  TitleLabel.Font.Height := Round(AFont.Height * 1.4);
end;

procedure TStyledTaskDialogForm.SetHelpContext(const AValue: Integer);
begin
  inherited HelpContext := AValue;
  HelpButton.HelpContext := AValue;
end;

procedure TStyledTaskDialogForm.AdjustHeight;
var
  LTitleHeight: Integer;
  LRadioGroupPanelHeight: Integer;
  LImagePanelHeight: Integer;
  LCommandLinksPanelHeight: Integer;
  LVerificationPanelHeight: Integer;
  LProgressBarPanelHeight: Integer;
  LExpandedPanelHeight: Integer;
  LButtonsPanelHeight: Integer;
  LFooterPanelHeight: Integer;
  LMinHeight, LCalcHeight: Integer;
  LImageSize, LMessageHeight, LWidth, LHeight, LMargins: Integer;
begin
  LMargins := CenterPanel.Margins.Top * 2;
  DefaultDialogSize(LWidth, LHeight, LImageSize);
  LImagePanelHeight := LImageSize +
    IconContainer.Margins.Top + IconContainer.Margins.Bottom +
    ImagePanel.Margins.Top + ImagePanel.Margins.Bottom;

  //Height of Buttons
  if FButtonsHeight <> DEFAULT_STYLEDDIALOG_BUTTONSHEIGHT then
    ButtonsPanel.Height := FButtonsHeight;

  //Calculate Height of Form, based on Visible Components
  if TitleLabel.Caption <> '' then
  begin
    LTitleHeight := TitleLabel.Height +
      TitleLabel.Margins.Top + TitleLabel.Margins.Bottom;
  end
  else
  begin
    LTitleHeight := 0;
    TitleLabel.Visible := False;
  end;

  if RadioGroupPanel.Visible then
    LRadioGroupPanelHeight := RadioGroupPanel.Height
  else
    LRadioGroupPanelHeight := 0;

  if FooterPanel.Visible then
    LFooterPanelHeight := FooterPanel.Height
  else
    LFooterPanelHeight := 0;

  if VerificationPanel.Visible then
    LVerificationPanelHeight := VerificationPanel.Height
  else
    LVerificationPanelHeight := 0;

  if ProgressBarPanel.Visible then
    LProgressBarPanelHeight := ProgressBarPanel.Height
  else
    LProgressBarPanelHeight := 0;

  if ExpandedPanel.Visible then
    LExpandedPanelHeight := ExpandedPanel.Height
  else
    LExpandedPanelHeight := 0;

  if CommandLinksPanel.Visible then
    LCommandLinksPanelHeight := CommandLinksPanel.Height + LMargins
  else
    LCommandLinksPanelHeight := 0;

  if ButtonsPanel.Visible then
    LButtonsPanelHeight := ButtonsPanel.Height
  else
    LButtonsPanelHeight := 0;

  LMessageHeight := AutoSizeLabel.Height +
    AutoSizeLabel.Margins.Top + AutoSizeLabel.Margins.Bottom +
    MessageScrollBox.Margins.Top + MessageScrollBox.Margins.Bottom +
    LMargins;

  LMessageHeight := Max(LMessageHeight,
    LImagePanelHeight - LTitleHeight);

  //Actual Height based on size of Message
  LCalcHeight :=
    LTitleHeight +
    LMessageHeight +
    LExpandedPanelHeight +
    LRadioGroupPanelHeight +
    LFooterPanelHeight +
    LVerificationPanelHeight +
    LProgressBarPanelHeight +
    LButtonsPanelHeight +
    LCommandLinksPanelHeight;

  //Minumum Height based on size of Image
  LMinHeight := Max(
    LImagePanelHeight +
    LButtonsPanelHeight
    ,
    LTitleHeight +
    LExpandedPanelHeight +
    LRadioGroupPanelHeight +
    LFooterPanelHeight +
    LVerificationPanelHeight +
    LProgressBarPanelHeight +
    LButtonsPanelHeight +
    LCommandLinksPanelHeight);

  LHeight := Min(Self.Monitor.Height - Round(150 * GetScaleFactor),
    Max(LCalcHeight, LMinHeight));

  ClientHeight := LHeight;

  Constraints.MinHeight := LMinHeight +
    Height - ClientHeight;

  TextLabel.Font.Assign(AutoSizeLabel.Font);
  TextLabel.Height := LMessageHeight;

  if LCalcHeight > LHeight then
  begin
    MessageScrollBox.VertScrollBar.Visible := True;
    {$IFDEF D11+}
    //You need Delphi 11 Update 3 to compile this row or remove it!
    MessageScrollBox.UseWheelForScrolling := True;
    {$ENDIF}
    MessageScrollBox.VertScrollBar.Range := LMessageHeight + LTitleHeight + 100;
    TextLabel.Align := alClient;
  end
  else
  begin
    MessageScrollBox.VertScrollBar.Visible := False;
    TextLabel.Margins.Top := Max(0,
      (CenterPanel.Height - AutoSizeLabel.Height - LTitleHeight) div 2);
  end;

  AutoSizeLabel.Visible := False;
end;

procedure TStyledTaskDialogForm.AdjustWidth;
var
  LFormWidth, I: Integer;
  LStyledButton: TStyledButton;
  LMargins: Integer;
  LImageSize, LWidth, LHeight: Integer;
begin
  DefaultDialogSize(LWidth, LHeight, LImageSize);

  ImagePanel.Width := Round(LImageSize * GetScaleFactor);
  LMargins := ButtonsPanel.Margins.Left;
  LFormWidth := LMargins;
  if ButtonsPanel.Visible then
  begin
    for I := 0 to ComponentCount - 1 do
    begin
      if Components[I] is TStyledButton then
      begin
        LStyledButton := TStyledButton(Components[I]);
        if LStyledButton.Visible and (LStyledButton.Align = alRight) then
          LFormWidth := LFormWidth + LStyledButton.Width + LMargins + LMargins;
      end;
    end;
  end;
  LFormWidth := LFormWidth + LMargins;
  ClientWidth := Max(LWidth, LFormWidth);
  //Resize Image based on Scale Factor
  ImagePanel.SetBounds(ImagePanel.Left, ImagePanel.Top,
    LImageSize, LImageSize);
  IconContainer.SetBounds(IconContainer.Left, IconContainer.Top,
    LImageSize, LImageSize);
end;

procedure TStyledTaskDialogForm.CalcMessageText(const AExpanded: Boolean);
var
  LMessage: string;
begin
  if not AExpanded then
  begin
    ExpandButton.Caption := '+';
    if ExpandButtonCaption = '' then
      ExpandLabel.Caption := SShowDetails;
  end
  else
  begin
    ExpandButton.Caption := '-';
    if ExpandButtonCaption = '' then
      ExpandLabel.Caption := SHideDetails;
  end;
  LMessage := FText;
  if AExpanded and (FExpandedText <> '') then
    LMessage := LMessage + sLineBreak + sLineBreak + FExpandedText;
  //a "&" is a literal character in the texts (not an accelerator mark)
  LMessage := LiteralDialogText(LMessage);
  if TextLabel.Caption <> LMessage then
  begin
    AutoSizeLabel.Caption := ClearHRefs(LMessage);
    TextLabel.Caption := LMessage;
  end;
end;

procedure TStyledTaskDialogForm.SetText(const AValue: string);
begin
  if AValue <> FText then
  begin
    FText := AValue;
    CalcMessageText(Expanded);
  end;
end;

procedure TStyledTaskDialogForm.SetTitle(const AValue: string);
begin
  if TitleLabel.Caption <> LiteralDialogText(AValue) then
  begin
    TitleLabel.Caption := LiteralDialogText(AValue);
  end;
end;

procedure TStyledTaskDialogForm.SetVerificationText(const AValue: string);
var
  LRows: TStringList;
begin
  if Trim(AValue) <> '' then
  begin
    LRows := TStringList.Create;
    try
      LRows.Text := AValue;
      VerificationCheckBox.Caption := AValue;
      if LRows.Count > 1 then
        VerificationPanel.Height := VerificationPanel.Height * LRows.Count;
      VerificationPanel.Visible := True;
    finally
      LRows.Free;
    end;
  end
  else
    VerificationPanel.Visible := False;
end;

procedure TStyledTaskDialogForm.SetExpandButtonCaption(const Value: string);
begin
  FExpandButtonCaption := Value;
end;

procedure TStyledTaskDialogForm.SetExpandedText(const AValue: string);
begin
  if Trim(AValue) <> FExpandedText then
  begin
    FExpandedText := AValue;
    ExpandedPanel.Visible := FExpandedText <> '';
    CalcMessageText(Expanded);
  end;
end;

procedure TStyledTaskDialogForm.LoadCustomFooterIcon(const AIcon: TIcon;
  const ATaskDialogIcon: TTaskDialogIcon);
begin
  //In descendand form implements this method
  ;
end;

procedure TStyledTaskDialogForm.LoadCustomMainIcon(const AIcon: TIcon;
  const ATaskDialogIcon: TTaskDialogIcon);
begin
  //In descendand form implements this method
  ;
end;

procedure TStyledTaskDialogForm.LoadDialogImage;
var
  LIconName: string;
  LIconIndex: Integer;
  LMargins: Integer;
begin
  if (tfUseHiconMain in FTaskDialog.Flags) and Assigned(FTaskDialog.CustomMainIcon) then
  begin
    LoadCustomMainIcon(FTaskDialog.CustomMainIcon, FTaskDialog.MainIcon);
  end
  else
  begin
    GetIconNameAndIndex(FMainIcon, LIconName, LIconIndex);
    LoadImage(LIconIndex, LIconName);
  end;
  LMargins := CenterPanel.Margins.Left + CenterPanel.Margins.Right;
  if ImagePanel.Visible then
    Inc(LMargins, ImagePanel.Width);
  RadioGroupPanel.Margins.Left := LMargins;
  CommandLinksPanel.Margins.Left := LMargins;
  ProgressBarPanel.Margins.Left := LMargins;
end;

function TStyledTaskDialogForm.FindButton(const AModalResult: TModalResult): TStyledButton;
var
  I: Integer;
begin
  for I := 0 to Self.ComponentCount - 1 do
  begin
    if Components[I] is TStyledButton then
    begin
      Result := TStyledButton(Components[I]);
      if Result.ModalResult = AModalResult then
        Exit;
    end;
  end;
  Result := nil;
end;

procedure TStyledTaskDialogForm.UpdateButtonsSize;

  procedure UpdateButtonSize(const AButton: TStyledButton);
  begin
    AButton.Width := Round(FButtonsWidth * GetScaleFactor);
  end;

begin
  UpdateButtonSize(YesButton);
  UpdateButtonSize(NoButton);
  UpdateButtonSize(OKButton);
  UpdateButtonSize(CancelButton);
  UpdateButtonSize(RetryButton);
  UpdateButtonSize(CloseButton);
  UpdateButtonSize(AbortButton);
  UpdateButtonSize(IgnoreButton);
  UpdateButtonSize(AllButton);
  UpdateButtonSize(NoToAllButton);
  UpdateButtonSize(YesToAllButton);
  UpdateButtonSize(HelpButton);
end;

procedure TStyledTaskDialogForm.UpdateButtonsVisibility;

  function IsButtonVisible(const AButton: TStyledButton): Boolean;
  var
    I: Integer;
    LTaskDialogButtonItem: TTaskDialogBaseButtonItem;
  begin
    Result := False;
    for I := FButtons.Count - 1 downto 0 do
    begin
      LTaskDialogButtonItem := FButtons[I];
      if Assigned(LTaskDialogButtonItem) and
        (AButton.ModalResult = LTaskDialogButtonItem.ModalResult) then
      begin
        Result := True;
        break;
      end;
    end;
  end;

begin
  if not UsingCommandLinks then
  begin
    YesButton.Visible := (tcbYes in FCommonButtons) or IsButtonVisible(YesButton);
    NoButton.Visible := (tcbNo in FCommonButtons) or IsButtonVisible(NoButton);
    OKButton.Visible := (tcbOk in FCommonButtons) or IsButtonVisible(OKButton);
    CancelButton.Visible := (tcbCancel in FCommonButtons) or IsButtonVisible(CancelButton);
    RetryButton.Visible := (tcbRetry in FCommonButtons) or IsButtonVisible(RetryButton);
    CloseButton.Visible := (tcbClose in FCommonButtons) or IsButtonVisible(CloseButton);
    AbortButton.Visible := IsButtonVisible(AbortButton);
    IgnoreButton.Visible := IsButtonVisible(IgnoreButton);
    AllButton.Visible := IsButtonVisible(AllButton);
    NoToAllButton.Visible := IsButtonVisible(NoToAllButton);
    YesToAllButton.Visible := IsButtonVisible(YesToAllButton);
    HelpButton.Visible := IsButtonVisible(HelpButton);
  end
  else
  begin
    YesButton.Visible := (tcbYes in FCommonButtons);
    NoButton.Visible := (tcbNo in FCommonButtons);
    OKButton.Visible := (tcbOk in FCommonButtons);
    CancelButton.Visible := (tcbCancel in FCommonButtons);
    RetryButton.Visible := (tcbRetry in FCommonButtons);
    CloseButton.Visible := (tcbClose in FCommonButtons);
    AbortButton.Visible := False;
    IgnoreButton.Visible := False;
    AllButton.Visible := False;
    NoToAllButton.Visible := False;
    YesToAllButton.Visible := False;
    HelpButton.Visible := False;
  end;
end;

procedure TStyledTaskDialogForm.UpdateButtonsStyle;
var
  I: Integer;
  LTaskDialogButtonItem: TTaskDialogBaseButtonItem;
  LStyledButton: TStyledButton;
begin
  for I := FButtons.Count -1 downto 0 do
  begin
    LTaskDialogButtonItem := FButtons[I];
    if Assigned(LTaskDialogButtonItem) then
    begin
      case LTaskDialogButtonItem.ModalResult of
        mrYes: LStyledButton := YesButton;
        mrNo: LStyledButton := NoButton;
        mrOk: LStyledButton := OKButton;
        mrCancel: LStyledButton := CancelButton;
        mrAbort: LStyledButton := AbortButton;
        mrRetry: LStyledButton := RetryButton;
        mrIgnore: LStyledButton := IgnoreButton;
        mrAll: LStyledButton := AllButton;
        mrNoToAll: LStyledButton := NoToAllButton;
        mrYesToAll: LStyledButton := YesToAllButton;
        mrClose: LStyledButton := CloseButton;
        mrHelp: LStyledButton := HelpButton;
      else
        begin
          LStyledButton := nil;
        end;
      end;
      if Assigned(LStyledButton) then
      begin
        LStyledButton.SetButtonStyle(FDialogBtnFamily, LTaskDialogButtonItem.ModalResult);
      end;
    end;
  end;
end;

function TStyledTaskDialogForm.UsingCommandLinks: Boolean;
begin
  Result := (tfUseCommandLinks in FTaskDialog.Flags);
end;

procedure TStyledTaskDialogForm.AddCustomButtons(const AButtons: TTaskDialogButtons);
var
  LButtonItem: TTaskDialogButtonItem;
  I: Integer;
  LLastButton, LStyledButton: TStyledButton;
  LUsingCommandLinks: Boolean;
  LCommandLinkHeight: Integer;
begin
  LLastButton := nil;
  LCommandLinkHeight := Max(CommandLinksPanel.Height, ButtonsHeight);
  LUsingCommandLinks := UsingCommandLinks;
  if LUsingCommandLinks then
  begin
    CommandLinksPanel.Visible := True;
    if CommonButtons = [] then
    begin
      ButtonsPanel.Visible := False;
      ButtonsPanel.Height := 0;
    end
    else
      ButtonsPanel.Visible := True;
  end;

  CommandLinksPanel.Height := 0;
  for I := 0 to AButtons.Count - 1 do //downto 0 do
  begin
    LButtonItem := AButtons.Items[I] as TTaskDialogButtonItem;
    // Find if the Button is already present in the Form
    // for CommandLinks the buttons must be always created
    LStyledButton := FindButton(LButtonItem.ModalResult);
    if not Assigned(LStyledButton) or LUsingCommandLinks then
    begin
      LStyledButton := TStyledButton.Create(Self);
      LStyledButton.OnClick := ButtonClick;
      LStyledButton.SetButtonStyle(FDialogBtnFamily, LButtonItem.ModalResult);
      LStyledButton.StyleDrawType := FDialogBtnDrawType;
      LStyledButton.StyleRadius := FDialogBtnRadius;
      LStyledButton.StyleRoundedCorners := FDialogBtnRoundedCorners;
      LStyledButton.StyleShadowSize := FDialogBtnShadowSize;
      LStyledButton.StyleBorderWidth := FDialogBtnBorderWidth;
    end
    else
    begin
      // Show the Button if not using Command Links
      LStyledButton.Visible := Assigned(LStyledButton) and not LUsingCommandLinks;
    end;
    LStyledButton.Caption := LButtonItem.Caption;
    LStyledButton.Default := LButtonItem.Default;
    LStyledButton.ElevationRequired := LButtonItem.ElevationRequired;
    LStyledButton.Enabled := LButtonItem.Enabled;
    if LUsingCommandLinks then
    begin
      LStyledButton.Parent := CommandLinksPanel;
      LStyledButton.TabOrder := 0;
      LStyledButton.AlignWithMargins := True;
      LStyledButton.Margins.Top := 1;
      LStyledButton.Margins.Bottom := 1;
      LStyledButton.Align := alBottom;
      LStyledButton.Style := bsCommandLink;
      LStyledButton.CommandLinkHint := LButtonItem.CommandLinkHint;
      LStyledButton.Height := LCommandLinkHeight - 2;
      CommandLinksPanel.Height := CommandLinksPanel.Height + LCommandLinkHeight;
      if Assigned(LLastButton) then
      begin
        LStyledButton.TabOrder := LLastButton.TabOrder +1;
        LStyledButton.Top := LLastButton.Top + LLastButton.Height;
      end
      else
      begin
        LStyledButton.TabOrder := CloseButton.TabOrder +1;
      end;
      LLastButton := LStyledButton;
    end
    else
    begin
      LStyledButton.Parent := ButtonsPanel;
      LStyledButton.Width := ButtonsWidth;
      LStyledButton.Align := alRight;
      LStyledButton.AlignWithMargins := True;
      LStyledButton.Margins.Assign(YesButton.Margins);
      if Assigned(LLastButton) then
      begin
        LStyledButton.TabOrder := LLastButton.TabOrder +1;
        LStyledButton.Left := LLastButton.Left + LLastButton.Width;
      end
      else
      begin
        LStyledButton.TabOrder := CloseButton.TabOrder +1;
        LStyledButton.Left := YesButton.Left - ButtonsWidth;
      end;
      LLastButton := LStyledButton;
    end;
    if Assigned(LButtonItem) and (LButtonItem.Default) and
      Assigned(LStyledButton) and (LStyledButton.Visible) then
    begin
      LStyledButton.Default := True;
      Self.ActiveControl := LStyledButton;
      FFocusedButton := LStyledButton;
    end;
  end;
  //Set Focus to Button assigning ActiveControl
  if (Self.ActiveControl = nil) and Assigned(LLastButton) and (LLastButton.CanFocus) then
  begin
    Self.ActiveControl := LLastButton;
    FFocusedButton := LLastButton;
  end;
end;

procedure TStyledTaskDialogForm.AdjustControlsTopPos;
var
  LTop: Integer;

  procedure AddHeight(const AControl: TControl);
  begin
    if AControl.Visible then
      Inc(LTop, AControl.Height);
  end;

  procedure SetTop(const AControl: TControl);
  begin
    if AControl.Visible then
    begin
      AControl.Top := LTop+1;
      Inc(LTop, AControl.Height);
    end;
  end;

begin
  LTop := 0;
  //Calculating Top
  AddHeight(ExpandedPanel);
  AddHeight(RadioGroupPanel);
  AddHeight(CommandLinksPanel);
  AddHeight(ButtonsPanel);
  AddHeight(VerificationPanel);
  AddHeight(FooterPanel);
  //Calculating Top as difference
  LTop := ClientHeight - LTop;

  //Setting Top for components starting from Top Visible Component
  SetTop(ExpandedPanel);
  SetTop(RadioGroupPanel);
  SetTop(CommandLinksPanel);
  SetTop(ButtonsPanel);
  SetTop(VerificationPanel);
  SetTop(FooterPanel);
end;

procedure TStyledTaskDialogForm.ShowDialogForm;
var
  LStyledDialog: TStyledTaskDialog;
begin
  //Initialize components based on ATaskDialog attributes
  FTaskDialogExpanded := FTaskDialog.OnExpanded;
  FTaskDialog.OnExpanded := TaskDialogExpanded;

  if FTaskDialog.Caption <> '' then
    Caption := FTaskDialog.Caption
  else
    Caption := ExtractFileName(Application.ExeName);

  HelpContext := FTaskDialog.HelpContext;
  CommonButtons := FTaskDialog.CommonButtons;
  DefaultButton := FTaskDialog.DefaultButton;
  if FTaskDialog is TStyledTaskDialog then
  begin
    LStyledDialog := TStyledTaskDialog(FTaskDialog);
    //Hide Close button if required
    if LStyledDialog.HideSystemCloseButton then
      BorderIcons := [];
    FUseMessageDefaultButton := LStyledDialog.UseMessageDefaultButton;
    FMessageDefaultButton := LStyledDialog.MessageDefaultButton;
    ButtonsWidth := LStyledDialog.ButtonsWidth;
    ButtonsHeight := LStyledDialog.ButtonsHeight;
  end;
  Buttons := FTaskDialog.Buttons;
  RadioButtons := FTaskDialog.RadioButtons;
  AddCustomButtons(FTaskDialog.Buttons);

  UpdateButtonsVisibility;
  UpdateButtonsSize;

  InitDlgButtonsWithFamily(DialogBtnFamily);

  MainIcon := FTaskDialog.MainIcon;
  CustomMainIcon := FTaskDialog.CustomMainIcon;
  Flags := FTaskDialog.Flags;
  ExpandButtonCaption := FTaskDialog.ExpandButtonCaption;
  ExpandedText := FTaskDialog.ExpandedText;
  CustomFooterIcon := FTaskDialog.CustomFooterIcon;
  FooterIcon := FTaskDialog.FooterIcon;
  FooterText := FTaskDialog.FooterText;
  FRadioButton := FTaskDialog.RadioButton;
  ProgressBar := FTaskDialog.ProgressBar;
(*
    property URL: string read FURL;
*)
  TextMessage := FTaskDialog.Text;
  TitleMessage :=  FTaskDialog.Title;
  VerificationText := FTaskDialog.VerificationText;

  if FTaskDialog is TStyledTaskDialog then
    TStyledTaskDialog(FTaskDialog).OnFindDialogButton := FindButton;

  //Load and show Image
  LoadDialogImage;
end;

procedure TStyledTaskDialogForm.TaskDialogExpanded(Sender: TObject);
begin
  CalcMessageText(Expanded);
  AdjustHeight;
  AdjustControlsTopPos;
  if Assigned(FTaskDialogExpanded) then
    FTaskDialogExpanded(Sender);
end;

function TStyledTaskDialogForm.TaskDialogIconToImageIndex(
  const ATaskDialogIcon: TTaskDialogIcon): Integer;
begin
  Result := ATaskDialogIcon;
end;

function TStyledTaskDialogForm.TaskDialogIconToImageName(
  const ATaskDialogIcon: TTaskDialogIcon): string;
begin
  case ATaskDialogIcon of
    tdiWarning: Result := 'Warning';
    tdiError: Result := 'Error';
    tdiInformation: Result := 'Information';
    tdiShield: Result := 'Shield';
    tdiQuestion: Result := 'Question';
    tdiNone: Result := 'Custom';
  else
    Result := 'Custom';
  end;
end;

procedure TStyledTaskDialogForm.TextLabelLinkClick(Sender: TObject;
  const Link: string; LinkType: TSysLinkType);
begin
  if (LinkType = sltURL) and Assigned(FTaskDialog.OnHyperlinkClicked) then
  begin
    if (FTaskDialog is TStyledTaskDialog) then
      TStyledTaskDialog(FTaskDialog).DoOnHyperlinkClicked(Link)
  end
  else
    ShellExecute(Self.Handle, 'open' , PChar(Link), nil, nil, SW_SHOW );
end;

procedure TStyledTaskDialogForm.TimerEvent(Sender: TObject);
var
  LReset: Boolean;
begin
  Inc(FTickCount, FTimer.Interval);
  LReset := False;
  //OnTimer and tfCallbackTimer are independent: FOnTimer may be nil, so guard it
  //(otherwise [tfShowProgressBar, tfCallbackTimer] without a handler AVs ~200ms
  //after the dialog opens).
  if Assigned(FOnTimer) then
    FOnTimer(Sender, FTickCount, LReset);
  if LReset then
    FTickCount := 0;
end;

procedure TStyledTaskDialogForm.VerificationCheckBoxClick(Sender: TObject);
begin
  if VerificationCheckBox.Checked then
    FTaskDialog.Flags := FTaskDialog.Flags + [tfVerificationFlagChecked]
  else
    FTaskDialog.Flags := FTaskDialog.Flags - [tfVerificationFlagChecked];
  if Assigned(FTaskDialog.OnVerificationClicked) then
    FTaskDialog.OnVerificationClicked(FTaskDialog);
end;

procedure TStyledTaskDialogForm.WndProc(var Message: TMessage);
begin
  inherited;
  if Message.Msg = TDM_SET_PROGRESS_BAR_POS then
  begin
    InternalProgressBar.Position := Message.WParam;
  end;
end;

procedure TStyledTaskDialogForm.ButtonClick(Sender: TObject);
var
  LModalResult: TModalResult;
begin
  LModalResult := (Sender as TStyledButton).ModalResult;
  Close;
  Self.ModalResult := LModalResult;
end;

constructor TStyledTaskDialogForm.Create(AOwner: TComponent);
begin
  inherited;
  FCommonButtons := [tcbOk, tcbCancel];
  FDefaultButton := tcbOk;
  FDialogBtnFamily := DEFAULT_CLASSIC_FAMILY;
  FDialogBtnDrawType := btRoundRect;
  FDialogBtnRadius := DEFAULT_RADIUS;
  FDialogBtnRoundedCorners := ALL_ROUNDED_CORNERS;
  FDialogBtnShadowSize := DEFAULT_SHADOW_SIZE;
  FDialogBtnBorderWidth := DEFAULT_BORDER_WIDTH;
end;

procedure TStyledTaskDialogForm.DefaultDialogSize(out AClientWidth, AClientHeight, AImageSize: Integer);
var
  LScaleFactor: Single;
begin
  LScaleFactor := GetScaleFactor;
  //Values for 96 DPI
  AClientWidth := Round(DEFAULT_STYLEDDIALOG_MIN_WIDTH * LScaleFactor);
  AClientHeight := Round(DEFAULT_STYLEDDIALOG_MIN_HEIGHT);
  AImageSize := Round(MainIconSize * LScaleFactor);
end;

destructor TStyledTaskDialogForm.Destroy;
begin
  inherited;
end;

procedure TStyledTaskDialogForm.ExpandButtonClick(Sender: TObject);
begin
  if FTaskDialog is TStyledTaskDialog then
    TStyledTaskDialog(FTaskDialog).DoOnExpandButtonClicked(Expanded);
end;

procedure TStyledTaskDialogForm.FormClose(Sender: TObject;
  var Action: TCloseAction);
var
  LCanClose: Boolean;
begin
  LCanClose := True;
  if Assigned(FTaskDialog.OnButtonClicked) then
    FTaskDialog.OnButtonClicked(Sender, ModalResult, LCanClose);
  if not LCanClose then
    Action := TCloseAction.caNone;
end;

procedure TStyledTaskDialogForm.FormCreate(Sender: TObject);
begin
  TextLabel.Caption := '';
end;

procedure TStyledTaskDialogForm.StartTextBlink;
begin
  if Assigned(FTextBlinkTimer) then
    Exit;
  //TextLabel is a TLinkLabel (SysLink): it paints the text with the colour of the reply to
  //WM_CTLCOLORSTATIC, which the VCL (or the style hook under a VCL style) decides, so
  //Font.Color has no effect: the reply is overridden in the blink phase
  FTextLabelWndProc := TextLabel.WindowProc;
  TextLabel.WindowProc := TextLabelWndProc;
  FTextBlinkOn := False;
  if FTextBlinkLinks then
    SetTextBlinkLinksColours(False);
  FTextBlinkTimer := TTimer.Create(Self);
  FTextBlinkTimer.Interval := FTextBlinkInterval;
  FTextBlinkTimer.OnTimer := TextBlinkTimerEvent;
  FTextBlinkTimer.Enabled := True;
end;

procedure TStyledTaskDialogForm.StopTextBlink;
begin
  if Assigned(FTextBlinkTimer) then
  begin
    FreeAndNil(FTextBlinkTimer);
    TextLabel.WindowProc := FTextLabelWndProc;
    SetTextBlinkPhase(False);
  end;
end;

procedure TStyledTaskDialogForm.SetTextBlinkLinksColours(const AOn: Boolean);
var
  LItem: TLItem;
  I: Integer;
begin
  if not TextLabel.HandleAllocated then
    Exit;
  //The links of the SysLink use the colours of the system, not the colour of the reply to
  //WM_CTLCOLORSTATIC, unless LIS_DEFAULTCOLORS ("enable custom text colors") is ON: it is
  //on in the blink phase only
  for I := 0 to 63 do
  begin
    FillChar(LItem, SizeOf(LItem), 0);
    LItem.mask := LIF_ITEMINDEX or LIF_STATE;
    LItem.iLink := I;
    LItem.stateMask := LIS_DEFAULTCOLORS;
    if AOn then
      LItem.state := LIS_DEFAULTCOLORS;
    //the call fails when there is no link with that index
    if TextLabel.Perform(LM_SETITEM, 0, LPARAM(@LItem)) = 0 then
      Break;
  end;
end;

procedure TStyledTaskDialogForm.SetTextBlinkPhase(const AOn: Boolean);
begin
  FTextBlinkOn := AOn;
  if FTextBlinkLinks then
    SetTextBlinkLinksColours(AOn);
  if TextLabel.HandleAllocated then
    TextLabel.Invalidate;
end;

procedure TStyledTaskDialogForm.TextBlinkTimerEvent(Sender: TObject);
begin
  SetTextBlinkPhase(not FTextBlinkOn);
end;

procedure TStyledTaskDialogForm.TextLabelWndProc(var Message: TMessage);
begin
  FTextLabelWndProc(Message);
  if FTextBlinkOn and (Message.Msg = CN_CTLCOLORSTATIC) then
    SetTextColor(TWMCtlColorStatic(Message).ChildDC, ColorToRGB(FTextBlinkColor));
end;

procedure TStyledTaskDialogForm.FormDestroy(Sender: TObject);
begin
  inherited;
  StopTextBlink;
  FCustomIcons[mtWarning].Free;
  FCustomIcons[mtError].Free;
  FCustomIcons[mtInformation].Free;
  FCustomIcons[mtConfirmation].Free;
  FCustomIcons[mtCustom].Free;
  FTaskDialog.OnExpanded := FTaskDialogExpanded;
  FTimer.Free;
end;

function TStyledTaskDialogForm.GetFocusedButton: TStyledButton;
var
  I: Integer;
begin
  for I := 0 to ComponentCount -1 do
  begin
    if (Components[I] is TStyledButton) then
    begin
      Result := TStyledButton(Components[I]);
      if Result.Focused then
        Exit;
    end;
  end;
  Result := FFocusedButton;
end;

procedure TStyledTaskDialogForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  LButton: TStyledButton;
begin
  //Ctrl+C / Ctrl+Ins: copy the dialog text to the clipboard, like the system dialogs
  if (ssCtrl in Shift) and ((Key = Ord('C')) or (Key = VK_INSERT)) then
  begin
    CopyContentToClipboard;
    Key := 0;
  end
  else if Key = VK_ESCAPE then
    CancelButton.Click
  else if Key = VK_RETURN then
  begin
    LButton := GetFocusedButton;
    if (LButton <> nil) and (LButton.Enabled) then
      LButton.Click
    else if OKButton.Enabled then
      OKButton.Click;
  end;
end;

procedure TStyledTaskDialogForm.CollectOrderedButtons(const AButtons: TList);
var
  I, J: Integer;
  LBtnI, LBtnJ: TStyledButton;

  procedure CollectFrom(const APanel: TWinControl);
  var
    K: Integer;
  begin
    if (not Assigned(APanel)) or (not APanel.Visible) then
      Exit;
    for K := 0 to APanel.ControlCount - 1 do
      if (APanel.Controls[K] is TStyledButton) and APanel.Controls[K].Visible then
        AButtons.Add(APanel.Controls[K]);
  end;

begin
  CollectFrom(ButtonsPanel);
  CollectFrom(CommandLinksPanel);
  //Order the buttons as they appear on screen (top-to-bottom, left-to-right)
  for I := 0 to AButtons.Count - 2 do
    for J := I + 1 to AButtons.Count - 1 do
    begin
      LBtnI := TStyledButton(AButtons[I]);
      LBtnJ := TStyledButton(AButtons[J]);
      if (LBtnJ.Top < LBtnI.Top) or
         ((LBtnJ.Top = LBtnI.Top) and (LBtnJ.Left < LBtnI.Left)) then
        AButtons.Exchange(I, J);
    end;
end;

procedure TStyledTaskDialogForm.CopyContentToClipboard;
var
  LText: TStringBuilder;
  LButtons: TList;
  I: Integer;

  procedure AddSection(const AHeader, AValue: string);
  begin
    if AValue = '' then
      Exit;
    if LText.Length > 0 then
      LText.AppendLine;
    LText.AppendLine('[' + AHeader + ']');
    LText.AppendLine(AValue);
  end;

begin
  //Copy the content in the native TaskDialog layout: [Section] headers,
  //one [Caption] per button.
  LText := TStringBuilder.Create;
  try
    AddSection('Window Title', Caption);
    AddSection('Main Instruction', TitleLabel.Caption);
    AddSection('Content', AutoSizeLabel.Caption);
    if Assigned(FTaskDialog) then
      AddSection('Expanded Information', FTaskDialog.ExpandedText);
    if FooterPanel.Visible then
      AddSection('Footer', ClearHRefs(FooterTextLabel.Caption));
    if VerificationPanel.Visible then
      AddSection('Verification Text', VerificationCheckBox.Caption);
    LButtons := TList.Create;
    try
      CollectOrderedButtons(LButtons);
      if LButtons.Count > 0 then
      begin
        if LText.Length > 0 then
          LText.AppendLine;
        for I := 0 to LButtons.Count - 1 do
          LText.AppendLine('[' + StripHotkey(TStyledButton(LButtons[I]).Caption) + ']');
      end;
    finally
      LButtons.Free;
    end;
    Clipboard.AsText := LText.ToString;
  finally
    LText.Free;
  end;
end;

procedure TStyledTaskDialogForm.PlayMessageDlgSound;
const
  Sounds: array[TMsgDlgType] of Integer = (
    MB_ICONEXCLAMATION, // mtWarning
    MB_ICONHAND,        // mtError
    MB_ICONASTERISK,    // mtInformation
    MB_ICONASTERISK,    // mtConfirmation: MB_ICONQUESTION because is muted on Vista+
    MB_OK);             // mtCustom
begin
  MessageBeep(Sounds[FDialogType]);
end;

procedure TStyledTaskDialogForm.RadioButtonClick(Sender: TObject);
var
  LRadioButton: TRadioButton;
begin
  if FTaskDialog is TStyledTaskDialog then
  begin
    LRadioButton := Sender as TRadioButton;
    TStyledTaskDialog(FTaskDialog).DoOnRadioButtonClicked(LRadioButton.Tag);
  end;
end;

procedure TStyledTaskDialogForm.FormShow(Sender: TObject);
begin
  Screen.Cursor := crHourGlass;
  try
    if FTaskDialog is TStyledTaskDialog then
    begin
      TStyledTaskDialog(FTaskDialog).Handle := Self.Handle;
      //Assign Size of Main Icon
      MainIconSize := TStyledTaskDialog(FTaskDialog).MainIconSize;
    end;
    AdjustButtonsCaption;
    ShowDialogForm;
    if FTextBlink then
      StartTextBlink;
    AdjustWidth;
    AutoSizeLabel.AutoSize := True;
    //Enlarge form when the message is very long
    if AutoSizeLabel.Height > Self.Monitor.Height then
    begin
      AutoSizeLabel.AutoSize := False;
      //Widen the form (using the monitor width, not its height) so a very long
      //message wraps and becomes shorter.
      Width := Round(Self.Monitor.Width - 100 * GetScaleFactor);
      AutoSizeLabel.AutoSize := True;
    end;

    //Expand panel if Flag is present
    if (tfExpandedByDefault in FTaskDialog.Flags) then
      ExpandButton.Click;

    AdjustHeight;
    AdjustControlsTopPos;
    PlayMessageDlgSound;
    FocusDefaultButton;
    VerificationCheckBox.Checked := tfVerificationFlagChecked in TaskDialog.Flags;
    //Call event handler OnDialogCreated
    if Assigned(FTaskDialog.OnDialogCreated) then
      FTaskDialog.OnDialogCreated(FTaskDialog);
    if (FTaskDialog is TStyledTaskDialog) and
      Assigned(TStyledTaskDialog(FTaskDialog).OnDialogShow) then
      TStyledTaskDialog(FTaskDialog).OnDialogShow(Self);

    //Start Timer for ProgressBar
    if ProgressBarPanel.Visible and (tfCallbackTimer in FFlags) then
    begin
      FTimer := TTimer.Create(Self);
      FTimer.Interval := 200;
      FTimer.OnTimer := TimerEvent;
      FTickCount := 0;
      FTimer.Enabled := True;
    end;
    CenterOverReferenceForm;
  finally
    Screen.Cursor := crDefault;
  end;
end;

function TStyledTaskDialogForm.GetFooterText: string;
begin
  Result := FooterTextLabel.Caption;
end;

function TStyledTaskDialogForm.GetHelpContext: Integer;
begin
  Result := inherited HelpContext;
end;

procedure TStyledTaskDialogForm.GetIconNameAndIndex(
  ATaskDialogIcon: TTaskDialogIcon; out AImageName: string; out AImageIndex: Integer);
begin
  AImageIndex := TaskDialogIconToImageIndex(ATaskDialogIcon);
  AImageName := TaskDialogIconToImageName(ATaskDialogIcon);
end;

function TStyledTaskDialogForm.GetScaleFactor: Single;
begin
  Result :={$IFDEF D10_3+}Self.ScaleFactor{$ELSE}1{$ENDIF};
end;

function TStyledTaskDialogForm.GetText: string;
begin
  Result := FText;
end;

function TStyledTaskDialogForm.GetTitle: string;
begin
  Result :=  TitleLabel.Caption;
end;

function TStyledTaskDialogForm.GetVerificationText: string;
begin
  Result := VerificationCheckBox.Caption;
end;

procedure TStyledTaskDialogForm.HelpButtonClick(Sender: TObject);
begin
  ModalResult := mrNone;
  Application.HelpContext(HelpContext);
end;

procedure TStyledTaskDialogForm.AdjustButtonsCaption;
begin
  YesButton.Caption := STR_YES;
  NoButton.Caption := STR_NO;
  OKButton.Caption := STR_OK;
  CancelButton.Caption := STR_CANCEL;
  HelpButton.Caption := STR_HELP;
  RetryButton.Caption := STR_RETRY;
  AbortButton.Caption := STR_ABORT;
  IgnoreButton.Caption := STR_IGNORE;
  AllButton.Caption := STR_ALL;
  NoToAllButton.Caption := STR_NOTOALL;
  YesToAllButton.Caption := STR_YESTOALL;
  CloseButton.Caption := STR_CLOSE;
end;

procedure TStyledTaskDialogForm.Loaded;
begin
  //The VCL centers poScreenCenter/poOwnerFormCenter after OnShow, on the monitor of
  //the popup parent or over the Owner: here the popup parent is the main form and
  //the owner is Application, so the position is resolved by CenterOverReferenceForm
  //(called from FormShow, against the form that launched the dialog). Position is
  //set while the window does not exist yet: changing it later recreates the window.
  FDesiredPosition := _DialogPosition;
  if _DialogPosition in [poScreenCenter, poOwnerFormCenter] then
    Position := poDesigned
  else
    Position := _DialogPosition;
  TextLabel.Align := alTop;
  inherited;
end;

function TStyledTaskDialogForm.ModalResultToCommonButton(
  const AModalResult: TModalResult;
  out ACommonButton: TTaskDialogCommonButton): Boolean;
begin
  case AModalResult of
    mrOK: ACommonButton := tcbOk;
    mrYes: ACommonButton := tcbYes;
    mrNo: ACommonButton := tcbNo;
    mrCancel: ACommonButton := tcbCancel;
    mrRetry: ACommonButton := tcbRetry;
    mrClose: ACommonButton := tcbClose;
  else
    ACommonButton := tcbOk;
  end;
  Result := ACommonButton in CommonButtons;
end;

procedure TStyledTaskDialogForm.InitDlgButtonsWithFamily(const AFamily: TStyledButtonFamily);

  procedure UpdateButtonStyle(const AButton: TStyledButton);
  begin
    if AButton.Visible then
    begin
      AButton.SetButtonStyle(AFamily, AButton.ModalResult);
      AButton.StyleDrawType := FDialogBtnDrawType;
      AButton.StyleRadius := FDialogBtnRadius;
      AButton.StyleRoundedCorners := FDialogBtnRoundedCorners;
      AButton.StyleShadowSize := FDialogBtnShadowSize;
      AButton.StyleBorderWidth := FDialogBtnBorderWidth;
    end;
  end;

begin
  UpdateButtonStyle(YesButton);
  UpdateButtonStyle(NoButton);
  UpdateButtonStyle(OKButton);
  UpdateButtonStyle(CancelButton);
  UpdateButtonStyle(AbortButton);
  UpdateButtonStyle(RetryButton);
  UpdateButtonStyle(IgnoreButton);
  UpdateButtonStyle(AllButton);
  UpdateButtonStyle(NoToAllButton);
  UpdateButtonStyle(YesToAllButton);
  UpdateButtonStyle(HelpButton);
  UpdateButtonStyle(CloseButton);
end;

procedure TStyledTaskDialogForm.SetReferenceForm(const AValue: TCustomForm);
begin
  if FReferenceForm <> AValue then
  begin
    if Assigned(FReferenceForm) then
      FReferenceForm.RemoveFreeNotification(Self);
    FReferenceForm := AValue;
    if Assigned(FReferenceForm) then
      FReferenceForm.FreeNotification(Self);
  end;
end;

procedure TStyledTaskDialogForm.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited;
  //The form that launched the dialog can be destroyed while the dialog is modal
  if (Operation = opRemove) and (AComponent = FReferenceForm) then
    FReferenceForm := nil;
end;

procedure TStyledTaskDialogForm.CenterOverReferenceForm;
var
  LRect: TRect;
  LCenterForm: TCustomForm;
  LMonitor: TMonitor;
  LLeft, LTop: Integer;
begin
  //Only for the positions replaced in Loaded (Position = poDesigned): an explicit
  //position (SetPosition, poDefault) is left alone.
  if (Position <> poDesigned) or
    not (FDesiredPosition in [poScreenCenter, poOwnerFormCenter]) then
    Exit;
  //Form the dialog is centered on: the one that launched it, else the main form
  LCenterForm := FReferenceForm;
  if not Assigned(LCenterForm) or not LCenterForm.HandleAllocated then
    LCenterForm := Application.MainForm;
  if Assigned(LCenterForm) and not LCenterForm.HandleAllocated then
    LCenterForm := nil;
  if Assigned(LCenterForm) then
    LMonitor := Screen.MonitorFromWindow(LCenterForm.Handle)
  else
    LMonitor := Monitor;
  if (FDesiredPosition = poOwnerFormCenter) and Assigned(LCenterForm) then
    //centered over that form (as the native task dialog with the position flag)
    LRect := LCenterForm.BoundsRect
  else if Assigned(LMonitor) then
    //centered on the monitor of that form (as the native task dialog without it)
    LRect := LMonitor.WorkareaRect
  else
    Exit;
  LLeft := LRect.Left + ((LRect.Right - LRect.Left) - Width) div 2;
  LTop := LRect.Top + ((LRect.Bottom - LRect.Top) - Height) div 2;
  if Assigned(LMonitor) then
  begin
    if LLeft + Width > LMonitor.WorkareaRect.Right then
      LLeft := LMonitor.WorkareaRect.Right - Width;
    if LTop + Height > LMonitor.WorkareaRect.Bottom then
      LTop := LMonitor.WorkareaRect.Bottom - Height;
    if LLeft < LMonitor.WorkareaRect.Left then
      LLeft := LMonitor.WorkareaRect.Left;
    if LTop < LMonitor.WorkareaRect.Top then
      LTop := LMonitor.WorkareaRect.Top;
  end;
  SetBounds(LLeft, LTop, Width, Height);
end;

function TStyledTaskDialogForm.GetReferenceWnd: HWND;
begin
  //Prefer the popup parent (the form that launched the dialog), then the active
  //form, then the application window, so positioning has a real reference window.
  if Assigned(FReferenceForm) and FReferenceForm.HandleAllocated then
    Result := FReferenceForm.Handle
  else if Assigned(PopupParent) and PopupParent.HandleAllocated then
    Result := PopupParent.Handle
  else if Assigned(Screen.ActiveForm) and Screen.ActiveForm.HandleAllocated then
    Result := Screen.ActiveForm.Handle
  else
    Result := Application.Handle;
end;

procedure TStyledTaskDialogForm.SetPosition(const X, Y: Integer);
var
  Rect: TRect;
  LX, LY: Integer;
  LHandle: HMONITOR;
  LMonitorInfo: TMonitorInfo;
begin
  LX := X;
  LY := Y;
  //Resolve the monitor from the reference window (the caller's form), not from
  //the dialog's own window: the latter defaults to the primary monitor, which
  //would place explicit coordinates on the wrong monitor on a multi-monitor desktop.
  LHandle := MonitorFromWindow(GetReferenceWnd, MONITOR_DEFAULTTONEAREST);
  LMonitorInfo.cbSize := SizeOf(LMonitorInfo);
  if GetMonitorInfo(LHandle, {$IFNDEF CLR}@{$ENDIF}LMonitorInfo) then
    with LMonitorInfo do
    begin
      GetWindowRect(Self.Handle, Rect);
      if LX < 0 then
        LX := ((rcWork.Right - rcWork.Left) - (Rect.Right - Rect.Left)) div 2;
      if LY < 0 then
        LY := ((rcWork.Bottom - rcWork.Top) - (Rect.Bottom - Rect.Top)) div 2;
      Inc(LX, rcWork.Left);
      Inc(LY, rcWork.Top);
      SetWindowPos(Handle, 0, LX, LY, 0, 0, SWP_NOACTIVATE or SWP_NOSIZE or SWP_NOZORDER);
    end;
end;

{ TTaskDialogLauncherHandler }

function TTaskDialogLauncherHandler.DoExecute(ParentWnd: HWND;
  const ADialogType: TMsgDlgType;
  const ATaskDialog: TStyledTaskDialog;
  const ADialogBtnFamily: TStyledButtonFamily): Boolean;
var
  LForm: TStyledTaskDialogForm;
  LParentControl: TControl;
  LOwnerForm: TForm;
  LFont: TFont;
begin
  //At least OK Button
  if (ATaskDialog.Buttons.Count = 0) and (ATaskDialog.CommonButtons = []) then
    ATaskDialog.CommonButtons := [TTaskDialogCommonButton.tcbOk];

  if tfPositionRelativeToWindow in ATaskDialog.Flags then
    _DialogPosition := poOwnerFormCenter
  else
    _DialogPosition := poScreenCenter;

  LOwnerForm := nil;
  if ParentWnd <> 0 then
  begin
    LParentControl := FindControl(ParentWnd);
    while Assigned(LParentControl) do
    begin
      if LParentControl is TForm then
        LOwnerForm := TForm(LParentControl);
      LParentControl := LParentControl.Parent;
    end;
  end;
  //Fall back to the active form, then the main form, so poOwnerFormCenter
  //(tfPositionRelativeToWindow) and multi-monitor centering resolve to the form
  //the dialog was launched from rather than defaulting to the primary monitor.
  if not Assigned(LOwnerForm) then
    LOwnerForm := Screen.ActiveForm;
  if not Assigned(LOwnerForm) then
    LOwnerForm := Application.MainForm;

  if ATaskDialog.UseAnimations then
  begin
    if not AnimatedTaskDialogFormRegistered then
      raise EStyledTaskDialogException.CreateFmt(
        ERR_DIALOG_FORM_NOT_REGISTERED,
        ['Skia.Vcl.StyledTaskDialogAnimatedUnit'])
    else
    begin
      LForm := _AnimatedTaskDialogFormClass.Create(Application);
      TStyledTaskDialogForm(LForm).AnimationLoop := ATaskDialog.UseAnimationLoop;
      TStyledTaskDialogForm(LForm).AnimationInverse := ATaskDialog.UseAnimationInverse;
    end;
  end
  else
    LForm := _TaskDialogFormClass.Create(Application);
  try
    //The dialog must not depend on the form that launched it: if that form is
    //destroyed while the dialog is modal, a dialog owned by it (Delphi owner) or
    //popup-parented to it (Win32 owner window) is destroyed with it, and the Free
    //below then freed it a second time. Delphi owner: Application. Popup parent:
    //the main form, when it is alive. The launching form is kept only as a
    //reference for the position (with a free notification).
    if Assigned(Application.MainForm) and
      not (csDestroying in Application.MainForm.ComponentState) then
    begin
      LForm.PopupMode := pmExplicit;
      LForm.PopupParent := Application.MainForm;
    end
    else
      LForm.PopupParent := nil;
    LForm.SetReferenceForm(LOwnerForm);
    //Call event handler OnDialogConstructed
    if Assigned(ATaskDialog.OnDialogConstructed) then
      ATaskDialog.OnDialogConstructed(ATaskDialog);

    if ATaskDialog.IsCustomPosition then
    begin
      LForm.Position := poDefault;
      LForm.SetPosition(ATaskDialog.Position.X, ATaskDialog.Position.Y);
    end;

    //Assign called TaskDialog component
    LForm.FTaskDialog := ATaskDialog;

    //Assign all events of TaskDialog
    LForm.OnTimer := ATaskDialog.OnTimer;
    LForm.FDialogType := ADialogType;
    if ADialogBtnFamily <> '' then
      LForm.FDialogBtnFamily := ADialogBtnFamily;
    LForm.FDialogBtnDrawType := ATaskDialog.DialogButtonsDrawType;
    LForm.FDialogBtnRadius := ATaskDialog.DialogButtonsRadius;
    LForm.FDialogBtnRoundedCorners := ATaskDialog.DialogButtonsRoundedCorners;
    LForm.FDialogBtnShadowSize := ATaskDialog.DialogButtonsShadowSize;
    LForm.FDialogBtnBorderWidth := ATaskDialog.DialogButtonsBorderWidth;
    LForm.FButtonsWidth := ATaskDialog.ButtonsWidth;
    LForm.FButtonsHeight := ATaskDialog.ButtonsHeight;
    LForm.FAutoClickDelay := ATaskDialog.AutoClickDelay;
    LForm.FAutoClick := ATaskDialog.AutoClick;
    LForm.FTextBlink := ATaskDialog.TextBlink;
    LForm.FTextBlinkColor := ATaskDialog.TextBlinkColor;
    LForm.FTextBlinkInterval := ATaskDialog.TextBlinkInterval;
    LForm.FTextBlinkLinks := ATaskDialog.TextBlinkLinks;
    LFont := GetDialogFont;
    LForm.AlphaBlendValue := ATaskDialog.AlphaBlendValue;
    LForm.AlphaBlend := LForm.AlphaBlendValue <> DEFAULT_STYLEDDIALOG_ALPHABLEND;
    //The dialog button family is now resolved in TStyledTaskDialog.DoExecute and
    //passed as ADialogBtnFamily (assigned to LForm.FDialogBtnFamily above), so the
    //old dead `LDlgBtnFamily := GetDialogBtnFamily` has been removed.
    if Assigned(LFont) then
      LForm.SetDialogFont(LFont)
    else
      LForm.SetDialogFont(Screen.MessageFont);

    //Show the Dialog in Modal mode
    LForm.ShowModal;

    ATaskDialog.ModalResult := LForm.ModalResult;
    ATaskDialog.Button := TTaskDialogButtonItem(ATaskDialog.Buttons.FindButton(ATaskDialog.ModalResult));
    //ATaskDialog.RadioButton := TTaskDialogRadioButtonItem(ATaskDialog.RadioButtons.FindButton(LRadioButton));
    Result := True;
  finally
    LForm.Free;
    //Clear the HWND poked into TCommonDialog.FHandle during show: otherwise the
    //RTL property setters keep SendMessage-ing to the destroyed (or recycled)
    //window on any post-close property assignment.
    if ATaskDialog is TStyledTaskDialog then
      TStyledTaskDialog(ATaskDialog).Handle := 0;
    if Assigned(ATaskDialog.OnDialogDestroyed) then
      ATaskDialog.OnDialogDestroyed(ATaskDialog);
  end;
end;

initialization
  RegisterClass(TStyledDialogLinkLabel); //streamed by the form file
  _DialogPosition := poScreenCenter;
  //Init default Dialog buttons Styles
  SetLength(_DlgButtonClasses, Ord(TMsgDlgBtn.mbClose)+1);

end.
