{******************************************************************************}
{                                                                              }
{  StyledCategoryButtons: a Styled CategoryButtons with TStyledButtonItem      }
{  Based on TCategoryButtons and TButtonItem                                   }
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
unit Vcl.StyledCategoryButtons;

interface

{$INCLUDE StyledComponents.inc}

uses
  Vcl.ImgList
  , System.UITypes
  , System.SysUtils
  , System.Classes
  , System.Math
  , Vcl.ToolWin
  , Vcl.ComCtrls
  , Vcl.StdCtrls
  , Vcl.ExtCtrls
  , Vcl.Themes
  , Vcl.Controls
  , Vcl.ActnList
  , Vcl.Menus
  , Vcl.CategoryButtons
  , Winapi.Messages
  , Winapi.Windows
  , Vcl.StyledButton
  , Vcl.ButtonStylesAttributes
  , Vcl.StandardButtonStyles
  , Vcl.Graphics
  ;

resourcestring
  ERROR_SETTING_CATEGORYBUTTONS_STYLE = 'Error setting CategoryButtons Style: %s/%s/%s not available';

type
  /// <summary>Exception class for styled category buttons errors</summary>
  EStyledCategoryButtonsError = Exception;

  TStyledCategoryButtons = class;
  /// <summary>Class reference type for TStyledCategoryButtons descendants</summary>
  TStyledCategoryButtonsClass = class of TStyledCategoryButtons;
  TStyledButtonItem = class;
  /// <summary>Class reference type for TStyledButtonItem descendants</summary>
  TStyledButtonItemClass = class of TButtonItem;
  TStyledButtonCategory = class;
  /// <summary>Class reference type for TStyledButtonCategory descendants</summary>
  TStyledButtonCategoryClass = class of TStyledButtonCategory;
  TStyledButtonCategories = class;
  /// <summary>Class reference type for TStyledButtonCategories descendants</summary>
  TStyledButtonCategoriesClass = class of TStyledButtonCategories;


  /// <summary>Callback procedure for iterating category button items</summary>
  /// <param name="Button">The current button item being processed</param>
  TButtonProc = reference to procedure (Button: TStyledButtonItem);

  /// <summary>Event handler for retrieving notification badge information</summary>
  /// <param name="ACategoryIndex">Index of the category</param>
  /// <param name="AButtonItemIndex">Index of the button item within the category</param>
  /// <param name="ABadgeContent">Badge text content</param>
  /// <param name="ASize">Badge size</param>
  /// <param name="APosition">Badge position on the button</param>
  /// <param name="AColor">Badge background color</param>
  /// <param name="AFontColor">Badge text color</param>
  /// <param name="AFontStyle">Badge font style</param>
  TGetCategoryButtonsBadgeInfo = procedure (
    const ACategoryIndex: Integer;
    const AButtonItemIndex: Integer;
    var ABadgeContent: string;
    var ASize: TNotificationBadgeSize;
    var APosition: TNotificationBadgePosition;
    var AColor: TColor;
    var AFontColor: TColor;
    var AFontStyle: TFontStyles) of Object;

  /// <summary>Styled button category for organizing button items</summary>
  /// <remarks>
  ///   TStyledButtonCategory represents a group of related buttons within
  ///   a TStyledCategoryButtons component. Categories can be collapsed/expanded
  ///   and provide visual grouping with header text.
  /// </remarks>
  TStyledButtonCategory = class(TButtonCategory)
  protected
  public
    constructor Create(Collection: TCollection); override;
  end;

  /// <summary>Collection class for styled button categories</summary>
  /// <remarks>
  ///   TStyledButtonCategories is a collection that holds TStyledButtonCategory
  ///   objects, each containing one or more TStyledButtonItem objects. This
  ///   provides a two-level hierarchy for organizing buttons.
  /// </remarks>
  TStyledButtonCategories = class(TButtonCategories)
  private
    function GetStyledCategoryButtons: TStyledCategoryButtons;
    function GetItem(Index: Integer): TStyledButtonCategory;
    procedure SetItem(Index: Integer; const AValue: TStyledButtonCategory);
  public
    constructor Create(const CategoryButtons: TCategoryButtons); override;
    function Add: TStyledButtonCategory;
    property CategoryButtons: TStyledCategoryButtons read GetStyledCategoryButtons;
    property Items[Index: Integer]: TStyledButtonCategory read GetItem write SetItem; default;
  end;

  /// <summary>Styled button item with individual style support</summary>
  /// <remarks>
  ///   TStyledButtonItem represents a single button within a category.
  ///   Each item can have its own StyleFamily, StyleClass, StyleAppearance,
  ///   StyleDrawType, StyleRadius, and StyleRoundedCorners properties,
  ///   allowing individual buttons to have different appearances.
  /// </remarks>
  TStyledButtonItem = class(TButtonItem)
  private
    //Styled Attributes
    FStyleRadius: Integer;
    FStyleShadowSize: Integer;
    FStyleBorderWidth: Integer;
    FStyleRoundedCorners: TRoundedCorners;
    FStyleDrawType: TStyledButtonDrawType;
    FStyleFamily: TStyledButtonFamily;
    FStyleClass: TStyledButtonClass;
    FStyleAppearance: TStyledButtonAppearance;
    FStyleApplied: Boolean;
    //Attributes of an item whose style differs from the container, resolved
    //once and kept until the item style or the container style changes
    FCachedNormal, FCachedPressed, FCachedSelected, FCachedHot,
      FCachedDisabled: TStyledButtonAttributes;
    FCachedKey: string;
    FCachedGeneration: Integer;
    function GetCachedAttributes(const AGeneration: Integer;
      const AState: TStyledButtonState): TStyledButtonAttributes;
    procedure InvalidateOwner;
    function IsCustomDrawType: Boolean;
    function IsCustomRoundedCorners: Boolean;
    function IsCustomRadius: Boolean;
    function IsCustomShadowSize: Boolean;
    function IsCustomBorderWidth: Boolean;
    function IsStoredStyle: Boolean;
    procedure SetStyleFamily(const AValue: TStyledButtonFamily);
    procedure SetStyleClass(const AValue: TStyledButtonClass);
    procedure SetStyleAppearance(const AValue: TStyledButtonAppearance);
    procedure SetStyleDrawType(const AValue: TStyledButtonDrawType);
    procedure SetStyleRadius(const AValue: Integer);
    procedure SetStyleShadowSize(const AValue: Integer);
    procedure SetStyleBorderWidth(const AValue: Integer);
    procedure SetStyleRoundedCorners(const AValue: TRoundedCorners);
    function GetStyledCategoryButtons: TStyledCategoryButtons;
    function ApplyButtonStyle: Boolean;
    procedure LoadDefaultStyles;
  public
    procedure Assign(Source: TPersistent); override;
    constructor Create(Collection: TCollection); override;
    destructor Destroy; override;
    /// <summary>Sets the item style using family, class, and appearance</summary>
    /// <remarks>An empty value keeps the current one or, if the item has none,
    /// uses the CategoryButtons style</remarks>
    procedure SetButtonStyle(const AStyleFamily: TStyledButtonFamily;
      const AStyleClass: TStyledButtonClass;
      const AStyleAppearance: TStyledButtonAppearance);
  published
    property CategoryButtons: TStyledCategoryButtons read GetStyledCategoryButtons;

    //StyledComponents Attributes
    property StyleRadius: Integer read FStyleRadius write SetStyleRadius stored IsCustomRadius;
    property StyleShadowSize: Integer read FStyleShadowSize write SetStyleShadowSize stored IsCustomShadowSize;
    property StyleBorderWidth: Integer read FStyleBorderWidth write SetStyleBorderWidth stored IsCustomBorderWidth;
    property StyleDrawType: TStyledButtonDrawType read FStyleDrawType write SetStyleDrawType stored IsCustomDrawType;
    property StyleRoundedCorners: TRoundedCorners read FStyleRoundedCorners write SetStyleRoundedCorners stored IsCustomRoundedCorners;
    property StyleFamily: TStyledButtonFamily read FStyleFamily write SetStyleFamily stored IsStoredStyle;
    property StyleClass: TStyledButtonClass read FStyleClass write SetStyleClass stored IsStoredStyle;
    property StyleAppearance: TStyledButtonAppearance read FStyleAppearance write SetStyleAppearance stored IsStoredStyle;
  end;


  /// <summary>Styled category buttons component with modern appearance</summary>
  /// <remarks>
  ///   TStyledCategoryButtons is a styled alternative to TCategoryButtons that
  ///   provides modern visual appearance through the StyledComponents styling
  ///   system. Organizes buttons into collapsible categories with headers.
  ///   Supports custom button styles (StyleFamily, StyleClass, StyleAppearance),
  ///   notification badges via OnGetNotificationBadgeInfo, and all standard
  ///   category buttons features. Individual items can override the component's
  ///   default style. Use RegisterDefaultRenderingStyle to set global defaults.
  /// </remarks>
  [ComponentPlatforms(pidWin32 or pidWin64)]
  TStyledCategoryButtons = class(TCategoryButtons)
  private
    //StyledButton Attributes
    FStyleGeneration: Integer; //bumped by ApplyButtonStyle: invalidates the items' cached attributes
    FButtonStyleNormal: TStyledButtonAttributes;
    FButtonStylePressed: TStyledButtonAttributes;
    FButtonStyleSelected: TStyledButtonAttributes;
    FButtonStyleHot: TStyledButtonAttributes;
    FButtonStyleDisabled: TStyledButtonAttributes;

    //Styled Attributes
    FStyleRadius: Integer;
    FStyleShadowSize: Integer;
    FStyleBorderWidth: Integer;
    FStyleDrawType: TStyledButtonDrawType;
    FStyleRoundedCorners: TRoundedCorners;
    FStyleFamily: TStyledButtonFamily;
    FStyleClass: TStyledButtonClass;
    FStyleAppearance: TStyledButtonAppearance;
    FCustomDrawType: Boolean;
    FStyleApplied: Boolean;

    //Notification Badge event handler
    FOnGetNotificationBadgeInfo: TGetCategoryButtonsBadgeInfo;

    FCaptionAlignment: TAlignment;
    FImageAlignment: TImageAlignment;
    FImageMargins: TImageMargins;
    FSpacing: Integer;
    FFlat: Boolean;
    FButtonsCursor: TCursor;
    FCursor: TCursor;

    class var
    _DefaultStyleDrawType: TStyledButtonDrawType;
    _UseCustomDrawType: Boolean;
    _DefaultFamily: TStyledButtonFamily;
    _DefaultClass: TStyledButtonClass;
    _DefaultAppearance: TStyledButtonAppearance;
    _DefaultStyleRadius: Integer;
    _DefaultStyleBorderWidth: Integer;
    _DefaultButtonsCursor: TCursor;

    procedure ImageMarginsChange(Sender: TObject);
    function IsCustomDrawType: Boolean;
    function IsCustomRoundedCorners: Boolean;
    function IsCustomRadius: Boolean;
    function IsCustomShadowSize: Boolean;
    function IsCustomBorderWidth: Boolean;
    function ImageMarginsStored: Boolean;
    function IsStoredStyleAppearance: Boolean;
    function IsStoredStyleClass: Boolean;
    function IsStoredStyleFamily: Boolean;
    procedure SetStyleAppearance(const AValue: TStyledButtonAppearance);
    procedure SetStyleClass(const AValue: TStyledButtonClass);
    procedure SetStyleDrawType(const AValue: TStyledButtonDrawType);
    procedure SetStyleFamily(const AValue: TStyledButtonFamily);
    procedure SetStyleRadius(const AValue: Integer);
    procedure SetStyleShadowSize(const AValue: Integer);
    procedure SetStyleBorderWidth(const AValue: Integer);
    procedure SetStyleRoundedCorners(const AValue: TRoundedCorners);
    function ApplyCategoryButtonsStyle: Boolean;
    procedure SetStyleApplied(const AValue: Boolean);
    function ApplyButtonStyle: Boolean;
    function GetActiveStyleName: string;
    function AsVCLStyle: Boolean;
    function GetAsVCLComponent: Boolean;
    procedure SetAsVCLComponent(const AValue: Boolean);
    procedure ProcessButtons(AButtonProc: TButtonProc);
    procedure SetButtonStyleDisabled(const AValue: TStyledButtonAttributes);
    procedure SetButtonStyleHot(const AValue: TStyledButtonAttributes);
    procedure SetButtonStyleNormal(const AValue: TStyledButtonAttributes);
    procedure SetButtonStylePressed(const AValue: TStyledButtonAttributes);
    procedure SetButtonStyleSelected(const AValue: TStyledButtonAttributes);
    function GetDrawingStyle(const ACanvas: TCanvas;
      const AButtonState: TStyledButtonState;
      const AItem: TStyledButtonItem): TStyledButtonAttributes;
    function CalcMaxShadowSize(const AItem: TStyledButtonItem;
      const AAttributes: TStyledButtonAttributes): Integer;
    function GetShadowSizeOf(const AItem: TStyledButtonItem;
      const AAttributes: TStyledButtonAttributes): Integer;
    function GetAttributes(const AMode: TStyledButtonState): TStyledButtonAttributes;
    procedure DrawBackgroundAndBorder(const ACanvas: TCanvas;
      const ADrawRect, ADropDownRect: TRect;
      const AStyleDrawType: TStyledButtonDrawType;
      const ARadius: Single; const ARoundedCorners: TRoundedCorners;
      const AShadowSize: Integer);
    procedure DrawCaptionAndImage(const ACanvas: TCanvas; const ASurfaceRect: TRect;
      const ACaption: TCaption; const AImageIndex: Integer; const AEnabled: Boolean;
  const AMaxBorderWidth: Integer);
    procedure SetCaptionAlignment(const AValue: TAlignment);
    function GetImageSize(out AWidth, AHeight: Integer;
      out AImageList: TCustomImageList): boolean;
    procedure SetSpacing(const AValue: Integer);
    procedure SetFlat(const AValue: Boolean);
    function IsStyleEnabled: Boolean;
    procedure SetCursor(const AValue: TCursor);
    procedure SetImageAlignment(const AValue: TImageAlignment);
    function GetScaleFactor: Single;
    function CalcMaxBorderWidth(const AItem: TStyledButtonItem;
      const AAttributes: TStyledButtonAttributes): Integer;
    function GetBorderWidthOf(const AItem: TStyledButtonItem;
      const AAttributes: TStyledButtonAttributes): Integer;
    function GetButtonCategories: TStyledButtonCategories;
    procedure SetButtonCategories(const AValue: TStyledButtonCategories);
    procedure SetImageMargins(const AValue: TImageMargins);
    function IsDefaultImageMargins: Boolean;
    procedure CalcDefaultImageMargins(const AValue: TImageAlignment);
    {$IFNDEF D10_4+}
    function IsCustomStyleActive: Boolean;
    {$ENDIF}
    //Windows messages
    procedure CMStyleChanged(var Message: TMessage); message CM_STYLECHANGED;
  protected
    {$IFDEF D10_1+}
    procedure ChangeScale(M, D: Integer; isDpiChange: Boolean); override;
    {$ENDIF}
    procedure Loaded; override;

    function GetButtonCategoriesClass: TButtonCategoriesClass; override;
    function GetButtonCategoryClass: TButtonCategoryClass; override;
    function GetButtonItemClass: TButtonItemClass; override;

    procedure UpdateStyleElements; override;
    procedure DrawButton(const AButton: TButtonItem; ACanvas: TCanvas;
      ARect: TRect; AState: TButtonDrawState); override;
    procedure MouseMove(Shift: TShiftState; X: Integer; Y: Integer); override;
  public
    procedure Assign(Source: TPersistent); override;
    function StyledButtonState(const AState: TButtonDrawState): TStyledButtonState;
    class procedure RegisterDefaultRenderingStyle(
      const ADrawType: TStyledButtonDrawType;
      const AFamily: TStyledButtonFamily = DEFAULT_CLASSIC_FAMILY;
      const AClass: TStyledButtonClass = DEFAULT_WINDOWS_CLASS;
      const AAppearance: TStyledButtonAppearance = DEFAULT_APPEARANCE;
      const AStyleRadius: Integer = DEFAULT_RADIUS;
      const AStyleBorderWidth: Integer = DEFAULT_BORDER_WIDTH;
      const AButtonsCursor: TCursor = DEFAULT_CURSOR); virtual;
    procedure SetCategoryButtonsStyle(const AStyleFamily: TStyledButtonFamily;
      const AStyleClass: TStyledButtonClass;
      const AStyleAppearance: TStyledButtonAppearance);
    procedure SetBounds(ALeft, ATop, AWidth, AHeight: Integer); override;
    //Styled constructor
    constructor CreateStyled(AOwner: TComponent;
      const AFamily: TStyledButtonFamily;
      const AClass: TStyledButtonClass;
      const AAppearance: TStyledButtonAppearance); virtual;
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    property AsVCLComponent: Boolean read GetAsVCLComponent write SetAsVCLComponent stored False;
    property StyleApplied: Boolean read FStyleApplied write SetStyleApplied;
  published
    property ButtonsCursor: TCursor read FButtonsCursor write FButtonsCursor default DEFAULT_CURSOR;
    property Cursor: TCursor read FCursor write SetCursor default crDefault;
    property CaptionAlignment: TAlignment read FCaptionAlignment write SetCaptionAlignment default taLeftJustify;
    property Categories: TStyledButtonCategories read GetButtonCategories write SetButtonCategories;
    property ImageAlignment: TImageAlignment read FImageAlignment write SetImageAlignment default iaLeft;
    property ImageMargins: TImageMargins read FImageMargins write SetImageMargins stored ImageMarginsStored;
    property Flat: Boolean read FFlat write SetFlat default False;
    property Spacing: Integer read FSpacing write SetSpacing default 4;

    //StyledButton Attributes
    property ButtonStyleNormal: TStyledButtonAttributes read FButtonStyleNormal write SetButtonStyleNormal;
    property ButtonStylePressed: TStyledButtonAttributes read FButtonStylePressed write SetButtonStylePressed;
    property ButtonStyleSelected: TStyledButtonAttributes read FButtonStyleSelected write SetButtonStyleSelected;
    property ButtonStyleHot: TStyledButtonAttributes read FButtonStyleHot write SetButtonStyleHot;
    property ButtonStyleDisabled: TStyledButtonAttributes read FButtonStyleDisabled write SetButtonStyleDisabled;

    //StyledComponents Attributes
    property StyleRadius: Integer read FStyleRadius write SetStyleRadius stored IsCustomRadius;
    property StyleShadowSize: Integer read FStyleShadowSize write SetStyleShadowSize stored IsCustomShadowSize;
    property StyleBorderWidth: Integer read FStyleBorderWidth write SetStyleBorderWidth stored IsCustomBorderWidth;
    property StyleDrawType: TStyledButtonDrawType read FStyleDrawType write SetStyleDrawType stored IsCustomDrawType;
    property StyleRoundedCorners: TRoundedCorners read FStyleRoundedCorners write SetStyleRoundedCorners stored IsCustomRoundedCorners;
    property StyleFamily: TStyledButtonFamily read FStyleFamily write SetStyleFamily stored IsStoredStyleFamily;
    property StyleClass: TStyledButtonClass read FStyleClass write SetStyleClass stored IsStoredStyleClass;
    property StyleAppearance: TStyledButtonAppearance read FStyleAppearance write SetStyleAppearance stored IsStoredStyleAppearance;

    //Notification Badge Info Event Handler
    property OnGetNotificationBadgeInfo: TGetCategoryButtonsBadgeInfo read FOnGetNotificationBadgeInfo write FOnGetNotificationBadgeInfo;
  end;

implementation

uses
  Vcl.Consts
  , Vcl.Forms
  , System.Types
  , System.RTLConsts
  ;

const
  DEFAULT_IMAGE_HMARGIN = 2;
  DEFAULT_IMAGE_VMARGIN = 2;

{ TStyledCategoryButtons }

constructor TStyledCategoryButtons.CreateStyled(AOwner: TComponent;
  const AFamily: TStyledButtonFamily; const AClass: TStyledButtonClass;
  const AAppearance: TStyledButtonAppearance);
begin
//  Assert(Assigned(AOwner));
  inherited Create(AOwner);

  //new properties for StyledCategoryButtons
  FCaptionAlignment := taLeftJustify;
  FSpacing := 4;
  FFlat := False;
  FImageAlignment := iaLeft;
  FButtonsCursor := _DefaultButtonsCursor;
  FImageMargins := TImageMargins.Create;
  FImageMargins.Left := 2;
  FImageMargins.OnChange := ImageMarginsChange;

  FButtonStyleNormal := TStyledButtonAttributes.Create(Self);
  FButtonStyleNormal.Name := 'Normal';
  FButtonStylePressed := TStyledButtonAttributes.Create(Self);
  FButtonStylePressed.Name := 'Pressed';
  FButtonStyleSelected := TStyledButtonAttributes.Create(Self);
  FButtonStyleSelected.Name := 'Selected';
  FButtonStyleHot := TStyledButtonAttributes.Create(Self);
  FButtonStyleHot.Name := 'Hot';
  FButtonStyleDisabled := TStyledButtonAttributes.Create(Self);
  FButtonStyleDisabled.Name := 'Disabled';

  FStyleDrawType := _DefaultStyleDrawType;
  FStyleRadius := _DefaultStyleRadius;
  FStyleShadowSize := DEFAULT_SHADOW_SIZE;
  FStyleBorderWidth := _DefaultStyleBorderWidth;
  FStyleRoundedCorners := ALL_ROUNDED_CORNERS;
  FStyleFamily := AFamily;
  FStyleClass := AClass;
  FStyleAppearance := AAppearance;
end;

procedure TStyledCategoryButtons.CMStyleChanged(var Message: TMessage);
begin
  inherited;
  ApplyButtonStyle;
end;

{$IFDEF D10_1+}
procedure TStyledCategoryButtons.ChangeScale(M, D: Integer;
  isDpiChange: Boolean);
begin
  inherited;
  {$IFNDEF D10_4+}
  //Fixed in Delphi 10.4
  ButtonWidth := MulDiv(ButtonWidth, M, D);
  ButtonHeight := MulDiv(ButtonHeight, M, D);
  Resize;
  UpdateAllButtons;
  {$ENDIF}
end;
{$ENDIF}

constructor TStyledCategoryButtons.Create(AOwner: TComponent);
begin
  CreateStyled(AOwner,
    _DefaultFamily,
    _DefaultClass,
    _DefaultAppearance);
end;

destructor TStyledCategoryButtons.Destroy;
begin
  FreeAndNil(FImageMargins);
  FreeAndNil(FButtonStyleNormal);
  FreeAndNil(FButtonStylePressed);
  FreeAndNil(FButtonStyleSelected);
  FreeAndNil(FButtonStyleHot);
  FreeAndNil(FButtonStyleDisabled);
  inherited Destroy;
end;

function TStyledCategoryButtons.GetScaleFactor: Single;
begin
  Result := {$IFDEF D10_3+}ScaleFactor{$ELSE}1{$ENDIF};
end;

procedure TStyledCategoryButtons.DrawBackgroundAndBorder(
  const ACanvas: TCanvas; const ADrawRect, ADropDownRect: TRect;
  const AStyleDrawType: TStyledButtonDrawType;
  const ARadius: Single; const ARoundedCorners: TRoundedCorners;
  const AShadowSize: Integer);
var
  LButtonOffset: Integer;
  LDropDownRect: TRect;
  LScaleFactor: Single;
begin
  LScaleFactor := GetScaleFactor;
  LDropDownRect := ADropDownRect;
  //Draw the shadow (outside the face, inside the item) and the Button Shape
  if (AShadowSize > 0) and (ACanvas.Brush.Style = bsSolid) then
    CanvasDrawShadow(ACanvas, ADrawRect, AStyleDrawType,
      ARadius*LScaleFactor, ARoundedCorners, AShadowSize);
  CanvasDrawshape(ACanvas, ADrawRect, AStyleDrawType,
    ARadius*LScaleFactor, ARoundedCorners);

  //Draw Bar and Triangle
  if LDropDownRect.Width > 0 then
  begin
    if not (AStyleDrawType in [btRounded, btEllipse]) then
    begin
      CanvasDrawBar(ACanvas, LDropDownRect,
        LScaleFactor,
        ACanvas.Pen.Color);
      CanvasDrawTriangle(ACanvas, LDropDownRect,
        LScaleFactor,
        ACanvas.Font.Color);
    end
    else
    begin
      LButtonOffset := LDropDownRect.Height div 8;
      LDropDownRect.Left := LDropDownRect.Left - LButtonOffset;
      LDropDownRect.Right := LDropDownRect.Right - LButtonOffset;
      CanvasDrawTriangle(ACanvas, LDropDownRect,
        LScaleFactor,
        ACanvas.Font.Color);
    end;
  end;
end;

function TStyledCategoryButtons.GetImageSize(out AWidth, AHeight: Integer;
  out AImageList: TCustomImageList): boolean;
begin
  AWidth := 0;
  AHeight := 0;
  //Return True if using ImageList
  if Assigned(Images) then
  begin
    AWidth := Images.Width;
    AHeight := Images.Height;
    Result := True;
  end
  else
    Result := False;
end;

procedure TStyledCategoryButtons.DrawCaptionAndImage(
  const ACanvas: TCanvas; const ASurfaceRect: TRect;
  const ACaption: TCaption; const AImageIndex: Integer; const AEnabled: Boolean;
  const AMaxBorderWidth: Integer);
var
  LTextFlags: Cardinal;
  LImageRect, LTextRect: TRect;
  LImageList: TCustomImageList;
  LImageWidth, LImageHeight: Integer;
  LUseImageList: Boolean;
begin
  if boShowCaptions in ButtonOptions then
  begin
    case FCaptionAlignment of
      taLeftJustify: LTextFlags := DT_NOCLIP or DT_LEFT or DT_VCENTER;
      taRightJustify: LTextFlags := DT_NOCLIP or DT_RIGHT or DT_VCENTER;
    else
      LTextFlags := DT_NOCLIP or DT_CENTER or DT_VCENTER;
    end;
    LTextFlags := DrawTextBiDiModeFlags(LTextFlags);
    (*
    if FWordWrap then
      LTextFlags := LTextFlags or DT_WORDBREAK;
    *)
  end
  else
  begin
    LTextFlags := DT_NOCLIP or DT_CENTER or DT_VCENTER;
  end;
  LUseImageList := GetImageSize(LImageWidth, LImageHeight, LImageList);

  //Calculate LTextRect and LImageRect using ImageMargins and ImageAlignment
  CalcImageAndTextRect(ASurfaceRect, ACaption, LTextRect, LImageRect,
    LImageWidth, LImageHeight, FImageAlignment, FImageMargins,
    AMaxBorderWidth, GetScaleFactor);

  if LUseImageList and not Assigned(OnDrawIcon) then
  begin
    //Uses an ImageList to draw the Icon; AEnabled carries the per-item state so
    //a disabled item's icon is greyed.
    Images.Draw(ACanvas, LImageRect.Left, LImageRect.Top,
      AImageIndex, AEnabled);
  end;

  if boShowCaptions in ButtonOptions then
    DrawButtonText(ACanvas, ACaption, FCaptionAlignment, FSpacing,
      AMaxBorderWidth, LTextRect, LTextFlags, True);
end;

{$IFNDEF D10_4+}
function TStyledCategoryButtons.IsCustomStyleActive: Boolean;
begin
  Result := False;
end;
{$ENDIF}

function TStyledCategoryButtons.StyledButtonState(
  const AState: TButtonDrawState): TStyledButtonState;
begin
  //Calculate Styled State based on State. Disabled must win over hot/selection,
  //so test it first (otherwise a stale selection hides the disabled look).
  if not Enabled then
    Result := bsmDisabled
  else if (bdsHot in AState) and not (bdsDown in AState) then
    Result := bsmHot
  else if bdsDown in AState then
    Result := bsmPressed
  else if (bdsFocused in AState) or (bdsSelected in AState) then
    Result := bsmSelected
  else
    Result := bsmNormal;
end;

procedure TStyledCategoryButtons.DrawButton(const AButton: TButtonItem;
  ACanvas: TCanvas; ARect: TRect; AState: TButtonDrawState);
var
  LSurfaceRect: TRect;
  LOldFontName: TFontName;
  LOldFontColor: TColor;
  LOldFontStyle: TFontStyles;
  LOldParentFont: boolean;
  LOldBrushStyle: TBrushStyle;
  LOldPenWidth: Integer;
  LStyle: TCustomStyleServices;
  LState: TStyledButtonState;
  LDetails: TThemedElementDetails;
  LButtonItem: TStyledButtonItem;
  LDropDownRect: TRect;
  LColor: TColor;
  LBadgeSize: TNotificationBadgeSize;
  LBadgePosition: TNotificationBadgePosition;
  LBadgeColor: TColor;
  LBadgeFontColor: TColor;
  LBadgeFontStyle: TFontStyles;
  LBadgeContent: string;
  LButtonItemEnabled: Boolean;
  LDrawAttributes: TStyledButtonAttributes;
  LFaceRect: TRect;
  LShadowSize: Integer;
begin
  //Do not call inherited
  LButtonItem := AButton as TStyledButtonItem;
  Assert(Assigned(LButtonItem));

  if Assigned(OnDrawButton) and (not (csDesigning in ComponentState)) then
    OnDrawButton(Self, LButtonItem, ACanvas, ARect, AState)
  else
  begin
    LState := StyledButtonState(AState);
    //Honour the per-item Enabled: a disabled item must render greyed and win
    //over hot/selection, matching the stock TCategoryButtons renderer.
    {$IFDEF D13+}
    LButtonItemEnabled := LButtonItem.Enabled;
    {$ELSE}
    LButtonItemEnabled := True;
    {$ENDIF}
    if not LButtonItemEnabled then
      LState := bsmDisabled;

    LOldParentFont := ParentFont;
    LOldFontName := ACanvas.Font.Name;
    LOldFontColor := ACanvas.Font.Color;
    LOldFontStyle := ACanvas.Font.Style;
    LOldBrushStyle := ACanvas.Brush.Style;
    LOldPenWidth := ACanvas.Pen.Width;
    try
      LDrawAttributes := GetDrawingStyle(ACanvas, LState, LButtonItem);
      //the face is reduced by the (scaled) shadow: the shadow is drawn inside the item
      LShadowSize := Max(0, Round(CalcMaxShadowSize(LButtonItem, LDrawAttributes) * GetScaleFactor));
      LFaceRect := CalcShadowFaceRect(ARect, LShadowSize);
      LShadowSize := Max(0, Round(GetShadowSizeOf(LButtonItem, LDrawAttributes) * GetScaleFactor));
      if (LShadowSize > 0) and (LFaceRect.Width = ARect.Width) and (LFaceRect.Height = ARect.Height) then
        LShadowSize := 0; //too small for the shadow

      //At the moment, no DropDown for Buttons
      LDropDownRect := TRect.Create(0,0,0,0);

      if FFlat then
      begin
        LStyle := StyleServices{$IFDEF D10_4+}(Self){$ENDIF};
        if (LState in [bsmDisabled, bsmNormal]) and IsStyleEnabled then
        begin
          if (bdsSelected in AState) or (bdsDown in AState) then
            LDetails := LStyle.GetElementDetails(tcbButtonSelected)
          else if bdsHot in AState then
            LDetails := LStyle.GetElementDetails(tcbButtonHot)
          else
            LDetails := LStyle.GetElementDetails(tcbButtonNormal);

          if not (IsCustomStyleActive and not (seFont in StyleElements)) and
             LStyle.GetElementColor(LDetails, ecTextColor, LColor) and (LColor <> clNone) then
            ACanvas.Font.Color := LColor;
        end;

        //Don't draw button Face for Flat Normal/disabled Button
        if LState in [bsmDisabled, bsmNormal] then
          ACanvas.Brush.Style := bsClear;
      end;

      if Assigned(OnBeforeDrawButton) then
        OnBeforeDrawButton(Self, LButtonItem, ACanvas, ARect, AState);

      DrawBackgroundAndBorder(ACanvas, LFaceRect, LDropDownRect,
        LButtonItem.StyleDrawType, LButtonItem.StyleRadius, LButtonItem.StyleRoundedCorners,
        LShadowSize);

      LSurfaceRect := LFaceRect;
      if LDropDownRect.Width <> 0 then
        Dec(LSurfaceRect.Right, LDropDownRect.Width);

      DrawCaptionAndImage(ACanvas, LSurfaceRect, LButtonItem.Caption,
        LButtonItem.ImageIndex, Enabled and LButtonItemEnabled,
        CalcMaxBorderWidth(LButtonItem, LDrawAttributes));

      { Draw the icon - prefer the event }
      if Assigned(OnDrawIcon) then
        OnDrawIcon(Self, LButtonItem, ACanvas, LSurfaceRect, AState, FSpacing);

      LSurfaceRect := ClientRect;

      //Get Notification Badge Infos by Event Handler
      if Assigned(FOnGetNotificationBadgeInfo) then
      begin
        LBadgeSize := nbsNormal;
        LBadgePosition := nbpTopRight;
        LBadgeColor := DEFAULT_BADGE_COLOR;
        LBadgeFontColor := DEFAULT_BADGE_FONT_COLOR;
        LBadgeContent := '';
        LBadgeFontStyle := [fsBold];
        FOnGetNotificationBadgeInfo(
          AButton.Category.Index, AButton.Index,
          LBadgeContent, LBadgeSize, LBadgePosition,
          LBadgeColor, LBadgeFontColor, LBadgeFontStyle);
        if LBadgeContent <> '' then
        begin
          DrawButtonNotificationBadge(ACanvas, ARect, GetScaleFactor,
            LBadgeContent, LBadgeSize, LBadgePosition,
            LBadgeColor, LBadgeFontColor, LBadgeFontStyle);
        end;
      end;
  (*
      { Show insert indications }
      if [bdsInsertLeft, bdsInsertTop, bdsInsertRight, bdsInsertBottom] * State <> [] then
      begin
        ACanvas.Brush.Color := GetShadowColor(EdgeColor);
        InsertIndication := Rect;
        if bdsInsertLeft in State then
        begin
          Dec(InsertIndication.Left, 2);
          InsertIndication.Right := InsertIndication.Left + 2;
        end
        else if bdsInsertTop in State then
        begin
          Dec(InsertIndication.Top);
          InsertIndication.Bottom := InsertIndication.Top + 2;
        end
        else if bdsInsertRight in State then
        begin
          Inc(InsertIndication.Right, 2);
          InsertIndication.Left := InsertIndication.Right - 2;
        end
        else if bdsInsertBottom in State then
        begin
          Inc(InsertIndication.Bottom);
          InsertIndication.Top := InsertIndication.Bottom - 2;
        end;
        ACanvas.FillRect(InsertIndication);
        ACanvas.Brush.Color := FillColor;
      end;
  *)

      if Assigned(OnAfterDrawButton) then
        OnAfterDrawButton(Self, LButtonItem, ACanvas, ARect, AState);
    finally
      //Restore original values
      ACanvas.Font.Name := LOldFontName;
      ACanvas.Font.Color := LOldFontColor;
      ACanvas.Font.Style := LOldFontStyle;
      ACanvas.Brush.Style := LOldBrushStyle;
      ACanvas.Pen.Width := LOldPenWidth;
      //ACanvas.Brush.Color := Color;
      if LOldParentFont then
        ParentFont := LOldParentFont;
    end;
  end;
end;

procedure TStyledCategoryButtons.SetBounds(ALeft, ATop, AWidth, AHeight: Integer);
begin
  inherited;
end;

procedure TStyledCategoryButtons.ImageMarginsChange(Sender: TObject);
begin
  Invalidate;
end;

function TStyledCategoryButtons.IsDefaultImageMargins: Boolean;
begin
  //Default image margins: when all margins are zero except for
  case FImageAlignment of
    iaLeft: Result := (FImageMargins.Left = DEFAULT_IMAGE_HMARGIN) and
      (FImageMargins.Top = 0) and (FImageMargins.Right = 0) and (FImageMargins.Bottom = 0);
    iaRight: Result := (FImageMargins.Right = DEFAULT_IMAGE_HMARGIN) and
      (FImageMargins.Top = 0) and (FImageMargins.Left = 0) and (FImageMargins.Bottom = 0);
    iaTop: Result := (FImageMargins.Top = DEFAULT_IMAGE_VMARGIN) and
      (FImageMargins.Left = 0) and (FImageMargins.Right = 0) and (FImageMargins.Bottom = 0);
    iaBottom: Result := (FImageMargins.Bottom = DEFAULT_IMAGE_VMARGIN) and
      (FImageMargins.Left = 0) and (FImageMargins.Right = 0) and (FImageMargins.Top = 0);
    iaCenter: Result := (FImageMargins.Bottom = 0) and
      (FImageMargins.Left = 0) and (FImageMargins.Right = 0) and (FImageMargins.Top = 0);
  else
    Result := False;
  end;
end;

procedure TStyledCategoryButtons.CalcDefaultImageMargins(const AValue: TImageAlignment);

  function AdJustMargin(const AMargin, AOffset: Integer): Integer;
  begin
    Result := AMargin + Round(AOffset*GetScaleFactor);
  end;

begin
  if IsDefaultImageMargins then
  begin
    FImageMargins.Left := 0;
    FImageMargins.Right := 0;
    FImageMargins.Top := 0;
    FImageMargins.Bottom := 0;
    case AValue of
      iaLeft: FImageMargins.Left := AdJustMargin(FImageMargins.Left, DEFAULT_IMAGE_HMARGIN);
      iaRight: FImageMargins.Right := AdJustMargin(FImageMargins.Right, DEFAULT_IMAGE_HMARGIN);
      iaTop: FImageMargins.Top := AdJustMargin(FImageMargins.Top, DEFAULT_IMAGE_VMARGIN);
      iaBottom: FImageMargins.Bottom := AdJustMargin(FImageMargins.Bottom, DEFAULT_IMAGE_VMARGIN);
    end;
  end;
end;

function TStyledCategoryButtons.ImageMarginsStored: Boolean;
begin
  Result := not IsDefaultImageMargins;
end;

function TStyledCategoryButtons.IsCustomDrawType: Boolean;
begin
  Result := FCustomDrawType;
end;

function TStyledCategoryButtons.IsCustomRoundedCorners: Boolean;
begin
  Result := StyleRoundedCorners <> ALL_ROUNDED_CORNERS;
end;

function TStyledCategoryButtons.IsCustomRadius: Boolean;
begin
  Result := StyleRadius <> DEFAULT_RADIUS;
end;

function TStyledCategoryButtons.IsCustomShadowSize: Boolean;
begin
  Result := StyleShadowSize <> DEFAULT_SHADOW_SIZE;
end;

function TStyledCategoryButtons.IsCustomBorderWidth: Boolean;
begin
  Result := StyleBorderWidth <> DEFAULT_BORDER_WIDTH;
end;

function TStyledCategoryButtons.IsStoredStyleAppearance: Boolean;
var
  LClass: TStyledButtonClass;
  LAppearance: TStyledButtonAppearance;
  LButtonFamily: TButtonFamily;
begin
  StyleFamilyCheckAttributes(FStyleFamily, LClass, LAppearance, LButtonFamily);
  Result := FStyleAppearance <> LAppearance;
end;

function TStyledCategoryButtons.IsStoredStyleClass: Boolean;
var
  LClass: TStyledButtonClass;
  LAppearance: TStyledButtonAppearance;
  LButtonFamily: TButtonFamily;
begin
  StyleFamilyCheckAttributes(FStyleFamily, LClass, LAppearance, LButtonFamily);

  if AsVCLStyle then
  begin
    Result := (FStyleClass <> GetActiveStyleName)
      and not SameText(FStyleClass, 'Windows');
  end
  else
    Result := FStyleClass <> LClass;
end;

function TStyledCategoryButtons.IsStoredStyleFamily: Boolean;
begin
  Result := FStyleFamily <> DEFAULT_CLASSIC_FAMILY;
end;

procedure TStyledCategoryButtons.Loaded;
begin
  inherited;
  if not FStyleApplied (*and not HasCustomAttributes*) then
  begin
    StyleFamilyUpdateAttributes(
      FStyleFamily, FStyleClass, FStyleAppearance,
      FButtonStyleNormal, FButtonStylePressed, FButtonStyleSelected,
      FButtonStyleHot, FButtonStyleDisabled);
    StyleApplied := ApplyButtonStyle;
  end;
end;

procedure TStyledCategoryButtons.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  LButtonItem: TButtonItem;
begin
  inherited;
  LButtonItem := GetButtonAt(X, Y);
  if Assigned(LButtonItem) then
    inherited Cursor := FButtonsCursor
  else
    inherited Cursor := FCursor;
end;

class procedure TStyledCategoryButtons.RegisterDefaultRenderingStyle(
  const ADrawType: TStyledButtonDrawType; const AFamily: TStyledButtonFamily;
  const AClass: TStyledButtonClass; const AAppearance: TStyledButtonAppearance;
  const AStyleRadius: Integer; const AStyleBorderWidth: Integer;
  const AButtonsCursor: TCursor);
begin
  if AStyleBorderWidth < DEFAULT_BORDER_WIDTH then
    raise EArgumentException.Create(SInvalidProperty);
  _DefaultStyleDrawType := ADrawType;
  _UseCustomDrawType := True;
  _DefaultFamily := AFamily;
  _DefaultClass := AClass;
  _DefaultAppearance := AAppearance;
  _DefaultStyleRadius := AStyleRadius;
  _DefaultStyleBorderWidth := AStyleBorderWidth;
  _DefaultButtonsCursor := AButtonsCursor;
end;

function TStyledCategoryButtons.ApplyButtonStyle: Boolean;
var
  LButtonFamily: TButtonFamily;
  LStyleClass: TStyledButtonClass;
  LStyleAppearance: TStyledButtonAppearance;
begin
  Inc(FStyleGeneration); //the items re-resolve their cached attributes
  if AsVCLStyle then
  begin
    //if StyleElements contains seClient then use
    //VCL Style assigned to Button or Global VCL Style
    if seBorder in StyleElements then
      LStyleAppearance := DEFAULT_APPEARANCE;
    LStyleClass := GetActiveStyleName;
  end
  else
  begin
    LStyleClass := FStyleClass;
    LStyleAppearance := FStyleAppearance;
  end;
  Result := StyleFamilyCheckAttributes(FStyleFamily,
    LStyleClass, LStyleAppearance, LButtonFamily);
  if Result (*or (csDesigning in ComponentState)*) then
  begin
    StyleFamilyUpdateAttributes(
      FStyleFamily,
      LStyleClass,
      LStyleAppearance,
      FButtonStyleNormal,
      FButtonStylePressed,
      FButtonStyleSelected,
      FButtonStyleHot,
      FButtonStyleDisabled);
  end;
  StyleClass := LStyleClass;
  StyleAppearance := LStyleAppearance;
  if Result then
    Invalidate;
end;

procedure TStyledCategoryButtons.Assign(Source: TPersistent);
begin
  inherited Assign(Source);
  if Source is TStyledCategoryButtons then
  begin
    FStyleFamily := TStyledCategoryButtons(Source).FStyleFamily;
    FStyleClass := TStyledCategoryButtons(Source).FStyleClass;
    FStyleAppearance := TStyledCategoryButtons(Source).FStyleAppearance;
    FStyleRadius := TStyledCategoryButtons(Source).FStyleRadius;
    FStyleShadowSize := TStyledCategoryButtons(Source).FStyleShadowSize;
    FStyleBorderWidth := TStyledCategoryButtons(Source).FStyleBorderWidth;
    FStyleRoundedCorners := TStyledCategoryButtons(Source).FStyleRoundedCorners;
    FStyleDrawType := TStyledCategoryButtons(Source).FStyleDrawType;
    FButtonsCursor := TStyledCategoryButtons(Source).FButtonsCursor;
    Invalidate;
  end;
end;

function TStyledCategoryButtons.AsVCLStyle: Boolean;
begin
  Result := (StyleFamily = DEFAULT_CLASSIC_FAMILY) and
    (seClient in StyleElements);
end;

function TStyledCategoryButtons.GetAsVCLComponent: Boolean;
begin
  Result := (StyleFamily = DEFAULT_CLASSIC_FAMILY) and
    (seClient in StyleElements) and
    (FStyleClass = GetActiveStyleName);
end;

function TStyledCategoryButtons.GetButtonCategoriesClass: TButtonCategoriesClass;
begin
  Result := TStyledButtonCategories;
end;

function TStyledCategoryButtons.GetButtonCategoryClass: TButtonCategoryClass;
begin
  Result := TStyledButtonCategory;
end;

function TStyledCategoryButtons.GetButtonItemClass: TButtonItemClass;
begin
  Result := TStyledButtonItem;
end;

procedure TStyledCategoryButtons.SetAsVCLComponent(const AValue: Boolean);
begin
  if AValue <> GetAsVCLComponent then
  begin
    if AValue then
    begin
      FStyleFamily := DEFAULT_CLASSIC_FAMILY;
      FStyleClass := DEFAULT_WINDOWS_CLASS;
      FStyleAppearance := DEFAULT_APPEARANCE;
      StyleElements := StyleElements + [seClient];
      FCustomDrawType := False;
    end
    else if FStyleFamily = DEFAULT_CLASSIC_FAMILY then
    begin
      StyleElements := StyleElements - [seClient];
    end;
    UpdateStyleElements;
  end;
end;

procedure TStyledCategoryButtons.UpdateStyleElements;
var
  LStyleClass: TStyledButtonClass;
begin
  if AsVCLStyle then
  begin
    //if StyleElements contains seClient then Update style
    //as VCL Style assigned to CategoryButtons or Global VCL Style
    if seBorder in StyleElements then
      StyleAppearance := DEFAULT_APPEARANCE;
    LStyleClass := GetActiveStyleName;
    FStyleClass := LStyleClass;
    StyleApplied := ApplyCategoryButtonsStyle;
  ProcessButtons(
    procedure (ABtn: TStyledButtonItem)
    begin
      //ABtn.UpdateStyleElements;
      ABtn.StyleDrawType := Self.StyleDrawType;
    end);
  end;
  inherited;
end;

function TStyledCategoryButtons.ApplyCategoryButtonsStyle: Boolean;
var
  LButtonFamily: TButtonFamily;
begin
  Result := StyleFamilyCheckAttributes(FStyleFamily,
    FStyleClass, FStyleAppearance, LButtonFamily);
  if Result or (csDesigning in ComponentState) then
  begin
    StyleFamilyUpdateAttributes(
      FStyleFamily,
      FStyleClass,
      FstyleAppearance,
      FButtonStyleNormal,
      FButtonStylePressed,
      FButtonStyleSelected,
      FButtonStyleHot,
      FButtonStyleDisabled);
  end;
  Invalidate;
end;

procedure TStyledCategoryButtons.SetSpacing(const AValue: Integer);
begin
  if FSpacing <> AValue then
  begin
    FSpacing := AValue;
    Invalidate;
  end;
end;

procedure TStyledCategoryButtons.SetStyleAppearance(
  const AValue: TStyledButtonAppearance);
var
  LValue: TStyledButtonAppearance;
begin
  LValue := AValue;
  if LValue = '' then
    LValue := DEFAULT_APPEARANCE;
  if (FStyleAppearance <> LValue) or not FStyleApplied then
  begin
    if not (csLoading in ComponentState) then
    begin
      ProcessButtons(
        procedure (ABtn: TStyledButtonItem)
        begin
          if ABtn.StyleAppearance = StyleAppearance then
            ABtn.StyleAppearance := LValue;
        end);
    end;
    FStyleAppearance := LValue;
    StyleApplied := ApplyCategoryButtonsStyle;
  end;
end;

procedure TStyledCategoryButtons.SetStyleApplied(const AValue: Boolean);
begin
  FStyleApplied := AValue and (Categories.Count > 0) and
    not (csLoading in ComponentState);
  if FStyleApplied then
  begin
    if not (csLoading in ComponentState) then
    begin
      ProcessButtons(
        procedure (ABtn: TStyledButtonItem)
        begin
          ABtn.LoadDefaultStyles;
        end);
    end;
  end;
end;

procedure TStyledCategoryButtons.SetStyleClass(const AValue: TStyledButtonClass);
var
  LValue: TStyledButtonClass;
begin
  LValue := AValue;
  if LValue = '' then
    LValue := DEFAULT_WINDOWS_CLASS;
  if (LValue <> Self.FStyleClass) or not FStyleApplied then
  begin
    if not (csLoading in ComponentState) then
    begin
      ProcessButtons(
        procedure (ABtn: TStyledButtonItem)
        begin
          if ABtn.StyleClass = StyleClass then
            ABtn.StyleClass := LValue;
        end);
    end;
    FStyleClass := LValue;
    StyleApplied := ApplyCategoryButtonsStyle;
//    if (FStyleFamily = DEFAULT_CLASSIC_FAMILY) and
//      (LValue <> 'Windows') then
//      StyleElements := [seFont, seBorder];
  end;
end;

procedure TStyledCategoryButtons.SetStyleDrawType(const AValue: TStyledButtonDrawType);
begin
  FCustomDrawType := True;
  if FStyleDrawType <> AValue then
  begin
    ProcessButtons(
      procedure (ABtn: TStyledButtonItem)
      begin
        if ABtn.StyleDrawType = StyleDrawType then
          ABtn.StyleDrawType := AValue;
      end);
    FStyleDrawType := AValue;
    StyleApplied := ApplyCategoryButtonsStyle;
  end;
end;

procedure TStyledCategoryButtons.SetStyleFamily(const AValue: TStyledButtonFamily);
var
  LValue: TStyledButtonFamily;
begin
  LValue := AValue;
  if LValue = '' then
    LValue := DEFAULT_CLASSIC_FAMILY;
  //Reject an unregistered family: raise at design time / direct assignment, but
  //fall back to Classic while a deployed form is streaming.
  if not StyleFamilyExists(LValue) then
  begin
    if StyleFamilyLoadingFallback(Self) then
      LValue := DEFAULT_CLASSIC_FAMILY
    else
      raise EStyledAttributesException.CreateFmt(ERROR_FAMILY_NOT_FOUND, [LValue]);
  end;
  if (LValue <> Self.FStyleFamily) or not FStyleApplied then
  begin
    if not (csLoading in ComponentState) then
    begin
      ProcessButtons(
        procedure (ABtn: TStyledButtonItem)
        begin
          if ABtn.StyleFamily = FStyleFamily then
            ABtn.StyleFamily := LValue;
        end);
    end;
    FStyleFamily := LValue;
    StyleApplied := ApplyCategoryButtonsStyle;
  end;
  if FStyleFamily = DEFAULT_CLASSIC_FAMILY then
    StyleElements := [seFont, seClient, seBorder];
end;

procedure TStyledCategoryButtons.SetStyleShadowSize(const AValue: Integer);
begin
  if FStyleShadowSize <> AValue then
  begin
    if AValue < DEFAULT_SHADOW_SIZE then
      raise EReadError.create(SInvalidProperty);
    ProcessButtons(
      procedure (ABtn: TStyledButtonItem)
      begin
        if ABtn.StyleShadowSize = FStyleShadowSize then
          ABtn.StyleShadowSize := AValue;
      end);
    FStyleShadowSize := AValue;
    StyleApplied := ApplyCategoryButtonsStyle;
  end;
end;

procedure TStyledCategoryButtons.SetStyleBorderWidth(const AValue: Integer);
begin
  if FStyleBorderWidth <> AValue then
  begin
    if AValue < DEFAULT_BORDER_WIDTH then
      raise EReadError.create(SInvalidProperty);
    ProcessButtons(
      procedure (ABtn: TStyledButtonItem)
      begin
        if ABtn.StyleBorderWidth = FStyleBorderWidth then
          ABtn.StyleBorderWidth := AValue;
      end);
    FStyleBorderWidth := AValue;
    StyleApplied := ApplyCategoryButtonsStyle;
  end;
end;

procedure TStyledCategoryButtons.SetStyleRadius(const AValue: Integer);
begin
  if FStyleRadius <> AValue then
  begin
    if AValue <= 0 then
      raise EReadError.create(SInvalidProperty);
    ProcessButtons(
      procedure (ABtn: TStyledButtonItem)
      begin
        if ABtn.StyleRadius = FStyleRadius then
          ABtn.StyleRadius := AValue;
      end);
    FStyleRadius := AValue;
    StyleApplied := ApplyCategoryButtonsStyle;
  end;
end;

procedure TStyledCategoryButtons.SetStyleRoundedCorners(
  const AValue: TRoundedCorners);
begin
  if FStyleRoundedCorners <> AValue then
  begin
    ProcessButtons(
      procedure (ABtn: TStyledButtonItem)
      begin
        if ABtn.StyleRoundedCorners = FStyleRoundedCorners then
          ABtn.StyleRoundedCorners := AValue;
      end);
    FStyleRoundedCorners := AValue;
    StyleApplied := ApplyCategoryButtonsStyle;
  end;
end;

procedure TStyledCategoryButtons.SetCategoryButtonsStyle(
  const AStyleFamily: TStyledButtonFamily;
  const AStyleClass: TStyledButtonClass;
  const AStyleAppearance: TStyledButtonAppearance);
begin
  StyleFamily := AStyleFamily;
  StyleClass := AStyleClass;
  StyleAppearance := AStyleAppearance;
  if not ApplyCategoryButtonsStyle then
    raise EStyledCategoryButtonsError.CreateFmt(ERROR_SETTING_CATEGORYBUTTONS_STYLE,
      [AStyleFamily, AStyleClass, AStyleAppearance]);
end;

procedure TStyledCategoryButtons.SetButtonStyleDisabled(
  const AValue: TStyledButtonAttributes);
begin
  //Copy into the owned sub-object instead of swapping the pointer (which would
  //alias/double-free another component's attributes). Comparing values (not
  //pointers) also makes this a real no-change guard; nil is a safe no-op.
  if Assigned(AValue) and not SameStyledButtonStyle(FButtonStyleDisabled, AValue) then
  begin
    FButtonStyleDisabled.Assign(AValue);
    Invalidate;
  end;
end;

procedure TStyledCategoryButtons.SetButtonStyleHot(
  const AValue: TStyledButtonAttributes);
begin
  if Assigned(AValue) and not SameStyledButtonStyle(FButtonStyleHot, AValue) then
  begin
    FButtonStyleHot.Assign(AValue);
    Invalidate;
  end;
end;

procedure TStyledCategoryButtons.SetButtonStyleNormal(
  const AValue: TStyledButtonAttributes);
begin
  if Assigned(AValue) and not SameStyledButtonStyle(FButtonStyleNormal, AValue) then
  begin
    FButtonStyleNormal.Assign(AValue);
    Invalidate;
  end;
end;

procedure TStyledCategoryButtons.SetButtonStylePressed(
  const AValue: TStyledButtonAttributes);
begin
  if Assigned(AValue) and not SameStyledButtonStyle(FButtonStylePressed, AValue) then
  begin
    FButtonStylePressed.Assign(AValue);
    Invalidate;
  end;
end;

procedure TStyledCategoryButtons.SetButtonStyleSelected(
  const AValue: TStyledButtonAttributes);
begin
  if Assigned(AValue) and not SameStyledButtonStyle(FButtonStyleSelected, AValue) then
  begin
    FButtonStyleSelected.Assign(AValue);
    Invalidate;
  end;
end;

procedure TStyledCategoryButtons.SetCaptionAlignment(const AValue: TAlignment);
begin
  if FCaptionAlignment <> AValue then
  begin
    FCaptionAlignment := AValue;
    Invalidate;
  end;
end;

procedure TStyledCategoryButtons.SetCursor(const AValue: TCursor);
begin
  inherited Cursor := AValue;
  FCursor := AValue;
end;

procedure TStyledCategoryButtons.SetFlat(const AValue: Boolean);
begin
  if FFlat <> AValue then
  begin
    FFlat := AValue;
    Invalidate;
  end;
end;

procedure TStyledCategoryButtons.SetButtonCategories(const AValue: TStyledButtonCategories);
begin
  inherited Categories := AValue;
end;

procedure TStyledCategoryButtons.SetImageAlignment(const AValue: TImageAlignment);
begin
  if FImageAlignment <> AValue then
  begin
    CalcDefaultImageMargins(AValue);
    FImageAlignment := AValue;
    if Images <> nil then
      Invalidate;
  end;
end;

procedure TStyledCategoryButtons.SetImageMargins(const AValue: TImageMargins);
begin
  FImageMargins.Assign(AValue);
end;

function TStyledCategoryButtons.GetActiveStyleName: string;
begin
  Result := Vcl.ButtonStylesAttributes.GetActiveStyleName(Self);
end;

function TStyledCategoryButtons.GetAttributes(const AMode: TStyledButtonState): TStyledButtonAttributes;
begin
  case Amode of
    bsmPressed: Result := FButtonStylePressed;
    bsmSelected: Result := FButtonStyleSelected;
    bsmHot: Result := FButtonStyleHot;
    bsmDisabled: Result := FButtonStyleDisabled;
  else
    Result := FButtonStyleNormal;
  end;
end;

function TStyledCategoryButtons.GetShadowSizeOf(const AItem: TStyledButtonItem;
  const AAttributes: TStyledButtonAttributes): Integer;
begin
  //StyleShadowSize of the item overrides the shadow of the style family in every state
  if AItem.StyleShadowSize >= 0 then
    Result := AItem.StyleShadowSize
  else
    Result := AAttributes.ShadowSize;
end;

function TStyledCategoryButtons.CalcMaxShadowSize(const AItem: TStyledButtonItem;
  const AAttributes: TStyledButtonAttributes): Integer;
begin
  //Biggest shadow of the states: it decides the margin around the face, so that
  //the face does not move when the state changes
  if AItem.StyleShadowSize >= 0 then
    Result := AItem.StyleShadowSize
  else
    Result := Max(Max(Max(Max(Max(FButtonStyleNormal.ShadowSize,
      FButtonStylePressed.ShadowSize),
      FButtonStyleSelected.ShadowSize),
      FButtonStyleHot.ShadowSize),
      FButtonStyleDisabled.ShadowSize),
      AAttributes.ShadowSize);
end;

function TStyledCategoryButtons.GetBorderWidthOf(const AItem: TStyledButtonItem;
  const AAttributes: TStyledButtonAttributes): Integer;
begin
  //StyleBorderWidth of the item overrides the border of the style in every state
  if AItem.StyleBorderWidth >= 0 then
    Result := AItem.StyleBorderWidth
  else
    Result := AAttributes.BorderWidth;
end;

function TStyledCategoryButtons.CalcMaxBorderWidth(const AItem: TStyledButtonItem;
  const AAttributes: TStyledButtonAttributes): Integer;
begin
  //Biggest border of the states: it decides the margin of the text and of the image,
  //so that they do not move when the state changes
  if AItem.StyleBorderWidth >= 0 then
    Result := AItem.StyleBorderWidth
  else
    Result := Max(Max(Max(Max(Max(FButtonStyleNormal.BorderWidth,
      FButtonStylePressed.BorderWidth),
      FButtonStyleSelected.BorderWidth),
      FButtonStyleHot.BorderWidth),
      FButtonStyleDisabled.BorderWidth),
      AAttributes.BorderWidth);
end;

function TStyledCategoryButtons.GetDrawingStyle(const ACanvas: TCanvas;
  const AButtonState: TStyledButtonState;
  const AItem: TStyledButtonItem): TStyledButtonAttributes;
var
  LCustomAttributes: Boolean;
  LSyleAttributes: TStyledButtonAttributes;
begin
  LCustomAttributes := ((AItem.FStyleFamily) <> FStyleFamily) or
    ((AItem.FStyleClass) <> FStyleClass) or
    ((AItem.FStyleAppearance) <> FStyleAppearance);
  if LCustomAttributes then
    //Item with its own style: attributes resolved once and cached by the item
    //(they were resolved twice per item per paint: swapped into the container
    //attributes and restored, see StyledPerfTests)
    LSyleAttributes := AItem.GetCachedAttributes(FStyleGeneration, AButtonState)
  else
    //Drawing styles of the container, shared by all the buttons
    LSyleAttributes := GetAttributes(AButtonState);

  ACanvas.Pen.Style := LSyleAttributes.PenStyle;
  ACanvas.Pen.Width := Round(GetBorderWidthOf(AItem, LSyleAttributes){$IFDEF D10_3+}*ScaleFactor{$ENDIF});
  //no border: a custom width of 0 draws no pen at all
  if (AItem.StyleBorderWidth = 0) and (LSyleAttributes.PenStyle <> psClear) then
    ACanvas.Pen.Style := psClear;
  ACanvas.Pen.Color := LSyleAttributes.BorderColor;
  ACanvas.Brush.Style := LSyleAttributes.BrushStyle;
  if LSyleAttributes.ButtonDrawStyle <> btnClear then
    ACanvas.Brush.Color := LSyleAttributes.ButtonColor;
  ACanvas.Font := Font;
  ACanvas.Font.Color := LSyleAttributes.FontColor;
  if ParentFont then
    ACanvas.Font.Style := LSyleAttributes.FontStyle;
  Result := LSyleAttributes;
end;

function TStyledCategoryButtons.GetButtonCategories: TStyledButtonCategories;
begin
  Result := inherited Categories as TStyledButtonCategories;
end;

function TStyledCategoryButtons.IsStyleEnabled: Boolean;
begin
  Result := IsCustomStyleActive and (StyleElements <> []);
end;

procedure TStyledCategoryButtons.ProcessButtons(
  AButtonProc: TButtonProc);
var
  C, B: Integer;
  LCategory: TStyledButtonCategory;
  LButton: TStyledButtonItem;
begin
  if not Assigned(Categories) then
    Exit;
  for C := 0 to Categories.Count -1 do
  begin
    if Categories[C] is TStyledButtonCategory then
    begin
      LCategory := TStyledButtonCategory(Categories[C]);
      for B := 0 to LCategory.Items.Count -1 do
      begin
        if LCategory.Items[B] is TStyledButtonItem then
        begin
          LButton := TStyledButtonItem(LCategory.Items[B]);
          AButtonProc(LButton);
        end;
      end;
    end;
  end;
end;

{ TStyledButtonItem }

function TStyledButtonItem.ApplyButtonStyle: Boolean;
var
  LButtonFamily: TButtonFamily;
begin
  if not FStyleApplied then
  begin
    Result := StyleFamilyCheckAttributes(FStyleFamily,
      FStyleClass, FStyleAppearance, LButtonFamily);
    if Result then
    begin
      InvalidateOwner;
      FStyleApplied := True;
    end;
  end
  else
    Result := False;
end;

procedure TStyledButtonItem.LoadDefaultStyles;
begin
  //Inherit the container's style and shape when the item has none of its own.
  //Do not require the container's FStyleApplied: an empty control can never
  //set it, so items added at runtime would keep the class defaults.
  if Assigned(CategoryButtons) and not FStyleApplied and
    not (csLoading in CategoryButtons.ComponentState) then
  begin
    FStyleFamily := CategoryButtons.StyleFamily;
    FStyleClass := CategoryButtons.StyleClass;
    FStyleAppearance := CategoryButtons.StyleAppearance;
    FStyleRadius := CategoryButtons.StyleRadius;
    FStyleShadowSize := CategoryButtons.StyleShadowSize;
    FStyleBorderWidth := CategoryButtons.StyleBorderWidth;
    FStyleRoundedCorners := CategoryButtons.StyleRoundedCorners;
    FStyleDrawType := CategoryButtons.StyleDrawType;
  end;
end;

procedure TStyledButtonItem.Assign(Source: TPersistent);
begin
  inherited Assign(Source);
  if Source is TStyledButtonItem then
  begin
    FStyleRadius := TStyledButtonItem(Source).StyleRadius;
    FStyleDrawType := TStyledButtonItem(Source).StyleDrawType;
    FStyleRoundedCorners := TStyledButtonItem(Source).StyleRoundedCorners;
    FStyleFamily := TStyledButtonItem(Source).StyleFamily;
    FStyleClass := TStyledButtonItem(Source).StyleClass;
    FStyleAppearance := TStyledButtonItem(Source).StyleAppearance;
  end;
end;

destructor TStyledButtonItem.Destroy;
begin
  FCachedNormal.Free;
  FCachedPressed.Free;
  FCachedSelected.Free;
  FCachedHot.Free;
  FCachedDisabled.Free;
  inherited;
end;

function TStyledButtonItem.GetCachedAttributes(const AGeneration: Integer;
  const AState: TStyledButtonState): TStyledButtonAttributes;
var
  LKey: string;
  LClass: TStyledButtonClass;
  LAppearance: TStyledButtonAppearance;
begin
  if not Assigned(FCachedNormal) then
  begin
    FCachedNormal := TStyledButtonAttributes.Create(nil);
    FCachedPressed := TStyledButtonAttributes.Create(nil);
    FCachedSelected := TStyledButtonAttributes.Create(nil);
    FCachedHot := TStyledButtonAttributes.Create(nil);
    FCachedDisabled := TStyledButtonAttributes.Create(nil);
  end;
  //Self-validating cache: keyed by the item style, invalidated by the
  //container generation (bumped on every container ApplyButtonStyle, i.e.
  //on CM_STYLECHANGED and on the container style setters)
  LKey := FStyleFamily + '|' + FStyleClass + '|' + FStyleAppearance;
  if (LKey <> FCachedKey) or (AGeneration <> FCachedGeneration) then
  begin
    LClass := FStyleClass;
    LAppearance := FStyleAppearance;
    StyleFamilyUpdateAttributes(FStyleFamily, LClass, LAppearance,
      FCachedNormal, FCachedPressed, FCachedSelected, FCachedHot, FCachedDisabled);
    FCachedKey := LKey;
    FCachedGeneration := AGeneration;
  end;
  case AState of
    bsmPressed: Result := FCachedPressed;
    bsmSelected: Result := FCachedSelected;
    bsmHot: Result := FCachedHot;
    bsmDisabled: Result := FCachedDisabled;
  else
    Result := FCachedNormal;
  end;
end;

constructor TStyledButtonItem.Create(Collection: TCollection);
begin
  inherited;
  FStyleDrawType := TStyledCategoryButtons._DefaultStyleDrawType;
  FStyleRadius := TStyledCategoryButtons._DefaultStyleRadius;
  FStyleShadowSize := DEFAULT_SHADOW_SIZE;
  FStyleBorderWidth := TStyledCategoryButtons._DefaultStyleBorderWidth;
  FStyleRoundedCorners := ALL_ROUNDED_CORNERS;
  LoadDefaultStyles;
end;

function TStyledButtonItem.GetStyledCategoryButtons: TStyledCategoryButtons;
begin
  //The owner follows the CURRENT collection of the item: it changes when the item is
  //moved to another category (also of another control); a copy of the collection kept
  //at creation pointed to the old category, freed once it was deleted (issue #124)
  Result := inherited CategoryButtons as TStyledCategoryButtons;
end;

procedure TStyledButtonItem.InvalidateOwner;
begin
  if Assigned(CategoryButtons) then
    CategoryButtons.Invalidate;
end;

function TStyledButtonItem.IsCustomDrawType: Boolean;
begin
  Result := Assigned(CategoryButtons) and
    (FStyleDrawType <> CategoryButtons.FStyleDrawType);
end;

function TStyledButtonItem.IsCustomRoundedCorners: Boolean;
begin
  Result := Assigned(CategoryButtons) and
    (FStyleRoundedCorners <> CategoryButtons.FStyleRoundedCorners);
end;

function TStyledButtonItem.IsCustomRadius: Boolean;
begin
  Result := Assigned(CategoryButtons) and
    (FStyleRadius <> CategoryButtons.FStyleRadius);
end;

function TStyledButtonItem.IsCustomShadowSize: Boolean;
begin
  Result := Assigned(CategoryButtons) and
    (FStyleShadowSize <> CategoryButtons.FStyleShadowSize);
end;

function TStyledButtonItem.IsCustomBorderWidth: Boolean;
begin
  Result := Assigned(CategoryButtons) and
    (FStyleBorderWidth <> CategoryButtons.FStyleBorderWidth);
end;

function TStyledButtonItem.IsStoredStyle: Boolean;
begin
  Result := Assigned(CategoryButtons) and
    ((FStyleFamily <> CategoryButtons.FStyleFamily) or
     (FStyleClass <> CategoryButtons.FStyleClass) or
     (FStyleAppearance <> CategoryButtons.FStyleAppearance));
end;

procedure TStyledButtonItem.SetStyleFamily(
  const AValue: TStyledButtonFamily);
var
  LValue: TStyledButtonFamily;
begin
  LValue := AValue;
  //Reject an unregistered family: raise at design time / direct assignment, but
  //fall back to Classic while a deployed form is streaming (see TStyledCategoryButtons).
  if (LValue <> '') and not StyleFamilyExists(LValue) then
  begin
    if StyleFamilyLoadingFallback(CategoryButtons) then
      LValue := DEFAULT_CLASSIC_FAMILY
    else
      raise EStyledAttributesException.CreateFmt(ERROR_FAMILY_NOT_FOUND, [LValue]);
  end;
  if FStyleFamily <> LValue then
  begin
    FStyleFamily := LValue;
    InvalidateOwner;
  end;
  ApplyButtonStyle;
end;

procedure TStyledButtonItem.SetStyleClass(
  const AValue: TStyledButtonClass);
begin
  if FStyleClass <> AValue then
  begin
    FStyleClass := AValue;
    InvalidateOwner;
  end;
  ApplyButtonStyle;
end;

procedure TStyledButtonItem.SetButtonStyle(
  const AStyleFamily: TStyledButtonFamily;
  const AStyleClass: TStyledButtonClass;
  const AStyleAppearance: TStyledButtonAppearance);
begin
  FStyleApplied := False;
  //Empty values keep the current style, or use the CategoryButtons style
  if AStyleFamily <> '' then
    FStyleFamily := AStyleFamily
  else if (FStyleFamily = '') and Assigned(CategoryButtons) then
    FStyleFamily := CategoryButtons.StyleFamily;
  if AStyleClass <> '' then
    FStyleClass := AStyleClass
  else if (FStyleClass = '') and Assigned(CategoryButtons) then
    FStyleClass := CategoryButtons.StyleClass;
  if AStyleAppearance <> '' then
    FStyleAppearance := AStyleAppearance
  else if (FStyleAppearance = '') and Assigned(CategoryButtons) then
    FStyleAppearance := CategoryButtons.StyleAppearance;
  if not ApplyButtonStyle then
    raise EStyledCategoryButtonsError.CreateFmt(ERROR_SETTING_BUTTON_STYLE,
      [FStyleFamily, FStyleClass, FStyleAppearance]);
end;

procedure TStyledButtonItem.SetStyleAppearance(
  const AValue: TStyledButtonAppearance);
begin
  if FStyleAppearance <> AValue then
  begin
    FStyleAppearance := AValue;
    InvalidateOwner;
  end;
  ApplyButtonStyle;
end;

procedure TStyledButtonItem.SetStyleDrawType(
  const AValue: TStyledButtonDrawType);
begin
  if FStyleDrawType <> AValue then
  begin
    FStyleDrawType := AValue;
    InvalidateOwner;
  end;
  ApplyButtonStyle;
end;

procedure TStyledButtonItem.SetStyleRadius(const AValue: Integer);
begin
  if FStyleRadius <> AValue then
  begin
    FStyleRadius := AValue;
    InvalidateOwner;
  end;
  ApplyButtonStyle;
end;

procedure TStyledButtonItem.SetStyleShadowSize(const AValue: Integer);
begin
  if AValue < DEFAULT_SHADOW_SIZE then
    raise EReadError.Create(SInvalidProperty);
  if FStyleShadowSize <> AValue then
  begin
    FStyleShadowSize := AValue;
    InvalidateOwner;
  end;
  ApplyButtonStyle;
end;

procedure TStyledButtonItem.SetStyleBorderWidth(const AValue: Integer);
begin
  if AValue < DEFAULT_BORDER_WIDTH then
    raise EReadError.Create(SInvalidProperty);
  if FStyleBorderWidth <> AValue then
  begin
    FStyleBorderWidth := AValue;
    InvalidateOwner;
  end;
  ApplyButtonStyle;
end;

procedure TStyledButtonItem.SetStyleRoundedCorners(const AValue: TRoundedCorners);
begin
  if FStyleRoundedCorners <> AValue then
  begin
    FStyleRoundedCorners := AValue;
    InvalidateOwner;
  end;
  ApplyButtonStyle;
end;

{ TStyledButtonCategories }

function TStyledButtonCategories.Add: TStyledButtonCategory;
begin
  Result := inherited Add as TStyledButtonCategory;
end;

constructor TStyledButtonCategories.Create(const CategoryButtons: TCategoryButtons);
begin
  inherited Create(CategoryButtons);
end;

function TStyledButtonCategories.GetItem(Index: Integer): TStyledButtonCategory;
begin
  Result := inherited GetItem(Index) as TStyledButtonCategory;
end;

procedure TStyledButtonCategories.SetItem(Index: Integer;
  const AValue: TStyledButtonCategory);
begin
  inherited SetItem(Index, AValue);
end;

function TStyledButtonCategories.GetStyledCategoryButtons: TStyledCategoryButtons;
begin
  Result := inherited CategoryButtons as TStyledCategoryButtons;
end;

{ TStyledButtonCategory }

constructor TStyledButtonCategory.Create(Collection: TCollection);
begin
  inherited Create(Collection);
end;

initialization
  TStyledCategoryButtons._DefaultStyleDrawType := DEFAULT_STYLEDRAWTYPE;
  TStyledCategoryButtons._DefaultFamily := DEFAULT_CLASSIC_FAMILY;
  TStyledCategoryButtons._DefaultClass := DEFAULT_WINDOWS_CLASS;
  TStyledCategoryButtons._DefaultAppearance := DEFAULT_APPEARANCE;
  TStyledCategoryButtons._DefaultStyleRadius := DEFAULT_RADIUS;
  TStyledCategoryButtons._DefaultStyleBorderWidth := DEFAULT_BORDER_WIDTH;
  TStyledCategoryButtons._DefaultButtonsCursor := DEFAULT_CURSOR;

end.
