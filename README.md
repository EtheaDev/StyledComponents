# Delphi VCL StyledComponents

<!-- badges -->
[![License: Apache](https://img.shields.io/badge/License-Apache%202.0-green.svg)](LICENSE)
[![Latest release](https://img.shields.io/github/v/release/EtheaDev/StyledComponents?label=release&color=blue)](https://github.com/EtheaDev/StyledComponents/releases)
[![Delphi XE6+](https://img.shields.io/badge/Delphi-XE6%2B-e62329.svg)](https://www.embarcadero.com/products/delphi)
[![Platform: VCL](https://img.shields.io/badge/Platform-VCL-8a2be2.svg)](https://docwiki.embarcadero.com/RADStudio/en/Main_Page)
[![Windows 10 and 11](https://img.shields.io/badge/Windows-10%20%7C%2011-0078d6.svg)](https://www.microsoft.com/windows)

## Components similar to Delphi VCL Buttons, Panels, Toolbar, DbNavigator, BindNavigator, ButtonGroup and CategoryButtons with Custom Graphic Styles, and an advanced, full-customizable TaskDialog, also with animations!

---
## Setup for Installation of Components

An easy "Installer" read-to-use is located in the Release area: [Download the Installer](https://github.com/EtheaDev/StyledComponents/releases/latest/download/StyledComponents_Setup.exe).

The Installer automatically detect your Delphi versions, installa sources, build and installa packages and add source paths.

![Setup](./Images/Setup.png)

## Installation with DPM (Delphi Package Manager)

The library is also published on [delphi.dev](https://delphi.dev/packages/etheadev.styledcomponents) as the package **EtheaDev.StyledComponents** (Delphi XE6 to 13, Win32 and Win64): you can install it with [DPM, the Delphi Package Manager](https://delphi.dev), as an alternative to the Setup. From the IDE, right click on your project in the Project Manager and choose *Manage DPM Packages*, or from the command line:

```
dpm install EtheaDev.StyledComponents <path of your project>.dproj
```

DPM downloads the package, builds it for the Delphi version and the platforms of your project and adds it to the project.

## Documentation

Follow the [Project Site](https://ethea.it/docs/styledcomponents/) to known how to use those components to modernize your Delphi VCL using those components.

---
## A brief description

**StyledComponents** is a set of VCL components for Delphi (32 and 64 bit) that allow you to overcome the limits imposed by standard VCL components, maintaining 100% compatibility of the properties.

You can easily use them, as a replacement for the standard ones, as well as to provide new features.

The main limitations of the buttons and components of the VCL are the shape and color, defined by the operating system.

With **StyledComponents** you can overcome these limits in a simple way. You can:
- Control the shape of the button, the width of its border and the shadow below it
- Control button and border color (without limits) for every button state.
- Use "families" of predefined styles as in the WEB environment (e.g. Angular, Angular Material 3 or Bootstrap)
- Adapt to the colors of the VCL styles, keeping the shape of the button consistent
- The appearance is identical in “Windows” mode or by applying VCL styles to the application

Last, but not least, with **StyledTaskDialog** you can control appearance of your Message Dialogs in any aspect. Using Skia4Delphi you can also add animated Icons to your messages.

…all available from the Delphi XE6 version (which allows the use of GDI+, used for button drawing).

## The most important properties

using only few properties you can setup your Button in a very simple way.

### Color attributes:
With three values, you can select predefined ready styles for button color, border and font color:
- **StyleFamily**: the "Family" of a Style (eg. Classic, Bootstrap, Angular, Angular-M3, Basic-Colors or SVG-Colors)
- **StyleClass**: a collection of predefined button style of the selected Family
- **Style Appearance**: eg.Normal or Outline

### Shape attributes:
- **StyleDrawType**

|`btRoundRect (default)`|`btRect`|`btRounded`|`btEllipse`|
| :-- | :-- | :-- | :-- |
|![RoundRect](./Images/Classic_Normal_Windows_btRoundRect.png)|![Classic_Normal_Windows_btRect](./Images/Classic_Normal_Windows_btRect.png)|![Rounded](./Images/Classic_Normal_Windows_btRounded.png)|![Ellipse](./Images/Classic_Normal_Windows_btEllipse.png)|

- **StyleRoundedCorners**: used for RoundRect and Rounded DrawType
- **StyleRadius**: used for btRoundRect DrawType

### Border and shadow attributes:
- **StyleBorderWidth**: the width of the border, the same in every state of the button and on any family (`-1` = the border of the chosen style, `0` = no border, greater than zero = that width in pixels, scaled with the DPI)
- **StyleShadowSize**: a soft shadow below the button, drawn inside the area of the control (`-1` = the shadow of the chosen style, `0` = no shadow, greater than zero = that shadow in every state and on any family)

Like the other style properties, both are available on all the buttons, on the toolbar, the navigators, the button group and the category buttons (which give them to their buttons and items), and the default border width of the new components can be set with `RegisterDefaultRenderingStyle`. The shadow is also available on TStyledPanel.

_In this picture you can see the StyledComponentsDemo application with some examples:_

![StyledComponentsDemo](./Images/StyledComponentsDemo.jpg)

### Special Properties:
StyledComponents offers more options then standard components, such as:

- Down, AllowUp and GroupIndex to use them in "group"
- Caption alignment (left, centered, right)
- Presence of Captions (with alignment) and customizable icons via ImageList in TStyledDBNavigator and TStyledBindNavigator
- Ability to change icon position and caption alignment in TStyledButtonGroup and TStyledCategoryButtons
- Different appearance for buttons Items of TStyledToolbar, TStyledButtonGroup and TStyledCategoryButtons
- Notification Badge for all StyledButtons
- A Component Editor (right click on the component, "Styled Button Editor...") to choose Family, Class and Appearance with a preview of every style, and to set the shape, the border and the shadow
- AutoClick event (after a Delayed time)
- Animated icons using, TStyledAnimatedButton

…finally, a component for Dialogs is available, completely customizable, which uses custom images or animations and StyledButtons within it, to be 100% consistent with the rest of the application.

Notice: by default the cursor for all Styled Buttons is crHandPoint.

## List of available Components:
| Component | Description |
| - | - |
| ![TStyledGraphicButton](./Images/OK_GRAPH_BUTTON_128.png) | **TStyledGraphicButton** is a "pure" Graphic Button with Styles (eg. Classic, Bootstrap, Angular, Angular-M3, Basic-Color, SVG-Color) with support of ImageList, Action and full configuration of five states: Normal, Pressed, Selected, Hot and Disabled. You can use it also into a TVirtualList component.|
| ![TStyledButton](./Images/OK_BUTTON_128.png) | **TStyledButton** is classic "button control" with Styles (eg. Classic, Bootstrap, Angular, Angular-M3, Basic-Color, SVG-Color) with support of ImageList, Action and full configuration of five states: Normal, Pressed, Selected, Hot and Disabled, plus Focus and TabStop support. You can easily replace all of your TButton components.|
| ![TStyledToolbar](./Images/TOOL_BAR_128.png) | **TStyledToolbar** is a Toolbar that uses StyledToolButton, with full customizable of every button style and full control over the size of the buttons, also when Captions are visible. The width and height of the StyledToolButtons inside, do not depends on Caption size, as in classic TToolBar.|
| ![TStyledDbNavigator](./Images/StyledDbNavigator_128.png) | **TStyledDbNavigator** is a special "DbNavigator" component, with Styles (eg. Classic, Bootstrap, Angular, Angular-M3, Basic-Color, SVG-Color), plus Button captions and better "move" icons in vertical mode. |
| ![TStyledBindNavigator](./Images/StyledBindNavigator_128.png) | **TStyledBindNavigator** is a special "BindNavigator" component, with Styles (eg. Classic, Bootstrap, Angular, Angular-M3, Basic-Color, SVG-Color), plus Button captions and better "move" icons in vertical mode. |
| ![TStyledButtonGroup](./Images/BUTTON_GROUP_128.png) | **TStyledButtonGroup** is a special "ButtonGroup" component with Styles (eg. Classic, Bootstrap, Angular, Angular-M3, Basic-Color, SVG-Color) plus ImagePosition, CaptionAlignment and Flat properties, for adding more controls to the appearance of Buttons.|
| ![TStyledCategoryButtons](./Images/CATEGORY_BUTTONS_128.png) | **TStyledCategoryButtons** is a special "CategoryButtons" component with Styles (eg. Classic, Bootstrap, Angular, Angular-M3, Basic-Color, SVG-Color) plus ImagePosition, CaptionAlignment and Flat properties, for adding more controls to the appearance of Buttons.|
| ![TStyledTaskDialog](./Images/StyledTaskDialog_128.png) | **TStyledTaskDialog** is a special "TaskDialog" component (to replace MessageDlg and TaskDlg) with custom Button Captions and Icons. Using a special Form you can show a full customizable Dialog. Using Skia4Delpghi you can show animated dialogs!|
| ![TStyledPanel](./Images/STYLED_PANEL_128.png) | **TStyledPanel** a styled container control based on TCustomPanel with support for Styles (eg. Classic, Bootstrap, Angular, Angular-M3, Basic-Color, SVG-Color). It provides full control over background rendering with customizable shape (Rounded, RoundRect, Rect, Ellipse), colors and borders for Normal and Disabled states. Features include Caption alignment, customizable margins, and the ability to switch between styled and VCL rendering.|

---

For "backward compatibily", you can also use those components.

| Component | Description |
| - | - |
| ![OK_SPEEDBUTTON_128.png](./Images/OK_SPEEDBUTTON_128.png) | **TStyledSpeedButton** derives from TStyledGraphicButton, and introduce _Layout_, _Margin_ and _Spacing_ properties, to control Drawing (Icon and Caption) as a standard TSpeedButton. You can also use Glyph and NumGlyphs.|
| ![OK_BITBTN_128.png](./Images/OK_BITBTN_128.png) | **TStyledBitBtn** derives from TStyledButton, and introduce _Layout_, _Margin_ and _Spacing_ properties, to control Drawing (Icon and Caption) as a standard TBitBtn. You can also use Glyph and NumGlyphs.|

Those components uses some properties to Draw Icon and Caption in a different way:
- A _Glyph_ and _NumGlyphs_ for the Icon of the button (not reccomended, because doesn't scale)
- The position of the caption, using _ButtonLayout_ instead and _Margin_ (instead of _ImageAlignment_ and _ImageMargins_)
- The space between the Icon and the Caption, defined by _spacing_.

---

## _TStyledAnimatedButton_ Component (using Skia4Delphi):
| Component | Description |
| - | - |
| ![OK_ANIMATED_BUTTON_128.png](./Images/OK_ANIMATED_BUTTON_128.png) | **TStyledAnimatedButton** is Styled Button with with "animated icon" using a Skia TSkAnimatedImage component inside. You can select the events that starts the animation, like: _AnimateOnMouseOver_, _AnimateOnClick_, _AnimateAlways_, _AnimateOnFocus_. |

---

## Description of Styled Buttons ##

**TStyledGraphicButton**, **TStyledButton**, **TStyledBitBtn** and **TStyledSpeedButton** are designed to expand Button UI styles to break the limits of classic VCL Button components.

The Button Styles defined are not affected by VCLStyles and are also visibile on a "non styled" Windows application, so you can have more than a single Button styled also using VCLStyles.

You can build Rectangular, Rounded or RoundRect or Ellipsis/Circle button as you prefer.

using only three elements you can setup your Button in a very simple way:

- **StyleFamily**: the main attribute for Styled Button
- **StyleClass**: a collection of predefined button style
- **Style Appearance**: eg.Normal or Outline

**Component editor for Styled Buttons and Styled Panels:**

To simplify use of the Styled Buttons and Panels, there is a useful "Component Editor" (right-click the component in the Form Designer) to select with a click the three values that define the Style. All the details, with the screenshots of every family, are in the [Component Editor page](https://ethea.it/docs/styledcomponents/Component-Editor.html).

***List of available StyleFamily***
- **Classic**: a collection of Styles similar to [VCLStyled TButton](https://docwiki.embarcadero.com/RADStudio/Athens/en/Tutorial:_Using_TControl.StyleElements_in_VCL_Applications)
- **Bootstrap**: a collection of Styles similar to [Bootstrap buttons](https://getbootstrap.com/docs/4.0/components/buttons/)
- **Angular-Light**: a collection of styles similar to the Material 2 [Angular buttons](https://v16.material.angular.dev/components/button/overview) (Flat, Raised, Basic, Stroked), light theme
- **Angular-Dark**: the same Material 2 styles, dark theme
- **Angular-M3-Light**: the buttons of the current Angular Material 3 (Text, Elevated, Outlined, Filled, Tonal), light colour scheme, as in the [Angular Material button page](https://material.angular.dev/components/button/overview)
- **Angular-M3-Dark**: the same Angular Material 3 buttons, dark colour scheme
- **Basic-Color**: a collection of styles based to Delphi "normal" and "System" [Color collection](https://docwiki.embarcadero.com/RADStudio/Alexandria/en/Color_Constants)
- **SVG-Color**: a collection of styles based to Delphi "AlphaColors" [Color collection](https://johndecember.com/html/spec/colorsvghex.html)

***Control the default rendering styles for any Styled Buttons, Toolbars and DbNavigator***

It's possible to redefine at global application level the default Drawing styles for any Components, adding some line in your project file. For Example:

Add those units in uses of dpr:
```Pascal
  Vcl.StyledButton,
  Vcl.ButtonStylesAttributes,
  Vcl.StyledDbNavigator,
  Vcl.StyledToolbar,
```
Add those lines after Application.Initialize in dpr code:
```Pascal
  TStyledButton.RegisterDefaultRenderingStyle(btRounded);
  TStyledDbNavigator.RegisterDefaultRenderingStyle(btRounded);
  TStyledToolbar.RegisterDefaultRenderingStyle(btRect);
```
You can also use a Family/Class/Appearance of any type, for example:

```Pascal
TStyledButton.RegisterDefaultRenderingStyle(btRoundRect, BOOTSTRAP_FAMILY, btn_primary, BOOTSTRAP_NORMAL);
```
You can also use [Interposer Unit (Vcl.StyledComponentsHooks.pas)](https://ethea.it/docs/styledcomponents/Interposer-Unit-(Vcl.StyledComponentsHooks)) to easily change all Buttons of your application.

***Template unit to create your custom Family Styles***

With the unit "Vcl.TemplateButtonStyles.pas" you can create your own Family of Button Styles, [as explained here](http://ethea.it/docs/styledcomponents/HowtoBuildYourCustomStyle.html)

---
---
**Special Features**

Styled Components has special features compared to classic VCL Controls.

***RoundedCorners options***

You can define **RoundedCorners** property, to enable/disable Rounding drawing, as showed in this example:

![RoundedCorners](./Images/StyledRoundedCornersExamples.jpg)

***Notification Badge for buttons***

All styled Buttons can show **NotificationBadge** above them, with custom label/color and shape.

![NotificationBadge](./Images/NotificationBadge.jpg)

Read [Notification Badge guide](https://ethea.it/docs/styledcomponents/Notification-Badge-guide.html) to explorer how it works...

***AutoClick/AutoClickDelay for buttons***

You can activate the _AutoClick_ flag to invoke the Click event of the StyledButton, after a _AutoClickDelay_ time, as showed in the AutoClick Demo:

Also the StyledTaskdialog can use this function to AutoClick and close the Dialog.

![AutoClickDemo](./Images/AutoClickDemo.gif)

Read [AutoClick/Delay guide](https://ethea.it/docs/styledcomponents/AutoClick-Delay-guide.html) to explorer how it works...

***Rounded Button Style***

_In this picture an example of "full-rounded" buttons applyed to all "VCL-Styled" buttons: a feature not available in VCL Styled buttons.

![RoundedButtons.jpg](./Images/RoundedButtons.jpg)

---

**Use the "StyledComponentsDemos" to see all the components in action!**

In the Demos folder you can find subfolders for every Delphi version that contains the project:

_StyledComponentsDemo.dproj_

The demo is organized to launch different Forms "embedded" into the main form client area or outside.

**Demos\StyledButtonsDemo\Delphi10_4+\StyledButtonsVCLStyled.dpr**

Using standard VCL Buttons you can apply different colors only from Delphi 10.4, using "per-control" option, but you cannot control other aspect of Buttons.

With StyledComponents you can have Buttons with the active VCL-Style also in previous versions of Delphi, and you can control all the aspect of the button, like Rounded shape, as you can test in the Demo.

The same demo, compiled with an old Delphi version (like XE6) show that you have this feature available!

![StyledButtonsVCLStyled.jpg](./Images/StyledButtonsVCLStyled.jpg)

**Enabling Skia4Delphi to see the Animated Buttons Demo in action**

If you have Skia4Delphi installed, you must install also the Packages contained into Vcl.StyledAnimatedComponents.groupproj.

Then you must "Enable SKIA" in the "context-menu" of StyledComponentsDemo project, so you can see the StyledAnimated Buttons in action.

![StyledAnimatedButtonsDemo.jpg](./Images/StyledAnimatedButtonsDemo.jpg)

_Notice that this feature is not available in Delphi XE6._

![StyledAnimatedButtonsDemo.jpg](./Images/StyledButtonsDemoWarning.jpg)

**RoundedCorners Demo**

A simple way to show StyledRoundedCorners options applied to many Styled Components.

![StyledRoundedCornersDemo.jpg](./Images/StyledRoundedCornersDemo.jpg)

---

## Description of StyledToolBar

TStyledToolbar (and TStyledToolButtons) shows a Toolbar like a classic TToolbar but with the same Style attributes that can be assigned to Styled Graphic Buttons.

In the StyledToolbar demo, you can see how to use this component, compared to the classic Delphi TToolBar.

The major differece is based on the control of the "size" of buttons when "ShowCaptions" is True: in standard Toolbar, the dimension is defined by the larger caption.
In the StyledToolbar the dimension is always defined by "ButtonWidth" property.


*In this picture, the Toolbar Demo compares the StyledToolbar and the classic Toolbar*

![StyledToolbarDemo.jpg](./Images/StyledToolbarDemo.jpg)

---

## Description of StyledDbNavigator and StyledBindNavigator

TStyledDbNavigator (with TStyledNavButton buttons) shows a Navigator like a classic TDbNavigator but with the same Style attributes that can be assigned to Styled Graphic Buttons.

TStyledBindNavigator (with TStyledNavButton buttons) shows a Navigator like a classic TBindNavigator but with the same Style attributes that can be assigned to Styled Graphic Buttons.

In the TStyledDbNavigator demo, you can see how to use those components, compared to the classic Delphi TDbNavigator and TBindNavigator.

*In this picture, the StyledDbNavigator and StyledBindNavigator with a custom imagelist for images and Captions visible*

![StyledDbNavigatorDemo.jpg](./Images/StyledDbNavigatorDemo.jpg)

The major differences are:
- the possibility to set and show Captions on the StyledDbNavigator.
- The "Icons" with up/down directions when the navigator is displayed in vertical position.
- The icons are more readable (like the "Edit" one) and customized form VCL Styled in light and dark mode.
- It's possible to use a Custom Imagelist, to show other images on the buttons.

---

## Description of StyledButtonGroup and StyledCategoryButtons

TStyledButtonGroup and TStyledCategoryButtons shows a list of buttons with flow or full-size layout, like a classic TButtonGroup or TCategoryButtons.
You can define StylesFamily/StyleClass/StyleAppearance for every buttons at component level or change the Style on a single "Button" Item.

TStyledButtonGroup inherits from TButtonGroup, so you can continue to use it as the VCL component as showed in the Demo:

![StyledButtonGroupDemo.jpg](./Images/StyledButtonGroupDemo.jpg)

TStyledCategoryButtons inherits from TCategoryButtons, so you can continue to use it as the VCL component  as showed in the Demo:

![StyledCategoryButtonsDemo.jpg](./Images/StyledCategoryButtonsDemo.jpg)

The major differences are:
- You can define a custom style for every buttons in the "Group" or "Categories"
- You can use a custom style for each button.
- You can specify Flat buttons.
- The Buttons caption can be aligned also at center or right.
- The Buttons icons can be aligned left, top, bottom, right, center.
- Additional Spacing and ImageMargins to control exact position of the Buttons icon and the Caption.

---

## Description of StyledTaskDialog

**TStyledTaskDialog** is designed to expand message/task dialog functionalities, fully customizable and also animation.

You can test Styled Dialogs with different "StyledButton set" (Classic, Angular, Bootstrap).

Also, you can use a custom form (inherited from "TStyledTaskDialogForm") to show your complete custom Dialog.

## How to replace standard MessageDlg and TaskDialogs

You can use the StyledTaskDialog in you application to replace MessageDlg and and TaskDialogs.

Add the unit **Vcl.StyledTaskDialogFormUnit.pas** your application.

If you are using Skia4Delphi and you want to use Animated Dialogs, add the unit **Skia.Vcl.StyledTaskDialogAnimatedUnit.pas**

then you must add the unit **Vcl.StyledTaskDialog** to your units and change the calls to standard Dialogs/TaskDialogs:
MessageDlg -> StyledMessageDlg
TaskDialog -> StyledTaskDialog

## How to change Dialogs attributes (Font/Buttons Style)

By default, StyledDialogs uses Segoe UI Font with Size 9 (stored into Vcl.StyledTaskDialogFormUnit.dfm). If you want to use another font/size you can call InitializeStyledTaskDialogs like in this example:

```Delphi
  //Resize Standard Message Font to an higher size and select Arial character
  Screen.MessageFont.Size := Round(Screen.MessageFont.Size*1.2);
  Screen.MessageFont.Name := 'Arial';
  //Inizialize the styled dialogs using "Bootstrap" styled buttons and the Screen.MessageFont
  InitializeStyledTaskDialogs(True, Screen.MessageFont, BOOTSTRAP_FAMILY);
```

**StyledTaskDialog Demo**

A simple demo to show how to use StyledTaskDialog with custom icons using ImageList.

The main form is useful to test every format / buttons and type of dialogs.

++*Confirmation Dialog with custom font/size and English buttons*++

![ConfirmationDialog.jpg](./Images/ConfirmationDialog.jpg)

++*Warning Dialog with italians Captions in AcquaGraphite Style*++

To change language of button captions (for example in italian) you must change StyledComponents.inc file and activate: `{$Define ItaMessages}`

![StyledButtonDemo.jpg](./Images/WarningDialog.jpg)

++*Error Dialog in Windows10 Vcl Style*++

![StyledButtonDemo.jpg](./Images/ErrorDialog.jpg)

++*Custom Message Dialog*++

![StyledButtonDemo.jpg](./Images/CustomDialog.jpg)

++*Use StyleTaskDialog component*++

*...with RadioButtons, CommandLinks, Verification Text and Footer Text*

![ShieldButtonDemo.jpg](./Images/ShieldDialog.jpg)

## Demo of AnimatedStyledTaskDialog

If you are have Skia4Delphi installed, you can also try the AnimatedTaskDialogDemo, with nice animations:

![AnimatedStyledDialog.gif](./Images/AnimatedStyledDialog.gif)

### Available from Delphi XE6 to Delphi 13 (32bit and 64bit platforms)

![Delphi Support](./Images/SupportingDelphi.jpg)

Related links: [embarcadero.com](https://www.embarcadero.com) - [learndelphi.org](https://learndelphi.org)

### AUTOMATED TEST SUITE
The `Test` folder contains a DUnitX console test suite (Delphi 13, Win32 and Win64) covering rendering (shapes, notification badge), the style families contracts (every Class/Appearance assigns its colours, Classic Disabled visibly differs from Normal), buttons (Assign, StyleFamily change, dialog keys), containers (StyledToolbar BeginUpdate/EndUpdate, StyledPanel ParentBackground with and without VCL styles, StyledButtonGroup/CategoryButtons items) and StyledTaskDialog.
It also contains performance benchmarks (`StyledPerfTests`) that count heap allocations and time per paint and fail above a ceiling, locking the 4.3.0 optimizations against regressions.
Run `Test\run_tests.cmd [Win32|Win64] [Debug|Release]`: it builds the project and writes a NUnit XML report in `Test\Bin\<Platform>\<Config>`.

### RELEASE NOTES
20 Dec 2026 - version 4.7.2
- Fixed compilation error of 4.7.1 with Delphi XE6 and 10.3

19 Dec 2026 - version 4.7.1
- Fixed stack overflow of TStyledToolbar with Alt+letter on a form without a menu (issue #123)
- Fixed TStyledButtonItem using a freed category after being moved to another one (issue #124)
- Fixed a styled button clicked by the release of Space whose press it had not received (issue #125)
- Fixed the "&" disappearing from title, text and footer of the styled dialogs: it is now shown as is, "&&" as one "&" (issue #126)
- The test suite now has 174 tests

23 Nov 2026 - version 4.7.0
- New: a double click on a Styled Button in the Form Designer now works as on a standard VCL button and opens the code editor on the OnClick handler, creating it when it does not exist (issue #121). The Styled Button Editor is still the first item of the context menu (right click). It applies to TStyledGraphicButton, TStyledSpeedButton, TStyledButton, TStyledBitBtn, TStyledToolButton, TStyledAnimatedButton, TStyledAnimatedToolButton and TStyledPanel, which no longer opens its editor with a double click

11 Nov 2026 - version 4.6.3
- Compatibility with Delphi 13.2

9 Nov 2026 - version 4.6.2
- Support for the new VCL style "Windows Modern Dark SE" of Delphi 13.2: it is now in the colour tables of the Classic family used by the buttons (StyleClass and AsVCLComponent) and by TStyledPanel with AsVCLComponent; before, the components fell back to the light colours of the Windows class. Its colours, measured on the .vsf file, are the ones of Windows11 Modern Dark
- Fixed the colours of the Windows Modern styles of Delphi 13.1, measured on their .vsf files: "Windows Modern Dark" had the colours of Windows11 Modern Dark (button #373737 instead of #262626, Hot #405560 instead of the blue #017CE6, panel #373737 instead of black #000000); the panel border of Windows Modern Blue, Green, Purple, SlateGray and MountainMist is now the shadow side of the bevel painted by the style (it was the panel colour itself), and the panel colour of Windows Modern Blue and SlateGray is now the exact one
- The test suite now has 161 tests; the slow TextBlink tests that show the dialog are switched off with [Ignore]

3 Nov 2026 - version 4.6.1
- Fixed the hyperlinks of the blinking text of TStyledTaskDialog (TextBlinkLinks): the flag LIS_DEFAULTCOLORS of the SysLink means "enable the custom text colours", so it is now set in the blink phase (the links take TextBlinkColor) and cleared in the other one; in 4.6.0 it was the other way round (issue #120)
- Fixed the caption of a Transparent button on a parent painted by its own VCL style (a StyleName set on the control, Delphi 11 and later) or on a TStyledPanel: the contrast is now measured against the style of the parent, and a TStyledPanel counts as styled only with AsVCLComponent, using the face it really paints, also the disabled one (issue #120)
- Fixed EStyledButtonError raised when a VCL style is active and the runtime themes are disabled: the attributes of the VCL styles are always registered, a style without registered attributes falls back to the Windows class, and the appearance is initialized also when the border is not styled by the VCL style
- The library is also published as a DPM package (delphi.dev, EtheaDev.StyledComponents)
- The test suite now has 153 tests: the key tests of the dialog set the modifier keys themselves (new Shift+Esc test), and a dialog shown first is no longer left hidden by the start-up show command of the process

2 Nov 2026 - version 4.6.0
- New: the properties TextBlink, TextBlinkColor and TextBlinkInterval of TStyledTaskDialog (requested in issue #66): while the dialog is shown the text switches between its colour and TextBlinkColor (default clRed) every TextBlinkInterval milliseconds (default 500). An interval below MIN_TEXTBLINK_INTERVAL (250 ms: two blinks a second, under the three flashes a second that WCAG 2.3.1 sets as the limit for flashing content) is raised to it. It works with and without VCL styles: the text of the dialog is a SysLink, which paints with the colour answered to WM_CTLCOLORSTATIC and ignores Font.Color, so the answer is the one that is changed. The hyperlinks of the text blink too (TextBlinkLinks, True by default): a SysLink paints its links with the colours of the system unless LIS_DEFAULTCOLORS is cleared, so it is cleared in the blink phase only; set TextBlinkLinks to False to keep the links still
- New: GetDialogTextBlink, GetDialogTextBlinkColor, GetDialogTextBlinkInterval and SetDialogTextBlink (unit Vcl.StyledTaskDialog): the default of every new TStyledTaskDialog, which is the only way to make blink the dialogs of the message routines (StyledMessageDlg, ShowMessage with the hooks...), leaving every other setting as it is. Like SetDialogAutoClickDelay, it can be limited to one operation and the previous values put back afterwards
- Fixed the caption, and the triangle of the split button, of a Transparent button (the default of the buttons of TStyledToolbar) unreadable when the font of the style was chosen to contrast with the face, which is not drawn in the Normal state: for example white on the light panel of Raize Frost : Blue. When the font of the style does not contrast with what is behind the button (the panel colour of the VCL style, or the Color of the parent) the text colour of the panel is used; a font that already contrasts is kept, and a disabled button keeps its faded font (pull request #117)
- The test suite now has 152 tests

1 Nov 2026 - version 4.5.1
- New: the properties DialogButtonsBorderWidth and DialogButtonsShadowSize of TStyledTaskDialog (-1 = the border/shadow of the style, 0 = none, a value greater than zero = that border/shadow in every state): they are given to all the buttons of the dialog (also the ones of the custom items and the command links), like StyleBorderWidth and StyleShadowSize of TStyledButton. They are saved in the form file only if different from the registered default, and a value below -1 raises an exception
- New: the parameters AShadowSize and ABorderWidth (default -1) at the end of TStyledTaskDialog.RegisterDefaultRenderingStyle, to register the default border and shadow of the buttons of all the dialogs created afterwards; the existing calls are not affected
- Fixed the items of TStyledButtonGroup and TStyledCategoryButtons loaded from the form file with a style of their own: they now start from the border width registered with RegisterDefaultRenderingStyle (as the radius), instead of -1
- Fixed StyleBorderWidth and StyleShadowSize of the items of TStyledButtonGroup and TStyledCategoryButtons: a value below -1 now raises an exception, as for the components
- The test suite now has 137 tests

30 Oct 2026 - version 4.5.0
- New: the property StyleBorderWidth, to change the width of the border of the buttons: -1 (default) = the border defined by the chosen style, 0 = no border, a value greater than zero = that width (in pixels at 100% scale, scaled with the DPI like the border of the style) in every state of the button (Normal, Hot, Pressed, Selected, Disabled) and on any family, also with AsVCLComponent. It is available on TStyledButton, TStyledBitBtn, TStyledSpeedButton, TStyledGraphicButton, TStyledAnimatedButton, TStyledToolbar (and its buttons), TStyledDbNavigator, TStyledBindNavigator, TStyledButtonGroup and TStyledCategoryButtons (also on every item); the value of a container is given to the buttons that still have the value of the container, like StyleRadius. The width also decides the margin of the text and of the image. It is saved in the form file only if different from -1; values below -1 raise an exception
- New: the parameter AStyleBorderWidth (after AStyleRadius, default -1) of RegisterDefaultRenderingStyle of the buttons, toolbar, navigator, button group and category buttons: the border width given to the components created afterwards. Warning: the parameter is inserted before the cursor, so a call that passes the cursor as an argument by position must be updated
- Component Editor: new Border Width trackbar (from -1 = the border of the style to 10) next to the radius, that changes the border of the button; it is not shown when editing a TStyledPanel
- The test suite now has 131 tests

19 Oct 2026 - version 4.4.1
- Fixed TStyledTaskDialog without StyleFamily (a dialog shown with an empty button family, for example by the message routines of an application that never called InitializeStyledTaskDialogs with a family): the form lost its default Classic family and raised an error when it created the buttons of the custom items; now the Classic family is used, and DialogButtonsDrawType, DialogButtonsRadius and DialogButtonsRoundedCorners are applied to the buttons in this case too
- New: the property DialogBtnFamily of TStyledTaskDialogForm, to change the family of the buttons of a dialog that is already open
- New: GetDialogAutoClickDelay and SetDialogAutoClickDelay (unit Vcl.StyledTaskDialog): read and change only the auto-click delay used by all the dialogs that are not given their own delay, leaving every other setting as it is (the overloads of InitializeStyledTaskDialogs that take the delay also reset font, family, command links, alpha blend and button sizes). It lets an application limit the delay to one operation, for example an idle-logout that saves the record and must not wait forever for a prompt that nobody reads, and put the previous value back afterwards
- The test suite now has 121 tests

11 Oct 2026 - version 4.4.0
- New: the Angular Material 3 families **Angular-M3-Light** and **Angular-M3-Dark** (as in the current Angular Material button page): appearances Text, Elevated, Outlined, Filled and Tonal, a single class Basic, "full corner" (btRounded) shape by default, colours of the azure palette and the hover/focus/pressed/disabled states of Material 3; FAB, Mini FAB and Extended FAB are Tonal buttons with btRoundRect, the Icon button is a Text button with btEllipse. In a Styled TaskDialog the buttons are Filled/Outlined/Text according to their ModalResult
- New: the Elevated appearance of Angular-M3 has a soft shadow (2 pixels, 3 on hover, none when disabled) seen only below the button (the top and the sides are unchanged) and drawn inside the area of the control: the face of the button is shorter by the size of the shadow, so the control does not grow. The new property StyleShadowSize (-1 = the shadow of the style family) is available on all the buttons, panels, toolbars, navigators, button groups and category buttons: a value of 0 or more gives the same shadow in every state on any family
- New: the **Fab** appearance of Angular-M3 (tonal container with the shadow of the Floating Action Button: 3 pixels, 4 on hover); the FABs of the demo use it
- Component Editor: the pages (families) are always in the same order (Classic, Bootstrap, Angular-Light, Angular-Dark, Angular-M3-Light, Angular-M3-Dark, Basic-Colors, SVG-Colors, then the custom families) and every page has its own icon
- Fixed StyledToolbar with Wrapable and AutoSize: the size now follows the buttons wrapped on more rows (ControlsHeight/ControlsWidth use the bottom/right edge of the visible controls)
- Fixed TStyledTaskDialog: the dialog no longer depends on the form that called it (when that form was destroyed while the dialog was modal the dialog was destroyed with it and freed twice) and it opens on the monitor of the calling form, centered on it
- Installer: the "ReadMe" entry in the Start menu group, and Vcl.TemplateButtonStyles.pas (the template to create custom style families) is now installed
- Demo: new tab "Angular M3 Buttons" in the Styled Buttons page (light/dark colour scheme, all the appearances, icon buttons, FAB and ModalResult buttons); new Help button (F1) in the toolbar that opens the online documentation page of the demo that is open
- New PowerShell scripts to build from the command line all the packages (packages\BuildAllPackages<Delphi version>.ps1) and the demo (Demos\BuildDemo<Delphi version>.ps1, BuildAllDemos.ps1) for every Delphi version from XE6 to Delphi 13
- Documentation: every component now has a page with examples and a complete reference of properties, methods and events (also the animated components and TStyledToolButton, TStyledPanel, TStyledSpeedButton, TStyledBitBtn, TStyledGraphicButton, TStyledBindNavigator), new page about the Angular Material 3 families; the links to the old wiki now point to the online documentation. The test suite now has 106 tests

2 Oct 2026 - version 4.3.1
- Fixed StyledPanel of the Classic family keeping the colours of the previous style: choosing Bootstrap, Angular or any other family for a panel that was Classic (typically from the Component Editor) left it grey in the designer, and ButtonColor was streamed into the DFM as if customized
- Added the published property StyleName to TStyledPanel (Delphi 10.4+), for compatibility with TPanel: a per-control VCL style name can now be set in the Object Inspector and also selects the Classic family and that style
- Component Editor: when editing a TStyledPanel the style pages now show panels (drawn with the colours a panel has in that style, with a hand cursor) instead of buttons; a Ruby Graphite panel is shown dark grey, not red as the button
- Component Editor: choosing the Windows item of the Classic page keeps "As VCL Component" checked for buttons too, as it already did for panels
- Component Editor: much faster to open: the first page was rebuilt several times while the dialog was initialized (once for each control that fires a change event); now only the page of the style of the component is built, once, with a single hourglass per page
- Component Editor: the Help button opens the new dedicated documentation page
- Component Editor: the position of the dialog is restored also when it was closed maximized (the normal size is kept, so Restore goes back to it); before, it reopened as a normal window as big as the screen
- Documentation: new Component Editor page (with the screenshots that were in the README, now shortened); the test suite now has 74 tests

29 Sep 2026 - version 4.3.0
- New: automated DUnitX test suite in the Test folder (73 tests and performance benchmarks, Win32/Win64, `run_tests.cmd`), included in the installer
- Performance: the double-buffer bitmap of styled buttons is kept between paints instead of being created and freed on every WM_PAINT (21 to 7 heap allocations per paint)
- Performance: BitBtn Kind glyphs and command-link icons are decoded from the resources once per name and size instead of on every paint (bkOK paint from ~950 to ~230 us); custom BitBtn glyphs keep one image per state in a per-button cache (from ~560 to ~150 us)
- Performance: Classic buttons under a VCL style re-resolve their attributes only when the active style name changes, not on every paint
- Performance: ButtonGroup/CategoryButtons items with their own style keep their resolved attributes (27 to 9 allocations per item paint) instead of swapping and restoring the container attributes on every paint; this also stops the swap from overwriting custom container attributes
- Performance: SVG-Colors resolves unknown class names without raising EConvertError (~40 to ~4 us); AutoClick timer interval clamped to 15 ms
- Fixed StyledPanel of the Classic family taking the button colours of the VCL style instead of the panel ones (Coral was orange instead of light grey); AsVCLComponent panels are always square like a TPanel
- Fixed StyledPanel per-control StyleName (10.4+) not re-resolving the style when the class name was unchanged (the panel kept the global style colours)
- Fixed btRounded buttons drawn as round-rects instead of pills (regression of 4.2.3) and notification badge drawn as a round-rect on buttons with wide borders
- Fixed Outline appearance not assigning ButtonColor in Bootstrap, Basic-Colors, SVG-Colors and Template families (black StyledPanel with ParentBackground=False, black AutoClick bar)
- Fixed Angular Stroked border colour (Material grey instead of black, visible also in Angular-Dark)
- Fixed Classic family Selected/Pressed/Disabled derivation: now based on the button colour luminance instead of ThemeType (Obsidian, Onyx Blue, Vapor had Disabled identical to Normal)
- Fixed a VCL style registered with RegisterThemeAttributes after the first use not being listed/selectable
- Fixed TStyledButton/TStyledGraphicButton Assign between styled buttons (raised EConvertError)
- Fixed StyleFamily change keeping the colours of the previous family when Class/Appearance fell back to the family defaults
- Fixed Enter/Esc handled twice (double click) on styled buttons in forms with KeyPreview
- Fixed StyledPanel ParentBackground: no longer reset while loading the DFM; transparent panels now show the parent as painted by the active VCL style (also on double-buffered parents)
- Fixed StyledPanel AsVCLComponent using the active VCL style colours and the selected appearance
- Fixed StyledToolbar button sizes set inside BeginUpdate/EndUpdate being lost
- Fixed StyledButtonGroup/StyledCategoryButtons items losing the container shape while loading
- Fixed StyledTaskDialog.RadioButton nil after Execute when OnRadioButtonClicked is not assigned
- TStyledToolbar.ScaleForPPI made public (removes hint H2269)
- Improved installer (InnoSetupScripts 1.2.5) to fix some reported installation problems: the packages are now built with the IDE Library Path read from the registry, so packages requiring third-party .dcp (StyledAnimatedComponents with Skia4Delphi) no longer fail with "Required package not found" when the IDE EnvOptions.proj is stale, and library path entries ending with a backslash no longer break the build (MSB6001)

25 Sep 2026 - version 4.2.4
- Fixed SetButtonStyle raising an exception when called with empty Family/Class/Appearance: empty values now keep the current style (the one inherited from the Toolbar), as before 4.2.2
- Same behaviour for StyledButtonGroup and StyledCategoryButtons items: empty values keep the current style or fall back to the parent control style
- Fixed StyledToolbar runtime button sizing: at runtime the layout no longer writes the buttons size back into ButtonWidth/ButtonHeight (only at design-time), restoring full-width vertical toolbars (no more halved widths / doubled heights)

12 Sep 2026 - version 4.2.3
- New: StyledTaskDialog copies its content to the clipboard on Ctrl+C / Ctrl+Ins (native TaskDialog layout)
- Fixed StyledToolbar double-scaling of ButtonWidth/ButtonHeight on Per-Monitor v2 DPI changes
- Fixed TInheritedComponentEditor use-after-free (interface-owned editor, new instance via metaclass)
- Fixed compile break in Vcl.StyledCmpMessages when ItaMessages/FraMessages is enabled
- Fixed CMMouseEnter/CMMouseLeave message parameter type (TMessage instead of TNotifyEvent)
- Fixed StyledDBNavigator not calling inherited in WMSetFocus/WMKillFocus/CMStyleChanged (OnEnter/OnExit now fire)
- Fixed GetWindowsVersion (now uses TOSVersion) and ExtractHrefValues out-parameter order
- Fixed notification badge not restoring the shared canvas state; completed TNotificationBadgeAttributes Assign/compare
- Fixed CanvasDrawShape (btRect no longer creates a second GDI+ context), rounded-corner radius clamp, drop-down triangle vertical offset
- Fixed CloneButtonStyle "create if nil" contract, long-message dialog width, and AutoClick division-by-zero at width 0
- Improved StyledTaskDialog multi-monitor positioning (resolves the reference window)

31 Aug 2026 - version 4.2.2
- Bug-fix batch from the v4.2.1 code review (crashes and wrong behaviour):
- Fixed crashes/AVs: positioned StyledTaskDialog (Assert on nil Owner), StyledButton WM_PAINT on paint exception, action-link ImageName cast, nil-deref from the streamer (IsStoredStyle), TStyledPanel.Assign, StyledToolbar drop-down (FToolBar)
- Fixed StyledToolbar: rescaling flag, Buttons[] index, MenuItem free-notification, no more runtime button reordering, WMSysCommand
- Fixed StyledTaskDialog: TimerEvent without OnTimer, _DialogFont, dialog Handle cleared on close, question-icon native fallback, launcher/title/button-family handling
- Fixed wrong-field setters (ButtonsWidth, CustomFooterIcon, StylusHotImageIndex)
- Fixed TImageNamePropertyEditor (D10_4+ guard) and the animated component editor / Notification
- Unknown StyleFamily now raises instead of rendering black; attribute setters copy (Assign) instead of swapping the object pointer
- Fixed per-item Enabled in StyledButtonGroup / StyledCategoryButtons
- Fixed image-list change/free notifications in StyledToolbar and StyledDBNavigator
- Fixed Vcl.StyledMessagesHooks so adding it no longer breaks existing MessageDlg/TaskMessageDlg calls
- Fixed unknown style-class handling in Angular / Basic-Colors / SVG-Colors families
- Fixed several ThemeType mismatches in the VCL-style color tables
- Packaging: unique ProjectGuid in D11, all sources saved as UTF-8 with BOM, aligned package descriptions

28 May 2026 - version 4.2.1
- Fixed TStyledButton design-time rendering on Windows 11 Dark Mode

26 May 2026 - version 4.2.0
- Fixed TaskDialog component in Delphi 13.1
- Fixed TStyledButton: now reacts to form.StyleName changes
- Fixed WM_PAINT cascade on style change (ApplyButtonStyle skip-invalidate when called from paint; all attribute groups assigned in one pass).

22 Apr 2026 - version 4.1.1
- Fixed Owner of TaskDialog form
- Fixed sound for TaskMessageDlg using mtConfirmation
- Fixed published properties for TStyledBitBtn as TBitBtn

11 Apr 2026 - version 4.1.0
- Added support for new VCLStyle of Delphi 13.1:
  > - Windows Modern
  > - Windows Modern Dark
  > - Windows Modern SlateGray
  > - Windows Modern Green
  > - Windows Modern Blue
  > - Windows Modern Purple

23 Feb 2026 - version 4.0.0
- Fixed Component Editor for TStyledPanel
- Fixed StyledPanel component: default Windows Color, ParentBackground
- Fixed StyledPanel styles attributes
- Added support for Delphi 13.1

01 Jan 2026 - version 3.9.3
- Fixed Component Editor
- Fixed CommandLink with only OK Button
- Fixed ChangeScale of TStyledToolbar

30 Nov 2025 - version 3.9.2
- Added button customization properties to TStyledTaskDialog:
  - DialogButtonsDrawType: TStyledButtonDrawType (btRoundRect, btRounded, btRect, btEllipse)
  - DialogButtonsRadius: Integer (corner radius)
  - DialogButtonsRoundedCorners: TRoundedCorners (which corners are rounded)
- Added RegisterDefaultRenderingStyle class method to TStyledTaskDialog for global default button styles
- Added "Apply to Task Dialogs" option in Demo settings for rounded buttons

16 Nov 2025 - version 3.9.1
- Added **TStyledPanel** component: a styled container control based on TCustomPanel
- TStyledPanel features: StyleFamily, StyleClass, StyleAppearance support for background rendering
- TStyledPanel supports Normal and Disabled states with full color customization
- Developed using Vibe Coding technique with Claude Code

17 Oct 2025 - version 3.9.0
- Added UseAnimationLoop property to TStyledTaskDialog
- Added UseAnimationInverse property to TStyledTaskDialog
- Fixed Test TaskDialog with Animations at design-time

14 Oct 2025 - version 3.8.6
- Fixed Caption position for StyledCategoryButtons
- Added standard Component Editor to StyledButtonGroup
- Added standard Component Editor to StyledCategoryButtons

31 Aug 2025 - version 3.8.5
- Fixed StyledComponents_Setup.exe

26 Aug 2025 - version 3.8.4
- TStyledTaskDialog enhanced and fixed:
- > Uses png with transparency for Icons
- > Fixed Size of Message height
- > Fixed MainIconSize
- > Fixed "default" for Custom Button
- > Fixed bottom panel without margins
- > Fixed PopupParent form for Dialogs

23 Aug 2025 - version 3.8.3
- TStyledTaskDialog enhanced and fixed:
- > "Flags" property default same as TTaskDialog
- > moved Position and MainIconSize from public to published
- > moved Handle property from published to public
- > fixed "Custom position" of TaskDialog using "Position" property
- > Inside OnDialogCreated is possible to set Position
- DialogForm enhanced and fixed:
- > Fixed MinHeight
- > Fixed position of Dialog based on tfPositionRelativeToWindow flag

19 Aug 2025 - Version 3.8.2
- Added progressbar to StyledDialog component
- Fixed Sort for TStyledToolButtons in 64 bit
- Fix painting of StyledCategoryButton when selected
- Added support for Delphi 13 Florence
- Setup Updated for Delphi 13 Florence

12 Mar 2025 - Version 3.8.1
- Added support for Delphi 12 64bit IDE
- Fix storing default ImageMargins of StyledButtons

18 Jan 2025: version 3.8.0
- Added example of Custom TaskDialog Form in Demo (for Delphi 12)
- Fixed Clear Animation Data for Animated StyledButton
- Fixed Enabled of TStyledToolButton
- Changed PackageGrooup File Names
- Updated Copyright 2025

30 Nov 2024: version 3.7.5
- Added property HideSystemCloseButton to TStyledTaskDialog
- Added property OnDialogShow
- Fixed wordwrap for StyledBitBtn

10 Nov 2024: version 3.7.4
- Added tdiQuestion value to show a Question mark in TaskDialog
- Use Question Mark (icon ora animation) for MessageDlg and TaskDialog of mtConfirmation type
- Fixed Icon Size of Dialogs based on ScaleFactor
- Fixed DefaultButton for StyledDialog using MessageDlg and TaskDialog

08 Nov 2024: version 3.7.3
- Fixed Animated TaskDialog Form

08 Nov 2024: version 3.7.2
- Added UseAnimations in StyledTaskDialog component
- Fixed use of StyledTaskDialog component
- Fixed use of ModalResult value different from standard values

22 Oct 2024: version 3.7.1
- Fixed background for icon into MessageDialogs
- Fixed drawing TStyledGraphicButton

20 Oct 2024: version 3.7.0
- Outlined Colored Button (standard and SVG) now paint buttons also when focused, same as when "hot"
- Use always DrawRectWithGDIPlus
- Added AnimateOnType prop for TAnimatedButton: (AnimateOnButton, AnimateOnImage)
- Fixed transparent background for StyledButton using DoubleBuffered

12 Oct 2024: version 3.6.9
- Added Expanded button and Panel in StyledTaskDialog Form
- Changed Panel Order in StyledTaskDialog
- Added OnEnableNavBtn event in StyledDbNavigator and StyledBindNavigator
- Fixed Cursor in StyledDbNavButton when disabled
- Fixed "Resource BUTTON_SHIELD_ADMIN not found" in StyledTaskDialog
- Fixed Autoclick using StyledMessageDlg and StyledTaskMessageDlg
- Fixed Caption position

08 Oct 2024: version 3.6.8
- Fixed rendering Buttons as CommandLink

06 Oct 2024: version 3.6.7
- Fixed StyledAnimatedComponents Packages
- Fixed drawing Button Caption word-wrap mode
- Fixed default "Spacing" to 0 for StyledButtons

02 Oct 2024: version 3.6.6
- Created a new demo comprehensive of all components (StyledComponentsDemo)
- Removed old single Component Demos
- Fixed "resource not found" into IDE for StyledBitBtn
- Fixed Dialogs position using multimonitor
- Fixed UseCommandLinks option
- Fixed Scalefactor for XE6
- Fixed Height of buttons in StyledCategoryButtons (before Delphi 10.4)

16 Sep 2024: version 3.6.5
- Fixed Dialog buttons with with DPI > 100%
- Added FindDialogButton to TStyledTaskDialog
- Updated packages for Delphi 12.2

26 Aug 2024: version 3.6.4
- Fixed memory leak in Vcl.ButtonStylesAttributes.pas

20 Aug 2024: version 3.6.3
- Added AutoClick and AutoClickDelay properties to StyledButton and StyledGraphicButton
- Added AutoClick and AutoClickDelay properties to StyledTaskDialog
- Added "custom" Width and Height of Buttons for Styled Message Dialogs
- Added various versions of DoStyledTaskMessageDlg(...) functions and StyledShowMessageFmt procedure
- Added EStyledAttributesException for any StyleComponent Exceptions
- Added SortBySortOrder to StyledToolbar
- Added New AutoClick/Delay Demo for new and old Delphi versions
- Updated StyledMessageDlg Demo with AutoClick/Delay and ButtonsWidth
- Fixed drawing outside button borders when border is Rounded or RoundRect
- Fixed Tag value when Casting to TComponent

03 Aug 2024: version 3.6.2
- Fixed Stack Overflow removing StyledToolButton

31 Jul 2024: version 3.6.1
- Fixed Change of Index position for StyledToolButtons
- Fixed storing Width for StyledToolButtons when IsSeparator/Divider
- Initialize StyledToolButton when Owner is a StyledToolbar

21 Jun 2024: version 3.6.0
StyledTaskDialog Changes:

- Refactoring of TaskDialog functions and flags for initialization
- Added registration of UseCommandLinks for TaskDialogMessages
- Use of CommandLinks in TaskDialog when asking confirmation operations
- Refactoring of some function names for StyledTaskDialog
- Complete update of TaskDialog and AnimatedTaskDialog Demos
- Redefined default dialog min width to 500px at 96DPI
- Added properties: DialogButtonsFamily, UseCommandLinks, UseTitleInMessageDlg, AlphaBlendValue to StylesTaskDialog component

NotificationBadge updates:

- Added NotificationBadge for StyledCategoryButtons and StyleButtonGroup
- Updated StyledButton Demos with "emulation" of NotificationBadge via Timer
- Updated demos for NotificationBadge in StyledButtonGroup and StyledCategoryButtons

Other changes:

- Added TStyledButtonItem Assign method
- Added Packages for Delphi 10
Fixes:
- Fixed some packages for build in release mode
- Fixed assigning the active component if not focused
- Fixed compilation for DXE6
- Fixed height for TaskDialog when message in very long...

11 Jun 2024: version 3.5.4
- Added full support for TStyledTaskDialog component with EventHandlers and:
1. RadioButtons
1. CommandLinks
1. Verification Text
1. Footer Text
1. Custom buttons
- Published NotificationBadge property in StyledToolButton for StyledToolbar
- Redefined size of dialog Icons/Animations, now is 64x64 (use {$DEFINE Use_Large_Dialog_Icons} to restore old value)
- Fixed reading Tag value for TStyledBitBtn and TStyledSpeedButton
- Fixed default StyleDrawType for TStyledNavButton

16 May 2024: version 3.5.3
- Added unit Vcl.TemplateButtonStyles.pas

12 May 2024: version 3.5.2
- Fixed Storing Caption of StyledToolButton

03 May 2024: version 3.5.1
- Added AlphaBlendValue for StyledTaskDialogs
- Added Assign method for StyledToolbar and StyledDbNavigator
- Added option to change default Cursor
- Updated documentation

26 Apr 2024: version 3.5.0
- Added RoundedCorners options for StyledButtons, StyledButtonGroup, StyledCategoryButtons and StyleToolButton
- Update Component Editor for RoundedCorners options
- Added RondedCorners Examples and Demo projects
- Added AllowAllUp, GroupIndex and Down property also to TStyledButton
- Fixed Drawing Caption for TStyledToolButton and TStyledNavButton
- Added Gradient... properties and DrawingStyle, to StyledToolbar for backward compatibility

23 Apr 2024: version 3.4.5
- Enabled components into IDE using 64Bit Windows Platform
- Added ShowCaption property (default true) to StyledButtons

19 Apr 2024: version 3.4.4
- Fixed StyledDbNavigator icon resize
- Added TStyledButtonCategory to interposer unit
- Added packages for Delphi XE7

13 Apr 2024: version 3.4.3
- Fixed internal VirtualImageList for StyledDbNavigator
- Fixed resize icons for StyledDbNavigator and StyledToolbar changing monitor
- Added Interposer Unit (Vcl.StyledMessagesHooks.pas) for Messages

7 Apr 2024: version 3.4.2
- New packages for Delphi 12.1
- Added support for new Delphi 12.1 Styles (Windows11 Impressive Dark/Light)
- Fixed StyledButtonGroup e StyledCategoryButtons

5 Apr 2024: version 3.4.1
- Added StyledCategoryButtons Component
- Added StyledCategoryButtons Demo
- Fixed size of sample Button in Component Editor for StyledButtonGroup

3 Apr 2024: version 3.4.0
- Added StyledButtonGroup Component
- Added StyledButtonGroup Demo
- Fixed Registration of some Components/Properties into IDE
- Fixed TStyledBitBtn.Caption Stored in dfm as TBitBtn
- Fixed ResizeButtons after loading StyledToolBar

16 Mar 2024: version 3.3.3
- Added Notification Badge into all Styled Buttons
- Fixed apply StyleDrawType in component editor

9 Mar 2024: version 3.3.2
- Added AsVCLComponent property to Buttons to simplify backward compatibility
- Component Editor redesigned
- Added component TStyledBindNavigator
- Updated Packages and Demos
- Fixed rescaling images of TStyledDBNavigator
- Fixed GropIndex of TStyledToolButton

3 Mar 2024: version 3.3.1
- New version with three new components and many improvements:
- Added a more stable version of the Animated Styled Button Component (Using Skia4Delphi)
- Added a Demo for Animated Styled Button Component
- Added Packages for Animated Styled Button Component
- Added new TStyledSpeedButton and TStyledBitBtn, with Drawing using Spacing, Margin and Layout
- More properties for TStyledButton, for 100% backward compatibili with TButton:
- 1) Added CommandLinkHint and "bsCommandLink" mode for Style property
- 2) Added ElevationRequired Flag to automatically show "administrator-shield" icon
- 3) Added StylusHotImageIndex and StylusHotImageName properties
- 4) Added Down and GroupIndex and AllowAllUp to TStyledSpeedButton
- Added "Transparent" mode for TStyledGraphicButton and TStyledSpeedButton
- Added CaptionAlignment (LeftJustify, RightJustify and Center) to control Caption position
- Added Interposer Unit (Vcl.StyledComponentsHooks.pas) to easily replace standard VCL Buttons
- Added a section in the Wiki to explain how to replace standard VCL Buttons
- Fixed and optimized DoubleBuffered mode to avoid flickering
- Fixed Parent-Background painting
- Fixed minor bugs

18 Feb 2024: version 3.2.1
- Fixed rendering icons on StyledDbNavigator
- Fixed rendering Glyph for ImageIndex <> -1
- Fixed rendering button when placed into Form designer

03 Feb 2024: version 3.2.0
- Added "full-rounded button" DrawStyle
- Changed default for StyleDrawType from btRounded to btRoundRect
- *StyleDrawType=btRounded now draw a "full-rounded button" (StyleRadius ignored)*
- *StyleDrawType=btRoundRect now draw a "button with rounded corners" (defined by StyleRadius)*
- Added RegisterDefaultRenderingStyle for all classes (to define default rendering)
- Fixed storing CustomStyles Attributes info into dfm
- Fixed redraw when Enabled changed
- Fixed SplitButton triangle for Flat buttons
- Experimental: New Animated Buttons (Using Skia4Delphi)

02 Jan 2024: version 3.1.1
- Fixed Background color for component editor in Delphi 12
- Fixed Autosize/Wrapable for TStyledToolbar

23 Oct 2023: version 3.1.0
- Fixed FlatButton when disabled
- Fixed Autosize/Wrapable for TStyledToolbar
- Fixed Background Drawing
- Fixed default registration for StyledTaskDialogStd form
- Relesed on GetIt Package Manager

08 Oct 2023: version 3.0.0
- Complete refactoring using TStyledButtonRender to Render both TStyledGraphicButton and TStyledButton
- Removed "invisible" TStyledButtonFocusControl present in 2.x version: "Focus" and "TabStop" now works as in standard VCL Button
- Storing of properties in dfm are optimized with ActionLink
- Added support for Accelerator Keys and Keyboard Shortcuts
- Added new TStyledDbNavigator component
- Addeed "Flat" support to StyledButtons, StyledToolbar
- Added Glyph support (for retro-compatibility with TSpeedButton and TBitBtn)
- Fixed "Cancel" and "Default" click and focus
- Fixed flickering problems (using DoubleBuffering)

07 Sep 2023: version 2.1.0
- Added support for Delphi 12
- new "SplitButton" Style for Buttons and Toolbar, as in VCL, with DropDownMenu:
  - Added property Style to TStyledGraphicButton/TStyledButton as in VCL TButton
  - Added DropDownMenu for Style "bsSplitButton"
  - Changed type TStyledToolButtonStyle to TToolButtonStyle (now uses the VCL type)
  - Removed type TStyledButtonStyle, now uses the VCL type: TButtonStyle
- Renamed StyledToolbar.AutoWrap property to Wrapable (as in VCL Toolbar)
- Update VCL Styled Button Demo with more rendering options
- Fixed some problems with StyledToolbar and VCL-styled

10 Jul 2023: version 2.0.0
- Added two StyleFamily options: "Basic-Color" and "SVG-Color"
- Added new component: TStyledToolbar with Component-Editor
- Updated "Classic" family with full support of every VCL-Styles
- Updated "Component-Editor" and "Property-Editors"
- Added "WordWrap" property
- Added more Demos, like StyledToolbarDemo and StyledButtonsVCLStyled

23 Nov 2023: version 1.1.0
- Fixed AnimatedStyledDialog Demo
- Added gif to show AnimatedStyledDialog Demo

17 Nov 2022: version 1.0.0
- First official version
StyledButton:
- Removed FontName from Specific Style
- Added PopUpMenu
- Automatic Style changing ModalResult
- Fixed Button Border size changing DPI of screen
- Fixed Outlined Appearance of "Classic" buttons
- Demo updated to show Buttons with ModalResult
StyledDialog:
- Fixed width of Dialog changing DPI of screen
- Styles of buttons selectable by "Family"
- Fixed tabstop and focus of buttons

15 Nov 2022: version 0.9.9
StyledButton:
- Added Angular-Light and Angular-Dark Families
- Radius renamed to StyleRadius
- BorderType renamed to StyleDrawType
- Fixed MouseDown for GraphicButton
- Added CreateAndPosStyledButton global function
- Added AssignAttributes method
- Changed "Down" to "Pressed"
- Changed "Focused" to "Selected"
- Fixed ClickEffect
- Updated Demo
- Updated Component Editor to include Angular Families
StyledDialog:
- Added example of AnimatedTaskDialog using Skia4Delphi
- TStyledTaskDialogForm is the base Form class for any StyledDialog
- Added example of Lottie animations in Animations folder
- Added resources of Animation built with Resource Compiler
- Added Delphi 10.1, 10.2, 10.3 Packages

10 Nov 2022: version 0.9.8
StyledButton:
- Added DisabledImages, DisabledImageName, DisabledImageIndex, PressedImageIndex, PressedImageName, HotImageIndex, HotImageName, SelectedImageIndex, SelectedImageName.
- Used GDI+ for rendering of buttons
- Added Circle and Square Buttons styles
StyledDialog:
- Added Footer area and Text
- Added full support for component TStyledTaskDialog (eg.shield icon)
- Fixed Focused and DefaulButton
- Updated test demo

07 Nov 2022: version 0.9.5 (VCL)
- Added Styled Button properties: StyleFamily, StyleClass and StyleAppearance
- Added "Classic Family" with Styles similar to VCL Styles
- Updated "Bootstrap Family"
- Added Component Editor for Styled Button
- Fixed Dialog Form: focused buttons, all dialog buttons available
- Fixed Styled Button

03 Nov 2022: version 0.9.1 (VCL)
- Added TStyledGraphicButton

01 Nov 2022: version 0.9.0 (VCL)
- First "beta" version

## License

Copyright (c) 2022-2026 Ethea S.r.l.

Licensed under the [Apache License, Version 2.0](LICENSE) (the "License"): you may not use this software except in compliance with the License. Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the License for the specific language governing permissions and limitations under the License.
