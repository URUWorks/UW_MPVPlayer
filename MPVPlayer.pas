{*
 * URUWorks MPVPlayer
 *
 * Author  : URUWorks
 * Website : uruworks.net
 *
 * The contents of this file are used with permission, subject to
 * the Mozilla Public License Version 2.0 (the "License"); you may
 * not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 * http://www.mozilla.org/MPL/2.0.html
 *
 * Software distributed under the License is distributed on an
 * "AS IS" basis, WITHOUT WARRANTY OF ANY KIND, either express or
 * implied. See the License for the specific language governing
 * rights and limitations under the License.
 *
 * Copyright (C) 2021-2026 URUWorks, uruworks@gmail.com.
 *}

unit MPVPlayer;

// -----------------------------------------------------------------------------

{$I MPVPlayer.inc}

interface

uses
  Classes, Controls, SysUtils, LazFileUtils, ExtCtrls, Graphics, LCLType,
  LResources, LazarusPackageIntf, libMPV.Client, MPVPlayer.Core,
  MPVPlayer.RenderGL, OpenGLContext, MPVPlayer.Filters
  {$IFDEF DARWIN}, dynlibs, CocoaAll{$ENDIF}
  {$IFDEF LCLCocoa}, CocoaPrivate{$ENDIF}
  {$IFDEF LCLGTK2}, gtk2, gdk2x, gtk2proc{$ENDIF}
  {$IFDEF LCLGTK3}, gtk3widgets, LazGtk3, LazGdk3{$ENDIF}
  {$IFDEF LCLQt5}, qt5, qtwidgets{$ENDIF}
  {$IFDEF LCLQt6}, qt6, qtwidgets{$ENDIF}
  {$IFDEF BGLCONTROLS}, BGRAOpenGL{$ENDIF}
  {$IFDEF SDL2}, MPVPlayer.RenderSDL{$ENDIF}
  {$IFDEF MPV_X11_ERRORS}, xlib, ctypes{$ENDIF};

// -----------------------------------------------------------------------------

type

  TMPVPlayerRenderMode = (rmEmbedding, rmOpenGL{$IFDEF SDL2}, rmSDL2{$ENDIF});
  TMPVPlayerRenderFailAction = (rfSwitchToEmbedding, rfNone);
  // (new ones at the end: the apps save the value as a number)
  TMPVPlayerVideoAspectRatio = (arDefault, ar4_3, ar16_9, ar185_1, ar235_1, ar166_1, ar175_1, ar239_1);

const
  // value of mpv's video-aspect-override for each TMPVPlayerVideoAspectRatio
  MPV_ASPECT_RATIOS: array[TMPVPlayerVideoAspectRatio] of String =
    ('-1', '4:3', '16:9', '1.85:1', '2.35:1', '1.66:1', '1.75:1', '2.39:1');

  // the order of CycleVideoAspectRatio, from the narrowest to the widest
  MPV_ASPECT_RATIO_CYCLE: array[0..7] of TMPVPlayerVideoAspectRatio =
    (arDefault, ar4_3, ar166_1, ar16_9, ar175_1, ar185_1, ar235_1, ar239_1);

type

  { TMPVCoreHelper }

  // the core functions that need the LCL (TBitmap, clipboard)
  TMPVCoreHelper = class helper for TMPVCore
  public
    function GetScreenshotToBitmap(const AScreenshotMode: TMPVPlayerScreenshotMode = smVideo): TBitmap;
    procedure ScreenshotToClipboard(const AScreenshotMode: TMPVPlayerScreenshotMode = smVideo);
  end;

  { TMPVPlayer }

  TMPVPlayer = class(TCustomPanel)
  private
    FCore: TMPVCore;
    FEmbeddedX11: Boolean; // this player's mpv draws in its own X11 window (vo=gpu...)
    FAspectRatio: TMPVPlayerVideoAspectRatio;
    FFontSize: Integer;
    FLastFontSize: Double;
    FLastMarginX: Integer;
    FLastMarginY: Integer;
    FSafeMarginPercent: Byte;
    FSafeZoneEnabled: Boolean;
    FKeepAspect: Boolean;
    FNoAudioDisplay: Boolean;
    FRenderFail: TMPVPlayerRenderFailAction;
    FRenderMode: TMPVPlayerRenderMode;
    FRenderGL: TMPVPlayerRenderGL;
    FGL: TUWOpenGLControl;

    {$IFDEF ENABLE_BACKIMAGE}
    FBackImage: TPicture;
    {$ENDIF}

    {$IFDEF SDL2}
    FRenderSDL: TMPVPlayerRenderSDL;
    {$ENDIF}

    {$IFDEF BGLCONTROLS}
    FOnDrawEvent: TMPVPlayerDrawEvent;
    {$ENDIF}

    function GetWID: Int64;
    function InitializeRenderGL: Boolean;
    procedure UnInitializeRenderGL;
    procedure StopRenderGL;
    procedure DoGLBeforeDestroyWnd(Sender: TObject);

    {$IFDEF SDL2}
    function InitializeRenderSDL: Boolean;
    procedure UnInitializeRenderSDL;
    {$ENDIF}

    procedure SetRenderMode(const AValue: TMPVPlayerRenderMode);
    procedure SetFontSize(const AValue: Integer);
    procedure SetSafeMarginPercent(const AValue: Byte);
    procedure SetSafeZoneEnabled(const AValue: Boolean);
    {$IFDEF BGLCONTROLS}
    procedure SetOnDraw(const AValue: TMPVPlayerDrawEvent);
    {$ENDIF}

    procedure DoOnPaint(Sender: TObject);
    procedure DoOnGLResize(Sender: TObject);
    procedure RecalcOSDMetrics;
    procedure DoInternalVideoReconfig(Sender: TObject);
    procedure DoInternalBeforeUnInitialize(Sender: TObject);
    procedure DoInternalBeforePlay(Sender: TObject);
    procedure DoInternalAfterUnInitialize(Sender: TObject);
    procedure UnInitializeRender;
    function GLRenderScale: Double;
    // the GL control covers the panel: its mouse events go to the panel's
    // own handlers (the ones assigned at any time)
    procedure DoGLClick(Sender: TObject);
    procedure DoGLDblClick(Sender: TObject);
    procedure DoGLMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure DoGLMouseUp(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure DoGLMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure DoGLMouseWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
  protected
    {$IFDEF DARWIN}
    procedure CreateWnd; override;
    {$ENDIF}
    {$IFDEF LCLGTK3}
    procedure DestroyWnd; override;
    {$ENDIF}
    procedure Resize; override;
    procedure Loaded; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    {$IFDEF ENABLE_BACKIMAGE}
    procedure EraseBackground(DC: HDC); override;
    {$ENDIF}

    function InitializePlayer: Boolean;
    function CycleVideoAspectRatio: TMPVPlayerVideoAspectRatio;
    // the value of video-aspect-override for VideoAspectRatio on this mpv
    function AspectOverrideValue: String;
    procedure EnforceSubtitleSafeZone(const AEnable: Boolean);

    procedure SetVideoAspectRatio(const AValue: TMPVPlayerVideoAspectRatio);

  published
    property Align;
    property Anchors;
    property AutoSize;
    property BorderSpacing;
    property BevelInner;
    property BevelOuter;
    property BevelWidth;
    property BidiMode;
    property BorderWidth;
    property BorderStyle;
    property Caption;
    property ChildSizing;
    property ClientHeight;
    property ClientWidth;
    property Color default $101010;
    property Constraints;
    property DockSite;
    property DragCursor;
    property DragKind;
    property DragMode;
    property Enabled;
    property Font;
    property ParentBidiMode;
    property ParentColor;
    property ParentFont;
    property ParentShowHint;
    property PopupMenu;
    property ShowHint;
    property TabOrder;
    property TabStop default True;
    property UseDockManager default True;
    property Visible;
    property Width default 320;
    property Height default 240;
    property OnClick;
    property OnContextPopup;
    property OnDockDrop;
    property OnDockOver;
    property OnDblClick;
    property OnDragDrop;
    property OnDragOver;
    property OnEndDock;
    property OnEndDrag;
    property OnEnter;
    property OnExit;
    property OnGetSiteInfo;
    property OnGetDockCaption;
    property OnMouseDown;
    property OnMouseEnter;
    property OnMouseLeave;
    property OnMouseMove;
    property OnMouseUp;
    property OnMouseWheel;
    property OnMouseWheelDown;
    property OnMouseWheelUp;
    property OnResize;
    property OnStartDock;
    property OnStartDrag;
    property OnUnDock;

    property KeepAspect: Boolean read FKeepAspect write FKeepAspect;
    property AspectRatio: TMPVPlayerVideoAspectRatio read FAspectRatio write SetVideoAspectRatio;
    property NoAudioDisplay: Boolean read FNoAudioDisplay write FNoAudioDisplay;
    property RendererMode: TMPVPlayerRenderMode read FRenderMode write SetRenderMode;
    property RenderFailAction: TMPVPlayerRenderFailAction read FRenderFail write FRenderFail;

    property FontSize: Integer read FFontSize write SetFontSize default 55;
    property SafeMarginPercent: Byte read FSafeMarginPercent write SetSafeMarginPercent default 10;
    property SafeZoneEnabled: Boolean read FSafeZoneEnabled write SetSafeZoneEnabled default False;

    {$IFDEF ENABLE_BACKIMAGE}
    property BackImage: TPicture read FBackImage write FBackImage;
    {$ENDIF}

    {$IFDEF BGLCONTROLS}
    // drawn over the video with BGLCanvas (rmOpenGL). It runs in the render
    // thread (GTK3/Qt: in the GUI thread); it can be changed while playing
    property OnDraw: TMPVPlayerDrawEvent read FOnDrawEvent write SetOnDraw;
    {$ENDIF}

    // the core (mpv): its options and events are edited in the Object
    // Inspector under Core, and its methods called as Player.Core.Xxx
    property Core: TMPVCore read FCore;
  end;

procedure Register;

// -----------------------------------------------------------------------------

implementation

uses
  Clipbrd, Math;

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

{$IFDEF DARWIN}
var
  FMetalSupportCache: ShortInt = -1;

function TestMetalSupport: Boolean;
const
  libMetal = '/System/Library/Frameworks/Metal.framework/Metal';
var
  hMetal: TLibHandle;
  MTLCreateSystemDefaultDevice: function: Pointer; cdecl;
begin
  if FMetalSupportCache = -1 then
  begin
    FMetalSupportCache := 0;
    hMetal := LoadLibrary(libMetal);
    if hMetal <> 0 then
    begin
      Pointer(MTLCreateSystemDefaultDevice) := GetProcAddress(hMetal, 'MTLCreateSystemDefaultDevice');
      if Assigned(MTLCreateSystemDefaultDevice) and (MTLCreateSystemDefaultDevice() <> NIL) then
        FMetalSupportCache := 1;

      UnloadLibrary(hMetal);
    end;
  end;

  Result := (FMetalSupportCache = 1);
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{$IFDEF LCLGTK3}
// LazGdk3 does not import the X11 backend functions
function gdk_x11_window_get_xid(window: PGdkWindow): PtrUInt; cdecl; external 'libgdk-3.so.0';
{$ENDIF}

// -----------------------------------------------------------------------------


// -----------------------------------------------------------------------------


// -----------------------------------------------------------------------------

{$IFDEF LINUX}
function IsWaylandSession: Boolean;
begin
  Result := (GetEnvironmentVariable('WAYLAND_DISPLAY') <> '') or
            (LowerCase(GetEnvironmentVariable('XDG_SESSION_TYPE')) = 'wayland');
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{$IFDEF MPV_X11_ERRORS}
// mpv's X11 windows (embedding) set the X error handler of the whole process
// to theirs when they start and to Xlib's default one (which ends the process
// on any error) when they end. The toolkit's handler was lost: errors that
// GTK expects and ignores (e.g. destroying the GLX drawable of a closed
// window) ended the application. The handler of the toolkit is kept and
// restored when the last of these windows ends.
var
  GToolkitXErrorHandler: TXErrorHandler = NIL;
  GToolkitXErrorHandlerSaved: Boolean = False;
  GEmbeddedX11Count: Integer = 0;

// while another mpv window is open: like mpv's own handler, errors are not fatal
function IgnoreXError(ADisplay: PDisplay; AEvent: PXErrorEvent): cint; cdecl;
begin
  Result := 0;
end;

procedure SaveToolkitXErrorHandler;
begin
  if GToolkitXErrorHandlerSaved then Exit;
  GToolkitXErrorHandler := XSetErrorHandler(NIL);
  XSetErrorHandler(GToolkitXErrorHandler);
  GToolkitXErrorHandlerSaved := True;
end;

procedure EmbeddedX11Ended;
begin
  if GEmbeddedX11Count > 0 then Dec(GEmbeddedX11Count);
  if GEmbeddedX11Count > 0 then
    XSetErrorHandler(@IgnoreXError)
  else if GToolkitXErrorHandlerSaved then
    XSetErrorHandler(GToolkitXErrorHandler);
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{ TMPVCoreHelper }

// -----------------------------------------------------------------------------

function TMPVCoreHelper.GetScreenshotToBitmap(const AScreenshotMode: TMPVPlayerScreenshotMode = smVideo): TBitmap;
var
  w, h, i, DestStride: Integer;
  Raw: TBytes;
  SrcPtr, DestPtr: PByte;
  CopyOk: Boolean;
begin
  Result := NIL;
  if not GetScreenshotRaw(w, h, Raw, AScreenshotMode) then Exit;

  Result := TBitmap.Create;
  Result.PixelFormat := pf32bit;
  Result.Width := w;
  Result.Height := h;

  Result.BeginUpdate(False);
  try
    SrcPtr := @Raw[0];
    DestPtr := Result.RawImage.Data;
    DestStride := Result.RawImage.Description.BytesPerLine;

    // never write past the bitmap: a raw image that is not 32-bit (or
    // smaller than expected) overflowed the heap
    CopyOk := (DestPtr <> NIL) and (Result.RawImage.Description.BitsPerPixel = 32) and
      (DestStride >= w * 4) and (Result.RawImage.DataSize >= PtrUInt(DestStride) * PtrUInt(h));

    if CopyOk then
    begin
      if DestStride = w * 4 then
        Move(SrcPtr^, DestPtr^, w * 4 * h)
      else
        for i := 0 to h - 1 do
        begin
          Move(SrcPtr^, DestPtr^, w * 4);
          Inc(SrcPtr, w * 4);
          Inc(DestPtr, DestStride);
        end;
    end;
  finally
    Result.EndUpdate(False);
  end;

  if not CopyOk then
    FreeAndNil(Result);
end;

// -----------------------------------------------------------------------------

procedure TMPVCoreHelper.ScreenshotToClipboard(const AScreenshotMode: TMPVPlayerScreenshotMode = smVideo);
var
  Bmp: TBitmap;
begin
  Bmp := GetScreenshotToBitmap(AScreenshotMode);
  if Assigned(Bmp) then
  try
    Clipboard.Assign(Bmp);
  finally
    Bmp.Free;
  end;
end;

// -----------------------------------------------------------------------------

{ TMPVPlayer }

// -----------------------------------------------------------------------------

constructor TMPVPlayer.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  DoubleBuffered := True;
  Width := 320;
  Height := 240;
  TabStop := True;
  BevelOuter := bvNone;
  ParentBackground := False;
  ParentColor := False;
  Color := $101010;
  FullRepaint := False;
  Caption := '';

  {$IFDEF MPV_X11_ERRORS}
  if not (csDesigning in ComponentState) then
    SaveToolkitXErrorHandler;
  {$ENDIF}
  FEmbeddedX11 := False;

  FCore := TMPVCore.Create(Self);
  FCore.OnInternalVideoReconfig := @DoInternalVideoReconfig;
  FCore.OnInternalBeforeUnInitialize := @DoInternalBeforeUnInitialize;
  FCore.OnInternalBeforePlay := @DoInternalBeforePlay;
  FCore.OnInternalAfterUnInitialize := @DoInternalAfterUnInitialize;
  FCore.SetSubComponent(True);
  FAspectRatio := arDefault;
  FFontSize := 55;
  FLastFontSize := -1;
  FLastMarginX := -1;
  FLastMarginY := -1;
  FSafeMarginPercent := 10;
  FSafeZoneEnabled := False;
  FKeepAspect := True;
  FNoAudioDisplay := False;
  FRenderFail := rfNone;

  {$IFDEF WINDOWS}
  FRenderMode := rmEmbedding;
  {$ELSE}
  FRenderMode := rmOpenGL;
  {$ENDIF}

  FGL := NIL;
  FRenderGL := NIL;

  {$IFDEF ENABLE_BACKIMAGE}
  FBackImage := TPicture.Create;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

destructor TMPVPlayer.Destroy;
begin
  // close everything while the object is whole: the render context before
  // the core (UnInitialize calls DoInternalBeforeUnInitialize), and the core
  // before inherited Destroy, which destroys the handle and (gtk3) calls
  // DestroyWnd. Before, the core was freed first and DestroyWnd used it.
  if Assigned(FCore) then
  begin
    FCore.Close; // stop + UnInitialize
    FCore.OnInternalBeforeUnInitialize := NIL;
    FCore.OnInternalVideoReconfig := NIL;
    FCore.OnInternalBeforePlay := NIL;
    FCore.OnInternalAfterUnInitialize := NIL;
  end;
  UnInitializeRender;
  FreeAndNil(FCore);

  {$IFDEF ENABLE_BACKIMAGE}
  FreeAndNil(FBackImage);
  {$ENDIF}

  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.Loaded;
begin
  inherited Loaded;
  // StartOptions saved by older versions have every default option
  if Assigned(FCore) then FCore.CompactStartOptions;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.UnInitializeRender;
begin
  if Assigned(FRenderGL) or Assigned(FGL) then
    UnInitializeRenderGL;
  {$IFDEF SDL2}
  if Assigned(FRenderSDL) then
    UnInitializeRenderSDL;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoInternalBeforeUnInitialize(Sender: TObject);
begin
  // the core is closing (Close, "quit", Destroy): mpv requires the render
  // context to be freed before mpv_terminate_destroy
  UnInitializeRender;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoInternalAfterUnInitialize(Sender: TObject);
begin
  {$IFDEF MPV_X11_ERRORS}
  if FEmbeddedX11 then
  begin
    FEmbeddedX11 := False;
    EmbeddedX11Ended;
  end;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoInternalBeforePlay(Sender: TObject);
begin
  if not FCore.Initialized then InitializePlayer;
  {$IFDEF MPVGL_MAINTHREAD}
  // vo=libmpv needs a render context when the file starts
  if Assigned(FRenderGL) then FRenderGL.PrepareRender;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

{$IFDEF DARWIN}
procedure TMPVPlayer.CreateWnd;
begin
  inherited CreateWnd;
  NSView(Self.Handle).setWantsLayer(True);
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{$IFDEF LCLGTK3}
procedure TMPVPlayer.DestroyWnd;
begin
  // gtk3 destroys the panel's X window when LCL recreates the handle (e.g. when
  // the panel is moved to another form), and mpv's embedded window with it;
  // mpv then fails on XDestroyWindow (BadWindow) and Xlib ends the process.
  // Stop mpv while its parent still exists; Play initializes it again with
  // the new window.
  if Assigned(FCore) and (FRenderMode = rmEmbedding) and FCore.Initialized then
    FCore.Close;

  inherited DestroyWnd;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

function TMPVPlayer.GetWID: Int64;
{$IFDEF LCLGTK2}
var
  Widget: PGtkWidget;
{$ENDIF}
{$IFDEF LCLGTK3}
var
  Widget3: PGtkWidget;
  GdkWin3: PGdkWindow;
{$ENDIF}
begin
  {$IFDEF LCLGTK2}
  {$PUSH}{$WARN 4055 OFF} // the handle of a gtk2 control is its widget
  // the panel's client widget: the handle is a GtkFrame without a window of
  // its own, so its "window" was the form's, and mpv (or SDL) drew over the
  // whole form (two players on one form took the same window)
  Widget := GetFixedWidget(Pointer(Self.Handle));
  if Widget = NIL then
    Widget := PGtkWidget(Self.Handle);
  {$POP}

  if Assigned(Widget) and not GTK_WIDGET_REALIZED(Widget) then
    gtk_widget_realize(Widget);

  if Assigned(Widget) and Assigned(Widget^.window) then
    Result := Int64(GDK_WINDOW_XWINDOW(Widget^.window))
  else
    Result := 0;
  {$ELSE}
    {$IFDEF LCLGTK3}
    if not Self.HandleAllocated then
      Self.HandleNeeded;

    Widget3 := TGtk3Widget(Self.Handle).Widget;

    if not gtk_widget_get_realized(Widget3) then
      gtk_widget_realize(Widget3);

    GdkWin3 := gtk_widget_get_window(Widget3);

    if Assigned(GdkWin3) then
      Result := Int64(gdk_x11_window_get_xid(GdkWin3))
    else
      Result := 0;
    {$ELSE}
      {$IF DEFINED(LCLQt5) OR DEFINED(LCLQt6)}
      if not Self.HandleAllocated then
        Self.HandleNeeded;

      Result := Int64(QWidget_winId(TQtWidget(Self.Handle).Widget));
      {$ELSE}
      Result := Int64(PtrUInt(Self.Handle)); // Windows(HWND) y macOS(NSView)
      {$ENDIF}
    {$ENDIF}
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function TMPVPlayer.InitializePlayer: Boolean;
var
  RenderOk: Boolean;

  procedure SetOptions;
  begin
    // the options of this session only: they're built again every time, so
    // a render mode, KeepAspect... set before don't stay in StartOptions
    with FCore.RuntimeOptions do
    begin
      Clear;
      if not FKeepAspect then
        Add('keepaspect=no');

      if FNoAudioDisplay then
        Add('audio-display=no');

      {$IFDEF DARWIN}
      if (FRenderMode = rmEmbedding) and TestMetalSupport then
      begin
        Add('vo=gpu-next');
        Add('gpu-api=vulkan');
        // only when the user wants hardware decoding (UseHWDec)
        if FCore.UseHWDec then Add('hwdec=auto');
      end
      else if FRenderMode = rmOpenGL then
        Add('vo=libmpv');
      {$ELSE}
      if FRenderMode = rmOpenGL then
        Add('vo=libmpv');
      {$ENDIF}
      {$IFDEF SDL2}
      if FRenderMode = rmSDL2 then
        Add('vo=libmpv');
      {$ENDIF}
      Add('gpu-hwdec-interop=auto');

      // before, it was set before the core existed and it was lost
      // (arDefault is mpv's default: nothing to set)
      if FAspectRatio <> arDefault then
        Add('video-aspect-override=' + MPV_ASPECT_RATIOS[FAspectRatio]);
    end;
  end;

begin
  {$IFDEF LINUX}
  // first: the options below depend on the render mode
  if (FRenderMode = rmEmbedding) and IsWaylandSession then
    FRenderMode := rmOpenGL;
  {$ENDIF}

  SetOptions;
  Result := FCore.Initialize(GetWID);
  if not Result then Exit;

  RenderOk := True;
  if FRenderMode = rmOpenGL then
  begin
    RenderOk := InitializeRenderGL;
    if not RenderOk then UnInitializeRenderGL;
  end
  {$IFDEF SDL2}
  else if FRenderMode = rmSDL2 then
  begin
    RenderOk := InitializeRenderSDL;
    if not RenderOk then UnInitializeRenderSDL;
  end
  {$ENDIF};

  if not RenderOk and (FRenderFail = rfSwitchToEmbedding) then
  begin
    // the core was started with vo=libmpv, which shows nothing without a
    // render context: start it again for the window
    FRenderMode := rmEmbedding;
    FCore.UnInitialize;
    SetOptions;
    Result := FCore.Initialize(GetWID);
  end;

  {$IFDEF MPV_X11_ERRORS}
  FEmbeddedX11 := Result and (FRenderMode = rmEmbedding);
  if FEmbeddedX11 then Inc(GEmbeddedX11Count);
  {$ENDIF}

  if Result and FSafeZoneEnabled then
    EnforceSubtitleSafeZone(True);
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.Resize;
begin
  inherited Resize;
  RecalcOSDMetrics;
  {$IFDEF SDL2}
  // the texture follows the window's size: draw again, also while paused
  if Assigned(FRenderSDL) then FRenderSDL.Render(True);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoInternalVideoReconfig(Sender: TObject);
begin
  RecalcOSDMetrics;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.RecalcOSDMetrics;
var
  VideoW, VideoH, VideoDW, VideoDH: Int64;
  Crop: TRect;
  VideoAspect: Double;
  EffectiveW, EffectiveH: Double;
  BlackBarX, BlackBarY: Double;
  FontRefH: Double;
  TargetMarginXPx, TargetMarginYPx: Double;
  MarginMultiplier: Double;
  NewFontSize: Double;
  NewMarginX, NewMarginY: Int64;
begin
  if Assigned(FCore) and FCore.Initialized then
  begin
    // aspect of the image as it's shown: "width"/"height" are the coded size,
    // without the display aspect (anamorphic) or the crop (auto-crop), so a
    // cropped 2.35:1 video was measured as the 16:9 frame it comes in
    VideoW := FCore.GetVideoWidth;
    VideoH := FCore.GetVideoHeight;
    VideoDW := FCore.mpv_get_property_int64('video-params/dw');
    VideoDH := FCore.mpv_get_property_int64('video-params/dh');
    if (VideoDW <= 0) or (VideoDH <= 0) then
    begin
      VideoDW := VideoW;
      VideoDH := VideoH;
    end;

    if (VideoW > 0) and (VideoH > 0) and (VideoDW > 0) and (VideoDH > 0) and (ClientHeight > 0) then
    begin
      Crop := FCore.VideoCrop;
      if not Crop.IsEmpty then
        VideoAspect := (Crop.Width * (VideoDW / VideoW)) / (Crop.Height * (VideoDH / VideoH))
      else
        VideoAspect := VideoDW / VideoDH;

      if (ClientWidth / ClientHeight) < VideoAspect then
      begin
        EffectiveW := ClientWidth;
        EffectiveH := ClientWidth / VideoAspect;
        BlackBarX := 0;
        BlackBarY := (ClientHeight - EffectiveH) / 2.0;
      end
      else
      begin
        EffectiveW := ClientHeight * VideoAspect;
        EffectiveH := ClientHeight;
        BlackBarX := (ClientWidth - EffectiveW) / 2.0;
        BlackBarY := 0;
      end;

      MarginMultiplier := FSafeMarginPercent / 100.0;
      TargetMarginXPx := BlackBarX + (EffectiveW * MarginMultiplier);
      TargetMarginYPx := BlackBarY + (EffectiveH * MarginMultiplier);

      NewMarginX := Round(TargetMarginXPx * (720.0 / ClientHeight));
      NewMarginY := Round(TargetMarginYPx * (720.0 / ClientHeight));
      // the text size follows the height of a 16:9 frame as wide as the
      // image (not more than the window), not the image height: a wide video
      // (2.35:1, or auto-cropped) has a lower image and the text got smaller,
      // it must look the same as with the black bars in the image. Narrower
      // videos (4:3) keep their height.
      FontRefH := EffectiveW * (9 / 16);
      if FontRefH > ClientHeight then FontRefH := ClientHeight;
      if FontRefH < EffectiveH then FontRefH := EffectiveH;
      // decimals keep the scaling continuous; 0.1 steps avoid needless updates
      NewFontSize := Round(FFontSize * (FontRefH / ClientHeight) * 10) / 10;

      if (Abs(NewFontSize - FLastFontSize) > 0.01) or (NewMarginX <> FLastMarginX) or (NewMarginY <> FLastMarginY) then
      begin
        FCore.mpv_set_property_double('osd-font-size', NewFontSize);
        FCore.mpv_set_property_int64('osd-margin-x', NewMarginX);
        FCore.mpv_set_property_int64('osd-margin-y', NewMarginY);
        FCore.mpv_set_property_double('sub-font-size', NewFontSize);
        FCore.mpv_set_property_int64('sub-margin-x', NewMarginX);
        FCore.mpv_set_property_int64('sub-margin-y', NewMarginY);

        FLastFontSize := NewFontSize;
        FLastMarginX := NewMarginX;
        FLastMarginY := NewMarginY;
        FCore.InvalidateOverlayText;
      end;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.SetRenderMode(const AValue: TMPVPlayerRenderMode);
begin
  if not FCore.Initialized and (FRenderMode <> AValue) then
    FRenderMode := AValue;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.SetFontSize(const AValue: Integer);
begin
  if FFontSize = AValue then Exit;
  if AValue < 10 then
    FFontSize := 10
  else if AValue > 200 then
    FFontSize := 200
  else
    FFontSize := AValue;

  if Assigned(FCore) and FCore.Initialized then Resize;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.SetSafeMarginPercent(const AValue: Byte);
begin
  if FSafeMarginPercent = AValue then Exit;

  if AValue > 50 then
    FSafeMarginPercent := 50
  else
    FSafeMarginPercent := AValue;

  if Assigned(FCore) and FSafeZoneEnabled then EnforceSubtitleSafeZone(True);
end;

// -----------------------------------------------------------------------------

{$IFDEF BGLCONTROLS}
procedure TMPVPlayer.SetOnDraw(const AValue: TMPVPlayerDrawEvent);
begin
  FOnDrawEvent := AValue;
  // before, it was only passed when the renderer was created
  if Assigned(FRenderGL) then FRenderGL.OnDraw := AValue;
end;

// -----------------------------------------------------------------------------
{$ENDIF}

procedure TMPVPlayer.SetSafeZoneEnabled(const AValue: Boolean);
begin
  if FSafeZoneEnabled = AValue then Exit;
  EnforceSubtitleSafeZone(AValue);
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.SetVideoAspectRatio(const AValue: TMPVPlayerVideoAspectRatio);
begin
  FAspectRatio := AValue;

  // before the core starts it's in its options (InitializePlayer)
  if Assigned(FCore) and FCore.Initialized then
    FCore.mpv_set_option_string_('video-aspect-override=' + AspectOverrideValue);
end;

// -----------------------------------------------------------------------------

// mpv 0.40 deprecated -1 (and 0) for "no override" in favour of "no", but
// before 0.40 "no" meant 0 (square pixels). 0.40 also added "ignore" to
// video-aspect-method: that tells which one this mpv takes
function TMPVPlayer.AspectOverrideValue: String;
begin
  Result := MPV_ASPECT_RATIOS[FAspectRatio];
  if (FAspectRatio = arDefault) and Assigned(FCore) and FCore.Initialized and
    (Pos('ignore', FCore.mpv_get_property_string_('option-info/video-aspect-method/choices')) > 0) then
    Result := 'no';
end;

// -----------------------------------------------------------------------------

function TMPVPlayer.CycleVideoAspectRatio: TMPVPlayerVideoAspectRatio;
var
  i, c: Integer;
begin
  c := 0;
  for i := 0 to High(MPV_ASPECT_RATIO_CYCLE) do
    if MPV_ASPECT_RATIO_CYCLE[i] = FAspectRatio then
    begin
      c := i;
      Break;
    end;
  Inc(c);
  if c > High(MPV_ASPECT_RATIO_CYCLE) then
    c := 0;

  FAspectRatio := MPV_ASPECT_RATIO_CYCLE[c];
  SetVideoAspectRatio(FAspectRatio);
  Result := FAspectRatio;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.EnforceSubtitleSafeZone(const AEnable: Boolean);
var
  TitleMargin, TitleBox: Double;
begin
  FSafeZoneEnabled := AEnable;
  if not Assigned(FCore) then Exit;

  // labeled entries of the core's filter chain: SetVideoFilters doesn't
  // remove them anymore
  if AEnable then
  begin
    TitleMargin := FSafeMarginPercent / 100.0;
    TitleBox := 1.0 - (TitleMargin * 2.0);
    FCore.SetVideoFilterEntry('actionsafe', LavfiActionSafe);
    FCore.SetVideoFilterEntry('titlesafe', Format(LavfiTitleSafe,
      [TitleMargin, TitleMargin, TitleBox, TitleBox], FCore.FormatSettings));
    if FCore.Initialized then Resize;
  end
  else
  begin
    FCore.SetVideoFilterEntry('actionsafe', '');
    FCore.SetVideoFilterEntry('titlesafe', '');
  end;
end;

// -----------------------------------------------------------------------------

function TMPVPlayer.InitializeRenderGL: Boolean;
begin
  if Assigned(FRenderGL) or Assigned(FGL) then
      UnInitializeRenderGL;

  FGL := TUWOpenGLControl.Create(Self);
  {$IFDEF LCLGTK3}
  // mpv needs no depth buffer, and with one GtkGLArea enables GL_DEPTH_TEST
  FGL.DepthBits := 0;
  {$ENDIF}
  FGL.Parent := Self;
  FGL.Align := alClient;
  FGL.OnClick := @DoGLClick;
  FGL.OnDblClick := @DoGLDblClick;
  FGL.OnMouseDown := @DoGLMouseDown;
  FGL.OnMouseUp := @DoGLMouseUp;
  FGL.OnMouseMove := @DoGLMouseMove;
  FGL.OnMouseWheel := @DoGLMouseWheel;
  FGL.OnBeforeDestroyWnd := @DoGLBeforeDestroyWnd;
  FGL.PopupMenu := PopupMenu;
  FGL.OnPaint := @DoOnPaint;
  FGL.OnResize := @DoOnGLResize;
  FRenderGL := TMPVPlayerRenderGL.Create(FGL, FCore.mpv_handle,
    Round(FGL.ClientWidth * GLRenderScale), Round(FGL.ClientHeight * GLRenderScale));
  {$IFDEF BGLCONTROLS}
  FRenderGL.DrawSender := Self;
  FRenderGL.OnDraw := FOnDrawEvent;
  {$ENDIF}
  Result := FRenderGL.Active;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.StopRenderGL;
var
  Stuck: Boolean;
begin
  if not Assigned(FRenderGL) then Exit;
  FRenderGL.Terminate;
  Stuck := FRenderGL.Stuck;
  FreeAndNil(FRenderGL);

  // mpv must not be destroyed while that thread keeps its render context
  // (see TMPVCore.DestroyHandle)
  if Stuck then FCore.RenderStuck := True;

  if Stuck and Assigned(FGL) then
  begin
    // the render thread didn't end and still draws on it: don't free it
    // (it's freed with the player); a new one is created for the next file
    FGL.Visible := False;
    FGL.OnPaint := NIL;
    FGL.OnResize := NIL;
    FGL.OnBeforeDestroyWnd := NIL;
    FGL := NIL;
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoGLBeforeDestroyWnd(Sender: TObject);
begin
  // the form is freed before the player: its windows are destroyed first,
  // while the render thread could still draw on the GL control (X error
  // BadDrawable). The control itself is freed later, in UnInitializeRenderGL.
  StopRenderGL;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.UnInitializeRenderGL;
begin
  StopRenderGL;

  if Assigned(FGL) then
  begin
    {$IFDEF LCLCocoa}
    // LCL Cocoa remembers the view of the last mouse down ("tracked control")
    // and clears it only with the mouse up on that same view. A right click
    // on the video opens the popup menu, which takes the mouse up, so it is
    // left pointing to this view; freeing it (Close, another video) left a
    // dangling object, messaged on the next drag of a scroll bar knob
    // (NSScroller trackKnob -> TCocoaApplication.nextEventMatchingMask ->
    // objc_msgSend: access violation). Nothing is being dragged here.
    {$IF DECLARED(TrackedControl)}
    TrackedControl := NIL; // Lazarus 4.x
    {$ELSEIF DECLARED(TCocoaMouseEventState)}
    if Assigned(CocoaWidgetSetState) then
      CocoaWidgetSetState.mouseEvent.trackedControl := NIL; // Lazarus 5 (main)
    {$ELSE}
      {$WARNING LCL Cocoa: tracked control not found, the scroll bar access violation is not fixed}
    {$ENDIF}
    {$ENDIF}
    FreeAndNil(FGL);
    Invalidate;
  end;
end;

// -----------------------------------------------------------------------------

{$IFDEF SDL2}
function TMPVPlayer.InitializeRenderSDL: Boolean;
begin
  if Assigned(FRenderSDL) then
     UnInitializeRenderSDL;

  // the native window, as mpv's wid (before: the LCL handle, a GtkWidget or
  // QWidget pointer on Linux)
  FRenderSDL := TMPVPlayerRenderSDL.Create(HWND(GetWID), FCore.mpv_handle);
  Result := FRenderSDL.Active;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.UnInitializeRenderSDL;
begin
  if Assigned(FRenderSDL) then FreeAndNil(FRenderSDL);
end;
{$ENDIF}

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoOnPaint(Sender: TObject);
begin
  {$IFDEF MPVGL_MAINTHREAD}
  if Assigned(FRenderGL) then
    FRenderGL.Paint;
  {$ELSE}
  // the values mpv reported: no synchronous mpv call in every paint
  if Assigned(FRenderGL) and (FCore.ObservedDuration > 0) and FCore.ObservedPause then
    FRenderGL.Render(True);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function TMPVPlayer.GLRenderScale: Double;
begin
  // pixels of the GL surface per LCL pixel. Only macOS with
  // ocoMacRetinaMode has a surface bigger than the control.
  Result := 1;
  {$IFDEF LCLCocoa}
  if Assigned(FGL) and (ocoMacRetinaMode in FGL.Options) then
    Result := FGL.GetCanvasScaleFactor;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoGLClick(Sender: TObject);
begin
  Click;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoGLDblClick(Sender: TObject);
begin
  DblClick;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoGLMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if Assigned(OnMouseDown) then OnMouseDown(Self, Button, Shift, X, Y);
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoGLMouseUp(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if Assigned(OnMouseUp) then OnMouseUp(Self, Button, Shift, X, Y);
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoGLMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
begin
  if Assigned(OnMouseMove) then OnMouseMove(Self, Shift, X, Y);
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoGLMouseWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
begin
  // OnMouseWheel, then OnMouseWheelUp/Down, like a wheel on the panel; the
  // GL control doesn't pass it on to the panel again
  DoMouseWheel(Shift, WheelDelta, MousePos);
  Handled := True;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayer.DoOnGLResize(Sender: TObject);
begin
  if Assigned(FRenderGL) then
    FRenderGL.UpdateThreadSize(Round(FGL.ClientWidth * GLRenderScale), Round(FGL.ClientHeight * GLRenderScale));
end;

// -----------------------------------------------------------------------------

{$IFDEF ENABLE_BACKIMAGE}
procedure TMPVPlayer.EraseBackground(DC: HDC);
const
  MAX_UI_SIZE = 300;
var
  FCanvas: TCanvas;
  R, aRect: TRect;
  scaledWidth, scaledHeight : Integer;
  ScaleFactor: Double;
  OldAntialias: TAntialiasingMode;
begin
  if Assigned(FCore) and FCore.Initialized then
  begin
    inherited;
    Exit;
  end;

  FCanvas := (Self as TCustomControl).Canvas;
  aRect := Rect(0, 0, Self.Width, Self.Height);

  if (FCanvas <> NIL) then
  begin
    if DC <> 0 then FCanvas.Handle := DC;
    FCanvas.Brush.Color := Color;
    FCanvas.FillRect(aRect);

    if not (csDesigning in ComponentState) then
    begin
      if Assigned(FBackImage) and (FBackImage.Width > 0) and (FBackImage.Height > 0) then
      begin
        ScaleFactor := Min(aRect.Width / FBackImage.Width, aRect.Height / FBackImage.Height);
        if ScaleFactor > 1 then ScaleFactor := 1;
        scaledWidth  := Round(FBackImage.Width * ScaleFactor);
        scaledHeight := Round(FBackImage.Height * ScaleFactor);

        if scaledWidth > MAX_UI_SIZE then
        begin
          ScaleFactor  := MAX_UI_SIZE / scaledWidth;
          scaledWidth  := Round(scaledWidth * ScaleFactor);
          scaledHeight := Round(scaledHeight * ScaleFactor);
        end;

        if scaledHeight > MAX_UI_SIZE then
        begin
          ScaleFactor  := MAX_UI_SIZE / scaledHeight;
          scaledWidth  := Round(scaledWidth * ScaleFactor);
          scaledHeight := Round(scaledHeight * ScaleFactor);
        end;

        R.Left := (aRect.Width - scaledWidth) div 2;
        R.Top := (aRect.Height - scaledHeight) div 2;
        R.Right := R.Left + scaledWidth;
        R.Bottom := R.Top + scaledHeight;

        OldAntialias := FCanvas.AntialiasingMode;
        FCanvas.AntialiasingMode := amOn;
        FCanvas.StretchDraw(R, FBackImage.Graphic);
        FCanvas.AntialiasingMode := OldAntialias;
      end;
    end
    else
      FCanvas.DrawFocusRect(aRect);

    if DC <> 0 then FCanvas.Handle := 0;
  end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{$IFDEF ENABLE_SMPTE}
{$ENDIF}

{$IFDEF ENABLE_EXT_EVENTS}
{$ENDIF}

{$IFDEF ENABLE_EXT_STATUS}
{$ENDIF}

{$IFDEF ENABLE_EXT_EQUALIZER}
{$ENDIF}

// -----------------------------------------------------------------------------

procedure Register;
begin
  RegisterComponents('URUWorks Multimedia', [TMPVCore, TMPVPlayer]);
end;

// -----------------------------------------------------------------------------

initialization
  {$I MPVPlayer.lrs}

// -----------------------------------------------------------------------------

end.
