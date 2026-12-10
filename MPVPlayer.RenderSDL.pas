{*
 *  URUWorks MPVPlayer
 *
 *  Author  : URUWorks
 *  Website : uruworks.net
 *
 *  The contents of this file are used with permission, subject to
 *  the Mozilla Public License Version 2.0 (the "License"); you may
 *  not use this file except in compliance with the License.
 *  You may obtain a copy of the License at
 *  http://www.mozilla.org/MPL/2.0.html
 *
 *  Software distributed under the License is distributed on an
 *  "AS IS" basis, WITHOUT WARRANTY OF ANY KIND, either express or
 *  implied. See the License for the specific language governing
 *  rights and limitations under the License.
 *
 *  Copyright (C) 2021-2026 URUWorks, uruworks@gmail.com.
 *}

unit MPVPlayer.RenderSDL;

// -----------------------------------------------------------------------------

{$I MPVPlayer.inc}

interface

uses
  Classes, SysUtils, ctypes, LCLType, sdl2lib, libMPV.Client, libMPV.Render, MPVPlayer.Core;

// -----------------------------------------------------------------------------

type

  { TMPVSDLOutput }

  // SDL's window, renderer and texture over the player's native window, and
  // mpv's software render context drawn into the texture. SDL's objects
  // belong to the thread that creates them: one thread creates, draws and
  // frees all of it. That is the render thread, or with MPVSDL_MAINTHREAD
  // (macOS, where SDL's video only works in the main thread) the GUI thread.
  TMPVSDLOutput = class
  private
    FError: mpv_error;
    mpvRenderParams: array[0..2] of mpv_render_param;
    mpvUpdateParams: array[0..5] of mpv_render_param;
    FBlockForTargetTime: cint;
    sdlWindow: PSDL_Window;
    sdlRenderer: PSDL_Renderer;
    sdlTexture: PSDL_Texture;
    sdlTexSize: array[0..1] of cint;
    sdlStride: csize_t;
    sdlVideo: Boolean;  // holds a reference of SDL's video subsystem
    sdlLib: Boolean;    // holds a reference of pl_SDL2's library
  public
    RenderContext: pmpv_render_context;
    // AAdvanced: MPV_RENDER_PARAM_ADVANCED_CONTROL, only for the render
    // thread (the GUI thread also sends synchronous commands to mpv)
    function Init(const AWindow: HWND; const AMPV: Pmpv_handle; const AAdvanced: Boolean;
      const ACallback: mpv_render_update_fn; const ACallbackCtx: Pointer): Boolean;
    procedure Done;
    // mpv's current frame, drawn and presented
    procedure Draw;
    property Error: mpv_error read FError;
  end;

  { TMPVPlayerRenderSDL }

  TMPVPlayerRenderSDL = class;

  {$IFNDEF MPVSDL_MAINTHREAD}
  { TMPVPlayerRenderThread }

  TMPVPlayerRenderThread = class(TThread)
  private
    FHandle: HWND;
    mpvHandle: Pmpv_handle;
    FOutput: TMPVSDLOutput;
    ReadyEvent: PRTLEvent;
  protected
    procedure TerminatedSet; override;
  public
    Owner: TMPVPlayerRenderSDL;
    Event: PRTLEvent;
    IsRenderActive: Boolean;
    ForceInvalidateContext: Boolean;
    constructor Create(ACtrlHandle: HWND; AMPVHandle: Pmpv_handle; AOwner: TMPVPlayerRenderSDL);
    destructor Destroy; override;
    procedure Execute; override;
  end;
  {$ENDIF}

  { TMPVPlayerRenderSDL }

  TMPVPlayerRenderSDL = class
  private
    FLibLoaded: Boolean; // holds a reference of the render functions
    {$IFDEF MPVSDL_MAINTHREAD}
    // mpv's update callback runs on mpv's threads and only signals FWaker,
    // which queues DoQueuedUpdate in the GUI thread
    FOutput: TMPVSDLOutput;
    FWaker: TMPVWaker;
    FActive: Boolean;
    procedure DoQueuedUpdate;
    {$ELSE}
    FThread: TMPVPlayerRenderThread;
    {$ENDIF}
    function GetRenderActive: Boolean;
  public
    // ACtrlHandle: the native window (HWND, X11 window, NSView), as for mpv's "wid"
    constructor Create(ACtrlHandle: HWND; AMPVHandle: Pmpv_handle);
    destructor Destroy; override;
    // draws the current frame again (ForceInvalidate: also without a new one,
    // e.g. after a resize while paused)
    procedure Render(const ForceInvalidate: Boolean = False);

    property Active: Boolean read GetRenderActive;
  end;

// -----------------------------------------------------------------------------

implementation

uses
  Math;

// -----------------------------------------------------------------------------

// the render calls with the floating point exceptions masked (MPVMaskFPU):
// in the GUI thread they aren't
function MaskedRenderCreate(var ARes: Pmpv_render_context; var AMPV: mpv_handle; AParams: Pmpv_render_param): cint;
var
  fpu: TFPUExceptionMask;
begin
  fpu := MPVMaskFPU;
  try
    Result := mpv_render_context_create(ARes, AMPV, AParams);
  finally
    MPVRestoreFPU(fpu);
  end;
end;

function MaskedRender(var ACtx: mpv_render_context; AParams: Pmpv_render_param): cint;
var
  fpu: TFPUExceptionMask;
begin
  fpu := MPVMaskFPU;
  try
    Result := mpv_render_context_render(ACtx, AParams);
  finally
    MPVRestoreFPU(fpu);
  end;
end;
var
  // SDL2LIB_Initialize/Finalize load and unload the library: once for all players
  GSDLLibCount: Integer = 0;
  GSDLLibLock: TRTLCriticalSection;

// -----------------------------------------------------------------------------

{ TMPVSDLOutput }

// -----------------------------------------------------------------------------

function TMPVSDLOutput.Init(const AWindow: HWND; const AMPV: Pmpv_handle; const AAdvanced: Boolean;
  const ACallback: mpv_render_update_fn; const ACallbackCtx: Pointer): Boolean;
begin
  Result := False;

  EnterCriticalSection(GSDLLibLock);
  try
    if GSDLLibCount = 0 then SDL2LIB_Initialize;
    Inc(GSDLLibCount);
  finally
    LeaveCriticalSection(GSDLLibLock);
  end;
  sdlLib := True;
  // "1": SDL doesn't install its SIGINT/SIGTERM handlers
  SDL_SetHint(SDL_HINT_NO_SIGNAL_HANDLERS, '1');

  // reference counted by SDL (SDL_Init/SDL_Quit of one player shut it down
  // for the others)
  FError := SDL_InitSubSystem(SDL_INIT_VIDEO);
  if FError < 0 then // 0 on success and a negative error code on failure.
    Exit;
  sdlVideo := True;

  {$PUSH}{$WARN 4055 OFF} // a native window id
  sdlWindow := SDL_CreateWindowFrom(Pointer(AWindow));
  {$POP}
  if sdlWindow = NIL then // Failed to create SDL window
  begin
    FError := -1;
    Exit;
  end;

  sdlRenderer := SDL_CreateRenderer(sdlWindow, -1, 0);
  if sdlRenderer = NIL then // before: "@sdlRenderer = NIL", never true
  begin
    FError := -2;
    Exit;
  end;

  mpvRenderParams[0]._type := MPV_RENDER_PARAM_API_TYPE;
  mpvRenderParams[0].Data  := PChar(MPV_RENDER_API_TYPE_SW);
  if AAdvanced then
  begin
    mpvRenderParams[1]._type := MPV_RENDER_PARAM_ADVANCED_CONTROL;
    mpvRenderParams[1].Data  := @MPV_RENDER_PARAM_ADVANCED_CONTROL_ENABLED;
  end
  else
  begin
    mpvRenderParams[1]._type := MPV_RENDER_PARAM_INVALID;
    mpvRenderParams[1].Data  := NIL;
  end;
  mpvRenderParams[2]._type := MPV_RENDER_PARAM_INVALID;
  mpvRenderParams[2].Data  := NIL;

  FError := MaskedRenderCreate(RenderContext, AMPV^, Pmpv_render_param(@mpvRenderParams[0]));
  if FError <> MPV_ERROR_SUCCESS then
  begin
    RenderContext := NIL;
    Exit;
  end;

  // SDL_PIXELFORMAT_RGBX8888 is 0xRRGGBBXX in a 32-bit word: X, B, G, R in
  // memory on little endian, mpv's "0bgr"
  mpvUpdateParams[0]._type := MPV_RENDER_PARAM_SW_SIZE;
  mpvUpdateParams[0].Data  := @sdlTexSize[0];
  mpvUpdateParams[1]._type := MPV_RENDER_PARAM_SW_FORMAT;
  mpvUpdateParams[1].Data  := PChar('0bgr');
  mpvUpdateParams[2]._type := MPV_RENDER_PARAM_SW_STRIDE;
  mpvUpdateParams[2].Data  := @sdlStride;
  mpvUpdateParams[3]._type := MPV_RENDER_PARAM_SW_POINTER;
  mpvUpdateParams[3].Data  := NIL;
  // the GUI thread must not wait in mpv_render_context_render for the
  // frame's display time (mpv's default: 1, fine for the render thread)
  FBlockForTargetTime := Ord(AAdvanced);
  mpvUpdateParams[4]._type := MPV_RENDER_PARAM_BLOCK_FOR_TARGET_TIME;
  mpvUpdateParams[4].Data  := @FBlockForTargetTime;
  mpvUpdateParams[5]._type := MPV_RENDER_PARAM_INVALID;
  mpvUpdateParams[5].Data  := NIL;

  sdlTexSize[0] := 0;
  sdlTexSize[1] := 0;

  mpv_render_context_set_update_callback(RenderContext^, ACallback, ACallbackCtx);

  Result := True;
end;

// -----------------------------------------------------------------------------

procedure TMPVSDLOutput.Done;
begin
  if Assigned(RenderContext) then
  begin
    mpv_render_context_set_update_callback(RenderContext^, NIL, NIL);
    mpv_render_context_free(RenderContext^);
    RenderContext := NIL;
  end;

  if Assigned(sdlTexture) then SDL_DestroyTexture(sdlTexture);
  if Assigned(sdlRenderer) then SDL_DestroyRenderer(sdlRenderer);
  if Assigned(sdlWindow) then SDL_DestroyWindow(sdlWindow);
  sdlTexture := NIL;
  sdlRenderer := NIL;
  sdlWindow := NIL;

  if sdlVideo then SDL_QuitSubSystem(SDL_INIT_VIDEO);
  sdlVideo := False;

  if sdlLib then
  begin
    EnterCriticalSection(GSDLLibLock);
    try
      Dec(GSDLLibCount);
      if GSDLLibCount = 0 then SDL2LIB_Finalize;
    finally
      LeaveCriticalSection(GSDLLibLock);
    end;
    sdlLib := False;
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVSDLOutput.Draw;
var
  w, h : cint;
  pixels : Pointer;
  pitch : cint; // SDL writes an int: before, a size_t whose high half was garbage
begin
  if not Assigned(RenderContext) then Exit;

  w := 0;
  h := 0;
  SDL_GetWindowSize(sdlWindow, @w, @h);
  if (w <= 0) or (h <= 0) then Exit;

  if not Assigned(sdlTexture) or (sdlTexSize[0] <> w) or (sdlTexSize[1] <> h) then
  begin
    if Assigned(sdlTexture) then SDL_DestroyTexture(sdlTexture);
    sdlTexture := SDL_CreateTexture(sdlRenderer, SDL_PIXELFORMAT_RGBX8888, SDL_TEXTUREACCESS_STREAMING, w, h);
    if not Assigned(sdlTexture) then Exit;
    sdlTexSize[0] := w;
    sdlTexSize[1] := h;
  end;

  pixels := NIL;
  pitch := 0;
  if (SDL_LockTexture(sdlTexture, NIL, @pixels, @pitch) < 0) or (pixels = NIL) then Exit;

  sdlStride := pitch;
  mpvUpdateParams[3].Data := pixels;
  FError := MaskedRender(RenderContext^, Pmpv_render_param(@mpvUpdateParams[0]));

  SDL_UnlockTexture(sdlTexture);
  SDL_RenderCopy(sdlRenderer, sdlTexture, NIL, NIL);
  SDL_RenderPresent(sdlRenderer);
end;

{$IFNDEF MPVSDL_MAINTHREAD}
// -----------------------------------------------------------------------------

{ libmpv render wakeup_events }

// -----------------------------------------------------------------------------

procedure LIBMPV_RENDER_EVENT(Sender: Pointer); cdecl;
begin
  // from mpv's threads: only signal the render thread
  if (Sender <> NIL) then TMPVPlayerRenderSDL(Sender).Render;
end;

// -----------------------------------------------------------------------------

{ TMPVPlayerRenderThread }

// -----------------------------------------------------------------------------

constructor TMPVPlayerRenderThread.Create(ACtrlHandle: HWND; AMPVHandle: Pmpv_handle; AOwner: TMPVPlayerRenderSDL);
begin
  inherited Create(True);

  FreeOnTerminate := False;
  Event := RTLEventCreate;
  ReadyEvent := RTLEventCreate;
  FHandle := ACtrlHandle;
  mpvHandle := AMPVHandle;
  Owner := AOwner;
  FOutput := TMPVSDLOutput.Create;
  IsRenderActive := False;
  ForceInvalidateContext := False;
end;

// -----------------------------------------------------------------------------

destructor TMPVPlayerRenderThread.Destroy;
begin
  FOutput.Free;
  RTLEventDestroy(ReadyEvent);
  RTLEventDestroy(Event);
  Owner := NIL;

  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayerRenderThread.TerminatedSet;
begin
  IsRenderActive := False;
  ForceInvalidateContext := False;
  if Assigned(Event) then RTLEventSetEvent(Event);

  inherited TerminatedSet;
end;

// -----------------------------------------------------------------------------

procedure TMPVPlayerRenderThread.Execute;
begin
  MPVMaskFPU; // libmpv renders here (see MPVMaskFPU)
  // created here, used and freed here
  IsRenderActive := FOutput.Init(FHandle, mpvHandle, True, @LIBMPV_RENDER_EVENT, Owner);
  RTLEventSetEvent(ReadyEvent);
  try
    while not Terminated do
    begin
      // RTLEventWaitFor already resets the event (auto reset); resetting it
      // again after rendering lost the updates signalled meanwhile (the last
      // frame of a burst of seeks wasn't drawn)
      RTLEventWaitFor(Event);
      if Terminated or not IsRenderActive then Continue;
      try
        if ForceInvalidateContext then
        begin
          ForceInvalidateContext := False;
          mpv_render_context_update(FOutput.RenderContext^);
          FOutput.Draw;
        end
        else if (mpv_render_context_update(FOutput.RenderContext^) and MPV_RENDER_UPDATE_FRAME) <> 0 then
          FOutput.Draw;
      except
        //on E: Exception do
          //DebugLog('RenderSDL Thread EXCEPTION: ' + E.ClassName + ': ' + E.Message);
      end;
    end;
  finally
    IsRenderActive := False;
    FOutput.Done;
  end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{ TMPVPlayerRenderSDL }

// -----------------------------------------------------------------------------

constructor TMPVPlayerRenderSDL.Create(ACtrlHandle: HWND; AMPVHandle: Pmpv_handle);
begin
  FLibLoaded := Initialize_libMPV_Render(hLibMPV);
  if not FLibLoaded then Exit;

  {$IFDEF MPVSDL_MAINTHREAD}
  FWaker := TMPVWaker.Create(@DoQueuedUpdate);
  FOutput := TMPVSDLOutput.Create;
  FActive := FOutput.Init(ACtrlHandle, AMPVHandle, False, @MPVWakerCallback, FWaker.Event);
  {$ELSE}
  FThread := TMPVPlayerRenderThread.Create(ACtrlHandle, AMPVHandle, Self);
  FThread.Start;
  // Active tells the player if it worked (rfSwitchToEmbedding)
  RTLEventWaitFor(FThread.ReadyEvent, 5000);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

destructor TMPVPlayerRenderSDL.Destroy;
begin
  {$IFDEF MPVSDL_MAINTHREAD}
  FActive := False;
  // no more callbacks from mpv first, then no queued update left
  if Assigned(FOutput) then FOutput.Done;
  if Assigned(FWaker) then FWaker.Stop;
  FreeAndNil(FWaker);
  FreeAndNil(FOutput);
  {$ELSE}
  if Assigned(FThread) then
  begin
    // the thread frees mpv's render context and SDL's objects on its way out
    FThread.Terminate;
    FThread.WaitFor;
    FreeAndNil(FThread);
  end;
  {$ENDIF}
  // before, released in the thread's destructor also when it was never taken
  if FLibLoaded then UnInitialize_libMPV_Render;

  inherited Destroy;
end;

// -----------------------------------------------------------------------------

{$IFDEF MPVSDL_MAINTHREAD}
procedure TMPVPlayerRenderSDL.DoQueuedUpdate;
begin
  // GUI thread: only when mpv has a new frame
  if FActive and ((mpv_render_context_update(FOutput.RenderContext^) and MPV_RENDER_UPDATE_FRAME) <> 0) then
    FOutput.Draw;
end;

// -----------------------------------------------------------------------------
{$ENDIF}

procedure TMPVPlayerRenderSDL.Render(const ForceInvalidate: Boolean = False);
begin
  {$IFDEF MPVSDL_MAINTHREAD}
  // called in the GUI thread (mpv's updates come through DoQueuedUpdate)
  if FActive then
  begin
    if ForceInvalidate then
    begin
      mpv_render_context_update(FOutput.RenderContext^);
      FOutput.Draw;
    end
    else
      DoQueuedUpdate;
  end;
  {$ELSE}
  if Assigned(FThread) then
  begin
    // don't clear a forced render still pending with a normal update
    if ForceInvalidate then
      FThread.ForceInvalidateContext := True;
    RTLEventSetEvent(FThread.Event);
  end;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function TMPVPlayerRenderSDL.GetRenderActive: Boolean;
begin
  {$IFDEF MPVSDL_MAINTHREAD}
  Result := FActive;
  {$ELSE}
  if Assigned(FThread) then
    Result := FThread.IsRenderActive
  else
    Result := False;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

initialization
  InitCriticalSection(GSDLLibLock);

// -----------------------------------------------------------------------------

finalization
  DoneCriticalSection(GSDLLibLock);

// -----------------------------------------------------------------------------

end.
