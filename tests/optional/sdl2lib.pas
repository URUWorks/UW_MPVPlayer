{*
 * URUWorks MPVPlayer - tests
 *}

unit sdl2lib;
// Test stand-in for pl_SDL2's sdl2lib (CodeTyphon), with only what
// MPVPlayer.RenderSDL uses, linked to the system's libSDL2: it lets the tests
// build and run the SDL2 renderer without pl_SDL2. SDLLibInits counts the
// SDL2LIB_Initialize/Finalize calls.
{$mode objfpc}{$H+}
interface
uses ctypes;
const
  LIB = 'libSDL2-2.0.so.0';
  SDL_INIT_VIDEO = $00000020;
  SDL_HINT_NO_SIGNAL_HANDLERS = 'SDL_NO_SIGNAL_HANDLERS';
  SDL_PIXELFORMAT_RGBX8888 = $16261804;
  SDL_TEXTUREACCESS_STREAMING = 1;
type
  PSDL_Window = Pointer; PSDL_Renderer = Pointer; PSDL_Texture = Pointer; PSDL_Rect = Pointer;
procedure SDL2LIB_Initialize;
procedure SDL2LIB_Finalize;
function SDL_SetHint(const name, value: PChar): cint; cdecl; external LIB;
function SDL_InitSubSystem(flags: cuint32): cint; cdecl; external LIB;
procedure SDL_QuitSubSystem(flags: cuint32); cdecl; external LIB;
function SDL_CreateWindowFrom(data: Pointer): PSDL_Window; cdecl; external LIB;
function SDL_CreateRenderer(window: PSDL_Window; index: cint; flags: cuint32): PSDL_Renderer; cdecl; external LIB;
procedure SDL_DestroyTexture(t: PSDL_Texture); cdecl; external LIB;
procedure SDL_DestroyRenderer(r: PSDL_Renderer); cdecl; external LIB;
procedure SDL_DestroyWindow(w: PSDL_Window); cdecl; external LIB;
procedure SDL_GetWindowSize(w: PSDL_Window; ww, hh: pcint); cdecl; external LIB;
function SDL_CreateTexture(r: PSDL_Renderer; format: cuint32; access, w, h: cint): PSDL_Texture; cdecl; external LIB;
function SDL_LockTexture(t: PSDL_Texture; const rect: PSDL_Rect; pixels: PPointer; pitch: pcint): cint; cdecl; external LIB;
procedure SDL_UnlockTexture(t: PSDL_Texture); cdecl; external LIB;
function SDL_RenderCopy(r: PSDL_Renderer; t: PSDL_Texture; const src, dst: PSDL_Rect): cint; cdecl; external LIB;
procedure SDL_RenderPresent(r: PSDL_Renderer); cdecl; external LIB;
var SDLLibInits: Integer = 0;
implementation
procedure SDL2LIB_Initialize; begin Inc(SDLLibInits); end;
procedure SDL2LIB_Finalize; begin Dec(SDLLibInits); end;
end.
