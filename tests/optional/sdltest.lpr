{*
 * URUWorks MPVPlayer - tests
 *
 * The optional renderers, built from the sources with their define
 * (-dBGLCONTROLS, -dSDL2) instead of the package:
 *   sdltest: rmSDL2, two players, one closed and played again (tests/optional/sdl2lib.pas
 *   stands in for pl_SDL2).
 *
 * The contents of this file are used with permission, subject to
 * the Mozilla Public License Version 2.0 (the "License").
 *}

program sdltest;
{$mode objfpc}{$H+}
uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, Classes, SysUtils, Controls, sdl2lib, MPVPlayer, MPVPlayer.Core, MPVTests;
var
  F: TForm; P, P2: TMPVPlayer;
begin
  Application.Initialize;
  ProcessMessages := @Application.ProcessMessages;
  Section('rmSDL2');
  F := TForm.Create(NIL);
  F.SetBounds(0, 0, 800, 600);
  P := TMPVPlayer.Create(F);
  P.Parent := F;
  P.SetBounds(0, 0, 400, 300);
  P.RendererMode := rmSDL2;
  P.Core.AddOption('ao=null');
  P2 := TMPVPlayer.Create(F);
  P2.Parent := F;
  P2.SetBounds(400, 0, 400, 300);
  P2.RendererMode := rmSDL2;
  P2.Core.AddOption('ao=null');
  F.Show;
  Pump(300);
  H.Reset;
  P.Core.OnFileLoaded := @H.FileLoaded;
  P2.Core.OnFileLoaded := @H.FileLoaded;
  P.Core.Play(Media('t.mkv'));
  Check(P.RendererMode = rmSDL2, 'still rmSDL2 (the SDL renderer started)');
  P2.Core.Play(Media('t.mkv'));
  Check(P2.RendererMode = rmSDL2, 'second player rmSDL2');
  Check(WaitFor(@H.Loaded, 2, 8000), 'both loaded');
  Pump(1500);
  // in real time: a renderer that blocks the GUI thread makes Pump last longer
  Check((P.Core.GetMediaPosInMs > 500) and (P.Core.GetMediaPosInMs < 4000), Format('playing in real time: %d ms', [P.Core.GetMediaPosInMs]));
  Check(SDLLibInits = 1, Format('SDL library loaded once for both: %d', [SDLLibInits]));
  P.Core.Close;
  Pump(800);
  Check(P2.Core.GetMediaPosInMs > 1500, Format('P2 still playing after P1 closed: %d ms', [P2.Core.GetMediaPosInMs]));
  P.Core.Play(Media('t.mkv'));
  Pump(1500);
  Check(P.Core.GetMediaPosInMs > 500, 'P1 again');
  F.Free;
  Check(SDLLibInits = 0, Format('SDL library released: %d', [SDLLibInits]));
  Finish;
end.
