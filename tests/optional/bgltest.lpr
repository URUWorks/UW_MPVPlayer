{*
 * URUWorks MPVPlayer - tests
 *
 * The optional renderers, built from the sources with their define
 * (-dBGLCONTROLS, -dSDL2) instead of the package:
 *   bgltest: TMPVPlayer.OnDraw (BGLControls), set while playing, Sender, removed.
 *
 * The contents of this file are used with permission, subject to
 * the Mozilla Public License Version 2.0 (the "License").
 *}

program bgltest;
{$mode objfpc}{$H+}
uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, Classes, SysUtils, Controls, BGRAOpenGL, BGRABitmapTypes, MPVPlayer, MPVPlayer.Core, MPVTests;
type
  TD = class
    Count: Integer;
    LastSender: TObject;
    procedure Draw(Sender: TObject; ABGLCanvas: TBGLCustomCanvas);
  end;
procedure TD.Draw(Sender: TObject; ABGLCanvas: TBGLCustomCanvas);
begin
  InterlockedIncrement(Count);
  LastSender := Sender;
  ABGLCanvas.FillRect(10, 10, 60, 40, BGRA(255, 0, 0));
end;
var
  F: TForm; P: TMPVPlayer; D: TD; n: Integer;
begin
  Application.Initialize;
  ProcessMessages := @Application.ProcessMessages;
  Section('BGLCONTROLS OnDraw');
  D := TD.Create;
  F := TForm.Create(NIL);
  F.SetBounds(0, 0, 640, 480);
  P := TMPVPlayer.Create(F);
  P.Parent := F;
  P.Align := alClient;
  P.RendererMode := rmOpenGL;
  P.Core.AddOption('ao=null');
  F.Show;
  Pump(300);
  H.Reset;
  P.Core.OnFileLoaded := @H.FileLoaded;
  P.Core.Play(Media('t.mkv'));
  Check(WaitFor(@H.Loaded, 1, 8000), 'loaded');
  Pump(500);
  P.OnDraw := @D.Draw; // set while playing
  Pump(1500);
  n := D.Count;
  Check(n > 10, Format('OnDraw set while playing is called: %d', [n]));
  Check(D.LastSender = P, 'Sender is the player');
  P.OnDraw := NIL;
  Pump(300);
  n := D.Count;
  Pump(1000);
  Check(D.Count = n, 'OnDraw := NIL stops it');
  F.Free;
  D.Free;
  Finish;
end.
