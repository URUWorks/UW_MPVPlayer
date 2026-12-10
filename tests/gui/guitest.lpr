{*
 * URUWorks MPVPlayer - tests
 *
 * TMPVPlayer (LCL): the form streaming of its Core subcomponent, the
 * bitmap helper, the MPVPlayer.Extended helpers, and one and two players
 * at once with each renderer.
 *
 *   guitest [media folder] [sections: form,bitmap,ext,gl1,emb1,gl,emb]
 *
 * gl1/emb1: one player; gl/emb: two at once.
 * The players run with ao=null and the embedded ones with gpu-sw=yes:
 * without an audio server mpv falls back to ao=sdl, and on Xvfb (only
 * llvmpipe, which mpv rejects for vo=gpu) to vo=x11/sdl; two SDL players
 * starting at once in one process crash inside libSDL2.
 *
 * The contents of this file are used with permission, subject to
 * the Mozilla Public License Version 2.0 (the "License").
 *}

program guitest;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, Classes, SysUtils, Graphics, Controls, MPVPlayer,
  MPVPlayer.Core, MPVPlayer.Extended, MPVTests;

type

  { TTestForm }

  TTestForm = class(TForm)
  published
    Player: TMPVPlayer;
    procedure PlayerPlay(Sender: TObject);
  end;

procedure TTestForm.PlayerPlay(Sender: TObject);
begin
end;

// the core's options and events are saved in the form as Core.Xxx and read back
procedure TestForm;
var
  F, G: TTestForm;
  ms: TMemoryStream;
  ts: TStringStream;
begin
  Section('Form streaming (Core subcomponent)');
  F := TTestForm.CreateNew(NIL);
  G := NIL;
  ms := TMemoryStream.Create;
  ts := TStringStream.Create('');
  try
    F.Name := 'TestForm';
    F.Player := TMPVPlayer.Create(F);
    F.Player.Name := 'Player';
    F.Player.Parent := F;
    F.Player.Core.OnPlay := @F.PlayerPlay;
    F.Player.Core.AutoStartPlayback := True;
    F.Player.Core.StartOptions.Add('volume=50');
    ms.WriteComponent(F);
    ms.Position := 0;
    ObjectBinaryToText(ms, ts);
    Check(Pos('Core.OnPlay = PlayerPlay', ts.DataString) > 0, 'event saved as Core.OnPlay');
    Check(Pos('Core.StartOptions.Strings', ts.DataString) > 0, 'StartOptions saved');
    Check(Pos('keep-open', ts.DataString) = 0, 'default options not saved');

    ms.Position := 0;
    G := TTestForm.CreateNew(NIL);
    ms.ReadComponent(G);
    Check(Assigned(G.Player) and Assigned(G.Player.Core.OnPlay), 'event read back');
    Check(Assigned(G.Player) and (G.Player.Core.StartOptions.CommaText = 'volume=50') and G.Player.Core.AutoStartPlayback,
      'options read back');
  finally
    ts.Free;
    ms.Free;
    G.Free;
    F.Free;
  end;
end;

// GetScreenshotToBitmap is a helper of TMPVCore in the unit MPVPlayer
procedure TestBitmap;
var
  C: TMPVCore;
  Bmp: TBitmap;
begin
  Section('GetScreenshotToBitmap (helper)');
  H.Reset;
  C := TMPVCore.Create(NIL);
  try
    C.OnFileLoaded := @H.FileLoaded;
    C.Play(Media('t.mkv'));
    WaitFor(@H.Loaded, 1, 5000);
    Pump(500);
    Bmp := C.GetScreenshotToBitmap(smVideo);
    try
      Check(Assigned(Bmp) and (Bmp.Width = 320) and (Bmp.Height = 240), 'bitmap 320x240');
    finally
      Bmp.Free;
    end;
  finally
    C.Free;
  end;
end;

// MPVPlayer.Extended on a core alone (it uses Graphics for TColor)
procedure TestExtended;
var
  C: TMPVCore;
  v: TMPVVideoInfo;
  a: TMPVAudioInfo;
  l: TStringList;
  vf: String;
begin
  Section('MPVPlayer.Extended');
  C := TMPVCore.Create(NIL);
  try
    C.AddOption('ao=null');
    C.AddOption('vo=null');
    H.Reset;
    C.OnFileLoaded := @H.FileLoaded;
    C.Play(Media('t.mkv'));
    Check(WaitFor(@H.Loaded, 1, 8000), 'loaded');
    Pump(800);
    v := MPVGetVideoInfo(C);
    Check((v.Width = 320) and (v.Height = 240) and (Round(v.FPS) = 24) and (v.Codec <> ''),
      Format('video info %dx%d %.2f fps %s', [v.Width, v.Height, v.FPS, v.Codec]));
    a := MPVGetAudioInfo(C);
    Check((a.SampleRate > 0) and (a.Channels > 0), Format('audio info %d Hz, %d ch, %s', [a.SampleRate, a.Channels, a.Codec]));
    MPVSetBrightness(C, 150);
    Check(C.mpv_get_property_int64('brightness') = 100, 'brightness clamped to 100');
    MPVSetSubDelay(C, 1500);
    Check(Abs(C.mpv_get_property_double('sub-delay') - 1.5) < 0.001, 'sub-delay in ms');
    MPVSetSubOutlineColor(C, TColorToMPVColor(clRed));
    Check(TColorToMPVColor(clRed) = '#FF0000', 'TColorToMPVColor(clRed) = ' + TColorToMPVColor(clRed));
    MPVSetDeinterlaceAlg(C, 'yadif');
    MPVSetDeinterlaceAlg(C, 'bwdif');
    vf := C.mpv_get_property_string_('vf');
    Check((Pos('bwdif', vf) > 0) and (Pos('yadif', vf) = 0), 'deinterlace filter replaced: ' + vf);
    MPVSetDeinterlaceAlg(C, '');
    Check(Pos('bwdif', C.mpv_get_property_string_('vf')) = 0, 'deinterlace filter removed');
    MPVSetAudioNormalize(C, True);
    Check(Pos('loudnorm', C.mpv_get_property_string_('af')) > 0, 'loudnorm on');
    MPVSetAudioNormalize(C, False);
    Check(Pos('loudnorm', C.mpv_get_property_string_('af')) = 0, 'loudnorm off');
    l := MPVGetAudioDeviceList(C);
    try
      Check(l.Count > 0, Format('audio devices: %d (%s)', [l.Count, l.Names[0]]));
    finally
      l.Free;
    end;
    Check(GetCacheForSource('https://x/y.mp4') = CACHE_TYPE_INTERNET, 'GetCacheForSource');
  finally
    C.Free;
  end;
end;

// see the top: no SDL fallbacks in the tests
procedure TestOptions(const P: TMPVPlayer);
begin
  P.Core.AddOption('ao=null');
  if P.RendererMode = rmEmbedding then
    P.Core.AddOption('gpu-sw=yes');
end;

procedure TestPlayers(const AMode: TMPVPlayerRenderMode; const AName: String);
var
  F: TForm;
  P1, P2: TMPVPlayer;
begin
  Section('Two TMPVPlayer, ' + AName);
  F := TForm.Create(NIL);
  F.SetBounds(0, 0, 800, 600);
  P1 := TMPVPlayer.Create(F);
  P1.Parent := F;
  P1.SetBounds(0, 0, 400, 300);
  P1.RendererMode := AMode;
  P2 := TMPVPlayer.Create(F);
  P2.Parent := F;
  P2.SetBounds(400, 0, 400, 300);
  P2.RendererMode := AMode;
  TestOptions(P1);
  TestOptions(P2);
  F.Show;
  Pump(300);
  H.Reset;
  P1.Core.OnFileLoaded := @H.FileLoaded;
  P2.Core.OnFileLoaded := @H.FileLoaded;
  P1.Core.Play(Media('t.mkv'));
  P2.Core.Play(Media('t.mkv'));
  Check(WaitFor(@H.Loaded, 2, 8000), 'both players loaded');
  Pump(1000);
  Check(P1.Core.GetMediaPosInMs > 300, Format('P1 playing (%d ms)', [P1.Core.GetMediaPosInMs]));
  // close one: the other keeps rendering (render functions are reference counted)
  P1.Core.Close;
  Pump(1000);
  Check(not P1.Core.Initialized, 'P1 closed');
  Check(P2.Core.GetMediaPosInMs > 1500, Format('P2 still playing (%d ms)', [P2.Core.GetMediaPosInMs]));
  P2.Core.Pause;
  Pump(200);
  P2.Core.Resume;
  Pump(500);
  H.Reset;
  P1.Core.Play(Media('t.mkv'));
  Check(WaitFor(@H.Loaded, 1, 8000), 'P1 plays again');
  Pump(500);
  P2.Core.Close(False); // quit: the render context is freed before mpv
  Pump(1500);
  Check(not P2.Core.Initialized, 'P2 Close(False) -> uninitialized');
  // destroy the form with P1 playing
  F.Free;
  Check(True, 'form freed with a player playing');
end;

// one player: plays, seeks, pauses and is freed with the form
procedure TestOnePlayer(const AMode: TMPVPlayerRenderMode; const AName: String);
var
  F: TForm;
  P: TMPVPlayer;
begin
  Section('One TMPVPlayer, ' + AName);
  F := TForm.Create(NIL);
  F.SetBounds(0, 0, 640, 480);
  P := TMPVPlayer.Create(F);
  P.Parent := F;
  P.Align := alClient;
  P.RendererMode := AMode;
  TestOptions(P);
  F.Show;
  Pump(300);
  H.Reset;
  P.Core.OnFileLoaded := @H.FileLoaded;
  P.Core.Play(Media('t.mkv'));
  Check(WaitFor(@H.Loaded, 1, 8000), 'loaded');
  Pump(1000);
  Check(P.Core.GetMediaPosInMs > 300, Format('playing (%d ms)', [P.Core.GetMediaPosInMs]));
  P.SetVideoAspectRatio(ar16_9);
  Check(Abs(P.Core.mpv_get_property_double('video-aspect-override') - 16/9) < 0.01, 'aspect 16:9');
  P.SetVideoAspectRatio(arDefault);
  Check(P.Core.Error = 0, 'aspect back to default with "' + P.AspectOverrideValue + '"');
  P.Core.Pause;
  P.Core.SetMediaPosInMs(10000);
  Pump(300);
  Check(P.Core.GetMediaPosInMs = 10000, Format('paused seek (%d ms)', [P.Core.GetMediaPosInMs]));
  P.Core.Resume;
  Pump(500);
  F.Free;
  Check(True, 'form freed with the player playing');
end;

begin
  Application.Initialize;
  ProcessMessages := @Application.ProcessMessages;
  if Selected('form') then TestForm;
  if Selected('bitmap') then TestBitmap;
  if Selected('ext') then TestExtended;
  if Selected('gl1') then TestOnePlayer(rmOpenGL, 'OpenGL');
  if Selected('emb1') then TestOnePlayer(rmEmbedding, 'embedding');
  if Selected('gl') then TestPlayers(rmOpenGL, 'OpenGL');
  if Selected('emb') then TestPlayers(rmEmbedding, 'embedding');
  Finish;
end.
