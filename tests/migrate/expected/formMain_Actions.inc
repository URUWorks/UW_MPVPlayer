// a .inc of the form: only "MPV."
procedure TfrmMain.actPlay(Sender: TObject);
begin
  if MPV.Core.IsMediaLoaded then MPV.Core.Pause;
  MPVAutoCrop(MPV.Core.VideoCrop.IsEmpty);
  R := MPV.Core.VideoCrop;
  MPV.RendererMode := rmOpenGL;
  MPV.Core.Play(MPV.Core.FileName);
end;