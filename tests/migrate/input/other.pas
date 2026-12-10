unit other;
interface
uses formMain;
implementation
procedure X;
begin
  if frmMain.MPV.IsVideoCropped then
    frmMain.MPV.SetMediaPosInMs(frmMain.MPV.GetMediaLenInMs);
  with frmMain.MPV do
    Close;
end;
end.
