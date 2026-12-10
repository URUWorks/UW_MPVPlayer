unit formMain;
interface
uses
  Classes, Forms, MPVPlayer;
type
  TfrmMain = class(TForm)
    MPV: TMPVPlayer;
  end;
var
  frmMain: TfrmMain;
implementation
{$I formMain_Actions.inc}
end.
