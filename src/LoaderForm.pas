{******************************************************************************}
{                                                                              }
{  ImageWriter - Loader Overlay Form                                           }
{                                                                              }
{  Copyright (c) 2024-2025 Anton Zelenov <tixset@gmail.com>                   }
{  GitHub: https://github.com/tixset/ImageWriter                              }
{                                                                              }
{  Description:                                                                }
{    Non-modal overlay shown while the background device-scan thread runs.    }
{    Created entirely in code; no DFM resource required.                      }
{                                                                              }
{******************************************************************************}

unit LoaderForm;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms,
  ExtCtrls, StdCtrls;

type
  TLoaderForm = class(TForm)
  private
    FSubLabel: TLabel;
    FAnimTimer: TTimer;
    FDots: Integer;
    procedure AnimTimerTick(Sender: TObject);
  public
    { Creates the form without a DFM resource. }
    constructor Create(AOwner: TComponent); override;
    { Centre over AParent, start animation, make visible. }
    procedure ShowOver(AParent: TForm);
    { Stop animation and hide. }
    procedure HideLoader;
  end;

implementation

constructor TLoaderForm.Create(AOwner: TComponent);
var
  Pnl: TPanel;
  TitleLbl: TLabel;
begin
  inherited CreateNew(AOwner);   // no DFM lookup

  Caption      := '';
  BorderStyle  := bsNone;
  Color        := clWhite;
  Width        := 380;
  Height       := 90;
  Position     := poDesigned;    // we position it manually in ShowOver
  FormStyle    := fsStayOnTop;
  Visible      := False;

  { Panel with raised bevel acts as the card border }
  Pnl             := TPanel.Create(Self);
  Pnl.Parent      := Self;
  Pnl.Align       := alClient;
  Pnl.BevelOuter  := bvRaised;
  Pnl.BevelInner  := bvLowered;
  Pnl.BevelWidth  := 2;
  Pnl.Color       := $00F0F4FF;  // light blue-white

  { Title label }
  TitleLbl            := TLabel.Create(Self);
  TitleLbl.Parent     := Pnl;
  TitleLbl.Caption    := 'Detecting devices';
  TitleLbl.Font.Size  := 11;
  TitleLbl.Font.Style := [fsBold];
  TitleLbl.Alignment  := taCenter;
  TitleLbl.AutoSize   := False;
  TitleLbl.Width      := 360;
  TitleLbl.Top        := 14;
  TitleLbl.Left       := 10;

  { Animated status label }
  FSubLabel            := TLabel.Create(Self);
  FSubLabel.Parent     := Pnl;
  FSubLabel.Caption    := 'Scanning disks...';
  FSubLabel.Font.Size  := 9;
  FSubLabel.Font.Color := clGray;
  FSubLabel.Alignment  := taCenter;
  FSubLabel.AutoSize   := False;
  FSubLabel.Width      := 360;
  FSubLabel.Top        := 52;
  FSubLabel.Left       := 10;

  { Animation timer – 500 ms dot cycle }
  FAnimTimer          := TTimer.Create(Self);
  FAnimTimer.Interval := 500;
  FAnimTimer.OnTimer  := AnimTimerTick;
  FAnimTimer.Enabled  := False;

  FDots := 3;
end;

procedure TLoaderForm.ShowOver(AParent: TForm);
begin
  if Assigned(AParent) then
  begin
    Left := AParent.Left + (AParent.Width  - Width)  div 2;
    Top  := AParent.Top  + (AParent.Height - Height) div 2;
  end;
  FDots := 3;
  FAnimTimer.Enabled := True;
  Show;
  BringToFront;
  Application.ProcessMessages;  // ensure the form paints before the thread starts
end;

procedure TLoaderForm.HideLoader;
begin
  FAnimTimer.Enabled := False;
  Hide;
end;

procedure TLoaderForm.AnimTimerTick(Sender: TObject);
begin
  FDots := (FDots + 1) mod 4;
  case FDots of
    0: FSubLabel.Caption := 'Scanning disks';
    1: FSubLabel.Caption := 'Scanning disks.';
    2: FSubLabel.Caption := 'Scanning disks..';
    3: FSubLabel.Caption := 'Scanning disks...';
  end;
end;

end.
