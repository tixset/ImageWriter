object ImageWriterService: TImageWriterService
  OldCreateOrder = False
  DisplayName = 'ImageWriter Pro Service'
  Interactive = True
  OnStart = OnServiceStart
  OnStop = OnServiceStop
  OnShutdown = OnServiceShutdown
  Left = 234
  Top = 188
  Height = 150
  Width = 215
end