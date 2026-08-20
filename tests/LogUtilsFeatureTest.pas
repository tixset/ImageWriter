program LogUtilsFeatureTest;

{$APPTYPE CONSOLE}

uses
  SysUtils, LogUtils in '..\src\managers\LogUtils.pas';

procedure TestBasicLogging;
begin
  WriteLn('=== Testing Basic Logging ===');
  TLogUtils.Initialize('test.log', True);
  
  TLogUtils.Debug('This is a debug message');
  TLogUtils.Info('This is an info message');
  TLogUtils.Warning('This is a warning message');
  TLogUtils.Error('This is an error message');
  
  WriteLn('Basic logging test completed. Check test.log');
end;

procedure TestFormattedLogging;
begin
  WriteLn('');
  WriteLn('=== Testing Formatted Logging ===');
  
  TLogUtils.LogFmt('Formatted message: %s = %d', ['Answer', 42], llInfo);
  TLogUtils.LogFmt('Multiple values: %d, %s, %.2f', [123, 'test', 3.14159], llDebug);
  
  WriteLn('Formatted logging test completed');
end;

begin
  WriteLn('ImageWriter LogUtils Feature Test');
  WriteLn('==================================');
  WriteLn('');
  
  try
    TestBasicLogging;
    TestFormattedLogging;
    
    WriteLn('');
    WriteLn('All tests completed successfully!');
    WriteLn('Press Enter to exit...');
    ReadLn;
  except
    on E: Exception do
    begin
      WriteLn('ERROR: ' + E.Message);
      ReadLn;
    end;
  end;
end.
