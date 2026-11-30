unit SimpleLog.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes
 ,SysUtils
 ,fpcunit
 ,testregistry
 ,Zipper
 ,SimpleLog;


type
  TSimpleLogTest = class(TTestCase)
  private
    FTestDir: string;
    FLogFile: string;
    procedure AssertLogContains(const AFileName, AExpected: string);
    procedure CleanupLogFiles;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { Factory method tests }
    procedure TestConsoleFactory;
    procedure TestFileLogFactory;
    procedure TestBothFactory;
    
    { Basic logging tests }
    procedure TestConsoleLogging;
    procedure TestFileLogging;
    procedure TestBothOutputLogging;
    
    { Log level tests }
    procedure TestDebugLevel;
    procedure TestInfoLevel;
    procedure TestWarningLevel;
    procedure TestErrorLevel;
    procedure TestFatalLevel;
    
    { Configuration tests }
    procedure TestSetMinLevel;
    procedure TestSetMaxFileSize;
    procedure TestSetOutputs;
    procedure TestSetFile;
    procedure TestSetSilent;
    
    { Method chaining tests }
    procedure TestMethodChaining;
    
    { Format string tests }
    procedure TestFormatStringOverloads;
    
    { File rotation tests }
    procedure TestFileRotation;
    
    { Thread safety tests }
    procedure TestThreadSafety;
    
    { Silent mode tests }
    procedure TestSilentMode;
  
    
    { Edge cases }
    procedure TestEmptyMessage;
    procedure TestLargeMessage;
    procedure TestDirectoryCreation;
    
    { Configuration readback tests }
    procedure TestConfigurationReadback;

    { Format filtering tests }
    procedure TestFilteredFormatStringDoesNotFormat;

    { Additional behavior tests }
    procedure TestFormattedOverloadWithLevelFiltering;
    procedure TestMinFileSizeClamp;
    procedure TestLogFormatShape;
    procedure TestInvalidPathDoesNotRaise;
    procedure TestRotationReplacesBoundedBackup;
    procedure TestUseColorsCanBeDisabled;
    procedure TestColorModes;
    procedure TestRaiseErrorMode;
    procedure TestFailedRotationPreservesLogs;
    procedure TestFailedRotationRaisesWhenConfigured;
    procedure TestRedirectedConsoleColorBehavior;
    procedure TestUnicodeFileLogging;
    procedure TestLockedActiveRotationPreservesLogs;
    procedure TestArchiveAndColorScopeDefaults;
    procedure TestArchiveRotationCreatesZip;
    procedure TestArchiveRotationKeepsNewestArchives;
    procedure TestFailedArchivePreservesLog;
    procedure TestFailedArchiveRaisesWhenConfigured;
    procedure TestColorScopeLevelOnly;
    procedure TestInfoTagColor;
    procedure TestUnmovableArchivePreservesArchives;
    procedure TestLockedArchivePreservesArchives;
    procedure TestLockedActiveLogPreservesArchives;
    procedure TestInterruptedArchiveIsRecovered;
    procedure TestTimestampIgnoresLocale;
    procedure TestClosedConsoleStillWritesFile;
    procedure TestPlainRotationKeepsNewestBackups;
    procedure TestPlainLinesAreNotPadded;
    procedure TestStyledLinesAreAligned;
  end;

implementation

type
  TLogWorkerThread = class(TThread)
  private
    FLogger: TSimpleLog;
    FMessageCount: Integer;
    FThreadIndex: Integer;
  protected
    procedure Execute; override;
  public
    constructor Create(ALogger: TSimpleLog; AThreadIndex, AMessageCount: Integer);
  end;

constructor TLogWorkerThread.Create(ALogger: TSimpleLog; AThreadIndex, AMessageCount: Integer);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FLogger := ALogger;
  FThreadIndex := AThreadIndex;
  FMessageCount := AMessageCount;
  Start;
end;

procedure TLogWorkerThread.Execute;
var
  i: Integer;
begin
  for i := 1 to FMessageCount do
    FLogger.Info('Thread %d message %d', [FThreadIndex, i]);
end;

procedure DeleteDirectoryTree(const ADir: string);
var
  SearchRec: TSearchRec;
  ItemPath: string;
begin
  if not DirectoryExists(ADir) then
    Exit;

  if FindFirst(IncludeTrailingPathDelimiter(ADir) + '*', faAnyFile, SearchRec) = 0 then
  begin
    try
      repeat
        if (SearchRec.Name = '.') or (SearchRec.Name = '..') then
          Continue;

        ItemPath := IncludeTrailingPathDelimiter(ADir) + SearchRec.Name;
        if (SearchRec.Attr and faDirectory) <> 0 then
          DeleteDirectoryTree(ItemPath)
        else
          DeleteFile(ItemPath);
      until FindNext(SearchRec) <> 0;
    finally
      FindClose(SearchRec);
    end;
  end;

  RemoveDir(ADir);
end;

function CountMatchingFiles(const APattern: string): Integer;
var
  SearchRec: TSearchRec;
begin
  Result := 0;
  if FindFirst(APattern, faAnyFile, SearchRec) = 0 then
  begin
    try
      repeat
        Inc(Result);
      until FindNext(SearchRec) <> 0;
    finally
      FindClose(SearchRec);
    end;
  end;
end;

function ReadTextFile(const AFileName: string): string;
var
  FileContent: TStringList;
begin
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(AFileName);
    Result := FileContent.Text;
  finally
    FileContent.Free;
  end;
end;

procedure WriteTextFile(const AFileName, AContent: string);
var
  FileContent: TStringList;
begin
  FileContent := TStringList.Create;
  try
    FileContent.Text := AContent;
    FileContent.SaveToFile(AFileName);
  finally
    FileContent.Free;
  end;
end;

function CaptureConsoleOutput(const AFileName: string; ALogger: TSimpleLog): string;
begin
  Assign(Output, AFileName);
  Rewrite(Output);
  try
    ALogger.Warning('redirected color test');
    Flush(Output);
  finally
    Close(Output);
    Assign(Output, '');
    Rewrite(Output);
  end;
  Result := ReadTextFile(AFileName);
end;

procedure TSimpleLogTest.SetUp;
var
  TestBasePath: string;
begin
  {$IFDEF WINDOWS}
  TestBasePath := GetEnvironmentVariable('TEMP');
  if TestBasePath = '' then
    TestBasePath := GetEnvironmentVariable('TMP');
  if TestBasePath = '' then
    TestBasePath := 'C:\Temp';
  {$ELSE}
  TestBasePath := '/tmp';
  {$ENDIF}
  
  // Generate unique test directory for each test method
  FTestDir := IncludeTrailingPathDelimiter(TestBasePath) + 
              'SimpleLogTest_' + FormatDateTime('yyyymmddhhnnsszzz', Now) + '_' + IntToStr(Random(10000));
  FLogFile := FTestDir + PathDelim + 'test.log';
  
  // Clean up any existing test directory
  if DirectoryExists(FTestDir) then
    CleanupLogFiles;
  
  // Create test directory
  if not CreateDir(FTestDir) then
    raise Exception.CreateFmt('Could not create test directory: %s', [FTestDir]);
end;

procedure TSimpleLogTest.TearDown;
begin
  CleanupLogFiles;
end;

procedure TSimpleLogTest.CleanupLogFiles;
begin
  DeleteDirectoryTree(FTestDir);
end;

procedure TSimpleLogTest.AssertLogContains(const AFileName, AExpected: string);
begin
  AssertTrue(Format('Log file should contain "%s"', [AExpected]),
    Pos(AExpected, ReadTextFile(AFileName)) > 0);
end;

// Factory method tests

procedure TSimpleLogTest.TestConsoleFactory;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.Console;
  AssertTrue('Console factory should set console output', odConsole in Log.Outputs);
  AssertFalse('Console factory should not set file output', odFile in Log.Outputs);
  AssertTrue('Console factory should set debug level', Log.MinLevel = llDebug);
end;

procedure TSimpleLogTest.TestFileLogFactory;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  AssertFalse('FileLog factory should not set console output', odConsole in Log.Outputs);
  AssertTrue('FileLog factory should set file output', odFile in Log.Outputs);
  AssertTrue('FileLog factory should set log file', Log.LogFile = FLogFile);
  AssertTrue('FileLog factory should set debug level', Log.MinLevel = llDebug);
end;

procedure TSimpleLogTest.TestBothFactory;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.Both(FLogFile);
  AssertTrue('Both factory should set console output', odConsole in Log.Outputs);
  AssertTrue('Both factory should set file output', odFile in Log.Outputs);
  AssertTrue('Both factory should set log file', Log.LogFile = FLogFile);
  AssertTrue('Both factory should set debug level', Log.MinLevel = llDebug);
end;

// Basic logging tests

procedure TSimpleLogTest.TestConsoleLogging;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.Console;
  Log.Debug('Console logging test');
  Log.Info('Console logging test');
  Log.Warning('Console logging test');
  Log.Error('Console logging test');
  Log.Fatal('Console logging test');
  // Visual verification required - no assertion possible for console output
  AssertTrue('Console logging test completed', True);
end;

procedure TSimpleLogTest.TestFileLogging;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  Log.Info('File logging test');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain the test message',
      Pos('File logging test', FileContent.Text) > 0);
    AssertTrue('Log file should contain INFO level',
      Pos('[INFO]', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestBothOutputLogging;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.Both(FLogFile);
  Log.Info('Both output test');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain the test message',
      Pos('Both output test', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
  // Visual verification required for console output
  AssertTrue('Both output test completed', True);
end;

// Log level tests

procedure TSimpleLogTest.TestDebugLevel;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  Log.Debug('Debug message test');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain DEBUG level',
      Pos('[DEBUG]', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestInfoLevel;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  Log.Info('Info message test');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain INFO level',
      Pos('[INFO]', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestWarningLevel;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  Log.Warning('Warning message test');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain WARNING level',
      Pos('[WARNING]', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestErrorLevel;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  Log.Error('Error message test');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain ERROR level',
      Pos('[ERROR]', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestFatalLevel;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  Log.Fatal('Fatal message test');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain FATAL level',
      Pos('[FATAL]', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

// Configuration tests

procedure TSimpleLogTest.TestSetMinLevel;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.FileLog(FLogFile).SetMinLevel(llWarning);
  
  // These should be filtered out
  Log.Debug('Debug should be filtered');
  Log.Info('Info should be filtered');
  
  // These should be logged
  Log.Warning('Warning should be logged');
  Log.Error('Error should be logged');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertFalse('Debug message should be filtered',
      Pos('Debug should be filtered', FileContent.Text) > 0);
    AssertFalse('Info message should be filtered',
      Pos('Info should be filtered', FileContent.Text) > 0);
    AssertTrue('Warning message should be logged',
      Pos('Warning should be logged', FileContent.Text) > 0);
    AssertTrue('Error message should be logged',
      Pos('Error should be logged', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestSetMaxFileSize;
var
  Log: TSimpleLog;
  SearchRec: TSearchRec;
  RotatedFiles: Integer;
  i: Integer;
  LargeMessage: string;
begin
  Log := TSimpleLog.FileLog(FLogFile).SetMaxFileSize(1200); // 1.2KB - above minimum threshold
  
  // Create a large message (approximately 450+ bytes per message)
  LargeMessage := '';
  for i := 1 to 10 do
    LargeMessage := LargeMessage + 'This is a large message to trigger rotation. ';
  
  // Write multiple messages to ensure we exceed the 1.2KB limit
  Log.Info(LargeMessage);
  Log.Info(LargeMessage);
  Log.Info(LargeMessage);
  Log.Info(LargeMessage); // This should definitely trigger rotation
  
  // Count log files (original + rotated)
  RotatedFiles := 0;
  if FindFirst(FLogFile + '*', faAnyFile, SearchRec) = 0 then
  begin
    try
      repeat
        Inc(RotatedFiles);
      until FindNext(SearchRec) <> 0;
    finally
      FindClose(SearchRec);
    end;
  end;
  
  AssertTrue('File rotation should create a backup file', FileExists(FLogFile + '.1'));
  AssertTrue('File rotation should keep one bounded backup', RotatedFiles <= 2);
end;

procedure TSimpleLogTest.TestSetOutputs;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.Console.SetOutputs([odFile]).SetFile(FLogFile);
  Log.Info('Output test');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain the test message',
      Pos('Output test', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestSetFile;
var
  Log: TSimpleLog;
  NewLogFile: string;
  FileContent: TStringList;
begin
  NewLogFile := FTestDir + PathDelim + 'newtest.log';
  Log := TSimpleLog.FileLog(FLogFile).SetFile(NewLogFile);
  Log.Info('New file test');
  
  AssertTrue('New log file should exist', FileExists(NewLogFile));
  AssertFalse('Original log file should not exist', FileExists(FLogFile));
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(NewLogFile);
    AssertTrue('New log file should contain the test message',
      Pos('New file test', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestSetSilent;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.FileLog(FLogFile).SetSilent(True);
  Log.Info('Silent test - should not be logged');
  
  AssertFalse('Log file should not exist when silent mode is enabled',
    FileExists(FLogFile));
    
  Log := Log.SetSilent(False);
  Log.Info('Not silent test - should be logged');
  
  AssertTrue('Log file should exist when silent mode is disabled',
    FileExists(FLogFile));
end;

// Method chaining tests

procedure TSimpleLogTest.TestMethodChaining;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.Console
    .SetMinLevel(llInfo)
    .SetOutputs([odFile])
    .SetFile(FLogFile)
    .SetMaxFileSize(1024 * 1024);
    
  AssertTrue('Min level should be set to Info', Log.MinLevel = llInfo);
  AssertTrue('Output should be set to file only', Log.Outputs = [odFile]);
  AssertTrue('Log file should be set', Log.LogFile = FLogFile);
  AssertTrue('Max file size should be set', Log.MaxFileSize = 1024 * 1024);
  
  Log.Info('Method chaining test');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain the test message',
      Pos('Method chaining test', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

// Format string tests

procedure TSimpleLogTest.TestFormatStringOverloads;
var
  Log: TSimpleLog;
  FileContent: TStringList;
  TestValue1: Integer;
  TestValue2: string;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  
  TestValue1 := 42;
  TestValue2 := 'test string';
  
  // Test format string overloads for different log levels
  Log.Debug('Debug format test: %d and %s', [TestValue1, TestValue2]);
  Log.Info('Info format test: %d and %s', [TestValue1, TestValue2]);
  Log.Warning('Warning format test: %d and %s', [TestValue1, TestValue2]);
  Log.Error('Error format test: %d and %s', [TestValue1, TestValue2]);
  Log.Fatal('Fatal format test: %d and %s', [TestValue1, TestValue2]);
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain formatted debug message',
      Pos('Debug format test: 42 and test string', FileContent.Text) > 0);
    AssertTrue('Log file should contain formatted info message',
      Pos('Info format test: 42 and test string', FileContent.Text) > 0);
    AssertTrue('Log file should contain formatted warning message',
      Pos('Warning format test: 42 and test string', FileContent.Text) > 0);
    AssertTrue('Log file should contain formatted error message',
      Pos('Error format test: 42 and test string', FileContent.Text) > 0);
    AssertTrue('Log file should contain formatted fatal message',
      Pos('Fatal format test: 42 and test string', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

// File rotation tests

procedure TSimpleLogTest.TestFileRotation;
var
  Log: TSimpleLog;
  SearchRec: TSearchRec;
  RotatedFiles: Integer;
  i: Integer;
begin
  Log := TSimpleLog.FileLog(FLogFile).SetMaxFileSize(100); // Very small for testing
  
  // Write enough data to trigger rotation
  for i := 1 to 20 do
    Log.Info('This is message number %d with some extra text to fill space', [i]);
  
  // Count log files
  RotatedFiles := 0;
  if FindFirst(FLogFile + '*', faAnyFile, SearchRec) = 0 then
  begin
    try
      repeat
        Inc(RotatedFiles);
      until FindNext(SearchRec) <> 0;
    finally
      FindClose(SearchRec);
    end;
  end;
  
  AssertTrue('File rotation should create one backup file', FileExists(FLogFile + '.1'));
  AssertTrue('File rotation should keep one bounded backup', RotatedFiles <= 2);
end;

// Thread safety tests

procedure TSimpleLogTest.TestThreadSafety;
const
  THREAD_COUNT = 4;
  MESSAGES_PER_THREAD = 50;
var
  Log: TSimpleLog;
  i, j: Integer;
  Threads: array[1..THREAD_COUNT] of TLogWorkerThread;
  FileContent: TStringList;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  
  for i := 1 to THREAD_COUNT do
    Threads[i] := TLogWorkerThread.Create(Log, i, MESSAGES_PER_THREAD);

  for i := 1 to THREAD_COUNT do
  begin
    Threads[i].WaitFor;
    Threads[i].Free;
  end;
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertEquals('Log file should contain every threaded message',
      THREAD_COUNT * MESSAGES_PER_THREAD, FileContent.Count);
    for i := 1 to THREAD_COUNT do
      for j := 1 to MESSAGES_PER_THREAD do
        AssertTrue(Format('Threaded log should contain thread %d message %d', [i, j]),
          Pos(Format('Thread %d message %d', [i, j]), FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

// Silent mode tests

procedure TSimpleLogTest.TestSilentMode;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  
  // Test normal logging
  Log.Info('Normal message');
  AssertTrue('Log file should exist for normal logging', FileExists(FLogFile));
  
  // Enable silent mode
  Log := Log.SetSilent(True);
  Log.Info('Silent message - should not appear');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertFalse('Silent message should not be in log file',
      Pos('Silent message', FileContent.Text) > 0);
    AssertTrue('Normal message should still be in log file',
      Pos('Normal message', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
  
  // Disable silent mode
  Log := Log.SetSilent(False);
  Log.Info('Resumed message');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Resumed message should be in log file',
      Pos('Resumed message', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;


// Edge cases

procedure TSimpleLogTest.TestEmptyMessage;
var
  Log: TSimpleLog;
  FileContent: TStringList;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  Log.Info('');
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Empty message should be logged',
      FileContent.Count > 0);
    AssertTrue('Log should contain INFO level for empty message',
      Pos('[INFO]', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestLargeMessage;
var
  Log: TSimpleLog;
  LargeMessage: string;
  FileContent: TStringList;
  i: Integer;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  
  // Create a very large message
  LargeMessage := '';
  for i := 1 to 1000 do
    LargeMessage := LargeMessage + 'Large message content ';
  
  Log.Info(LargeMessage);
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Large message should be logged',
      Pos('Large message content', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestDirectoryCreation;
var
  Log: TSimpleLog;
  DeepPath: string;
  FileContent: TStringList;
begin
  DeepPath := FTestDir + PathDelim + 'deep' + PathDelim + 'nested' + PathDelim + 'path' + PathDelim + 'test.log';
  Log := TSimpleLog.FileLog(DeepPath);
  Log.Info('Directory creation test');
  
  AssertTrue('Deep directory structure should be created', FileExists(DeepPath));
  
  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(DeepPath);
    AssertTrue('Log file should contain the test message',
      Pos('Directory creation test', FileContent.Text) > 0);
  finally
    FileContent.Free;
  end;
end;

// Property tests

procedure TSimpleLogTest.TestConfigurationReadback;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.Console
    .SetOutputs([odFile])
    .SetFile(FLogFile)
    .SetMinLevel(llError)
    .SetMaxFileSize(2048)
    .SetSilent(True)
    .SetColorMode(ccmNever)
    .SetErrorMode(lemRaise);

  AssertTrue('Outputs property should reflect configured outputs', Log.Outputs = [odFile]);
  AssertTrue('LogFile property should reflect configured file', Log.LogFile = FLogFile);
  AssertTrue('MinLevel property should reflect configured level', Log.MinLevel = llError);
  AssertTrue('MaxFileSize property should reflect configured size', Log.MaxFileSize = 2048);
  AssertTrue('Silent property should reflect configured silent mode', Log.Silent);
  AssertTrue('ColorMode property should reflect configured color mode',
    Log.ColorMode = ccmNever);
  AssertFalse('UseColors property should reflect configured color mode', Log.UseColors);
  AssertTrue('ErrorMode property should reflect configured error mode',
    Log.ErrorMode = lemRaise);
end;

procedure TSimpleLogTest.TestFilteredFormatStringDoesNotFormat;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.FileLog(FLogFile).SetMinLevel(llFatal);
  Log.Info('Filtered value: %d', ['not an integer']);
  AssertFalse('Filtered formatted message should not create a log file', FileExists(FLogFile));

  Log := TSimpleLog.FileLog(FLogFile).SetSilent(True);
  Log.Fatal('Silent value: %d', ['not an integer']);
  AssertFalse('Silent formatted message should not create a log file', FileExists(FLogFile));
end;

procedure TSimpleLogTest.TestFormattedOverloadWithLevelFiltering;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.FileLog(FLogFile).SetMinLevel(llWarning);
  Log.Info('Filtered %s %d', ['format', 1]);
  Log.Warning('Visible %s %d', ['format', 2]);

  AssertLogContains(FLogFile, '[WARNING]');
  AssertLogContains(FLogFile, 'Visible format 2');
  AssertFalse('Filtered formatted overload should not be logged',
    Pos('Filtered format 1', ReadTextFile(FLogFile)) > 0);
end;

procedure TSimpleLogTest.TestMinFileSizeClamp;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.FileLog(FLogFile).SetMaxFileSize(1);
  AssertTrue('SetMaxFileSize should clamp very small values to 1KB',
    Log.MaxFileSize = 1024);
end;

procedure TSimpleLogTest.TestLogFormatShape;
var
  Log: TSimpleLog;
  FileContent: TStringList;
  Line: string;

  function IsDigitAt(AIndex: Integer): Boolean;
  begin
    Result := (Length(Line) >= AIndex) and (Line[AIndex] in ['0'..'9']);
  end;

begin
  Log := TSimpleLog.FileLog(FLogFile);
  Log.Info('Shape test');

  FileContent := TStringList.Create;
  try
    FileContent.LoadFromFile(FLogFile);
    AssertTrue('Log file should contain one line', FileContent.Count >= 1);
    Line := FileContent[0];

    AssertTrue('Log line should contain the expected message suffix',
      Pos('] [INFO] Shape test', Line) > 0);
    AssertTrue('Log line should start with [', (Length(Line) >= 1) and (Line[1] = '['));
    AssertTrue('Log timestamp should contain a 4 digit year',
      IsDigitAt(2) and IsDigitAt(3) and IsDigitAt(4) and IsDigitAt(5));
    AssertTrue('Log timestamp should use yyyy-mm-dd date separators',
      (Length(Line) >= 11) and (Line[6] = '-') and (Line[9] = '-'));
    AssertTrue('Log timestamp should use hh:nn:ss.zzz time separators',
      (Length(Line) >= 25) and (Line[12] = ' ') and (Line[15] = ':') and
      (Line[18] = ':') and (Line[21] = '.') and (Line[25] = ']'));
  finally
    FileContent.Free;
  end;
end;

procedure TSimpleLogTest.TestInvalidPathDoesNotRaise;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.FileLog(FTestDir);
  Log.Info('This attempts to write to a directory path');
  AssertTrue('Invalid file target should not remove the test directory',
    DirectoryExists(FTestDir));
end;

procedure TSimpleLogTest.TestRotationReplacesBoundedBackup;
var
  Log: TSimpleLog;
  FirstBackup: TStringList;
  SecondBackup: TStringList;
  LargeMessage1: string;
  LargeMessage2: string;
  FirstBackupText: string;
  i: Integer;
begin
  Log := TSimpleLog.FileLog(FLogFile).SetMaxFileSize(1024);

  LargeMessage1 := '';
  LargeMessage2 := '';
  for i := 1 to 80 do
  begin
    LargeMessage1 := LargeMessage1 + 'first rotation payload ';
    LargeMessage2 := LargeMessage2 + 'second rotation payload ';
  end;

  Log.Info(LargeMessage1);
  Log.Info('create first backup');

  AssertTrue('First rotation should create bounded backup', FileExists(FLogFile + '.1'));
  FirstBackup := TStringList.Create;
  try
    FirstBackup.LoadFromFile(FLogFile + '.1');
    FirstBackupText := FirstBackup.Text;
  finally
    FirstBackup.Free;
  end;

  Log.Info(LargeMessage2);
  Log.Info('create second backup');

  AssertTrue('Second rotation should keep bounded backup', FileExists(FLogFile + '.1'));
  AssertTrue('Rotation should keep only current file and one backup',
    CountMatchingFiles(FLogFile + '*') <= 2);

  SecondBackup := TStringList.Create;
  try
    SecondBackup.LoadFromFile(FLogFile + '.1');
    AssertFalse('Second rotation should replace the previous backup',
      SecondBackup.Text = FirstBackupText);
  finally
    SecondBackup.Free;
  end;
end;

procedure TSimpleLogTest.TestUseColorsCanBeDisabled;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.Console.SetUseColors(False);
  AssertFalse('UseColors should be disabled', Log.UseColors);
  Log.Info('Color disabled console smoke test');

  Log := Log.SetUseColors(True);
  AssertTrue('UseColors should be enabled', Log.UseColors);
  AssertTrue('SetUseColors(True) should select always-on colors',
    Log.ColorMode = ccmAlways);
end;

procedure TSimpleLogTest.TestColorModes;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.Console;
  AssertTrue('Console logger should default to automatic colors',
    Log.ColorMode = ccmAuto);
  AssertTrue('Automatic colors should be considered enabled', Log.UseColors);

  Log := Log.SetColorMode(ccmNever);
  AssertTrue('Color mode should be set to never', Log.ColorMode = ccmNever);
  AssertFalse('UseColors should be false only for never mode', Log.UseColors);

  Log := Log.SetColorMode(ccmAlways);
  AssertTrue('Color mode should be set to always', Log.ColorMode = ccmAlways);
  AssertTrue('UseColors should be true for always mode', Log.UseColors);
end;

procedure TSimpleLogTest.TestRaiseErrorMode;
var
  Log: TSimpleLog;
  ErrorRaised: Boolean;
begin
  Log := TSimpleLog.FileLog(FTestDir);
  AssertTrue('Loggers should silently ignore I/O errors by default',
    Log.ErrorMode = lemSilent);

  Log := Log.SetErrorMode(lemRaise);
  ErrorRaised := False;
  try
    Log.Info('This attempts to write to a directory path');
  except
    on E: ESimpleLogError do
      ErrorRaised := True;
  end;

  AssertTrue('Raise error mode should report file I/O failures', ErrorRaised);
  AssertTrue('Invalid file target should remain intact', DirectoryExists(FTestDir));
end;

procedure TSimpleLogTest.TestFailedRotationPreservesLogs;
var
  Log: TSimpleLog;
  ActiveContent: string;
  BackupContent: string;
  TemporaryBackupPath: string;
begin
  ActiveContent := StringOfChar('A', 1500);
  BackupContent := 'previous backup';
  WriteTextFile(FLogFile, ActiveContent);
  WriteTextFile(FLogFile + '.1', BackupContent);

  TemporaryBackupPath := FLogFile + '.expired.tmp';
  AssertTrue('Rotation failure fixture directory should be created',
    CreateDir(TemporaryBackupPath));

  Log := TSimpleLog.FileLog(FLogFile).SetMaxFileSize(1024);
  Log.Info('message after failed rotation');

  AssertLogContains(FLogFile, ActiveContent);
  AssertLogContains(FLogFile, 'message after failed rotation');
  AssertTrue('Failed rotation should preserve the previous backup',
    Pos(BackupContent, ReadTextFile(FLogFile + '.1')) > 0);
end;

procedure TSimpleLogTest.TestFailedRotationRaisesWhenConfigured;
var
  Log: TSimpleLog;
  ActiveContent: string;
  BackupContent: string;
  TemporaryBackupPath: string;
  ErrorRaised: Boolean;
begin
  ActiveContent := StringOfChar('B', 1500);
  BackupContent := 'previous backup for raise mode';
  WriteTextFile(FLogFile, ActiveContent);
  WriteTextFile(FLogFile + '.1', BackupContent);

  TemporaryBackupPath := FLogFile + '.expired.tmp';
  AssertTrue('Rotation failure fixture directory should be created',
    CreateDir(TemporaryBackupPath));

  Log := TSimpleLog.FileLog(FLogFile)
    .SetMaxFileSize(1024)
    .SetErrorMode(lemRaise);
  ErrorRaised := False;
  try
    Log.Info('message rejected by failed rotation');
  except
    on E: ESimpleLogError do
      ErrorRaised := True;
  end;

  AssertTrue('Raise mode should report a rotation failure', ErrorRaised);
  AssertTrue('Failed rotation should preserve the active log exactly',
    ReadTextFile(FLogFile) = ActiveContent + LineEnding);
  AssertTrue('Failed rotation should preserve the backup exactly',
    ReadTextFile(FLogFile + '.1') = BackupContent + LineEnding);
end;

procedure TSimpleLogTest.TestRedirectedConsoleColorBehavior;
var
  Log: TSimpleLog;
  CapturedOutput: string;
  CaptureFile: string;
begin
  CaptureFile := FTestDir + PathDelim + 'console.log';

  Log := TSimpleLog.Console.SetColorMode(ccmAuto);
  CapturedOutput := CaptureConsoleOutput(CaptureFile, Log);
  AssertTrue('Redirected automatic console output should contain the message',
    Pos('redirected color test', CapturedOutput) > 0);
  AssertFalse('Redirected automatic console output should not contain ANSI escapes',
    Pos(#27, CapturedOutput) > 0);

  Log := Log.SetColorMode(ccmNever);
  CapturedOutput := CaptureConsoleOutput(CaptureFile, Log);
  AssertFalse('Never-color console output should not contain ANSI escapes',
    Pos(#27, CapturedOutput) > 0);

  {$IFDEF UNIX}
  Log := Log.SetColorMode(ccmAlways);
  CapturedOutput := CaptureConsoleOutput(CaptureFile, Log);
  AssertTrue('Always-color Unix output should contain ANSI escapes',
    Pos(#27, CapturedOutput) > 0);
  {$ENDIF}
end;

procedure TSimpleLogTest.TestUnicodeFileLogging;
const
  UNICODE_MESSAGE = 'Unicode: café — Ελληνικά — 日本語';
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  Log.Info(UNICODE_MESSAGE);
  AssertLogContains(FLogFile, UNICODE_MESSAGE);
end;

procedure TSimpleLogTest.TestLockedActiveRotationPreservesLogs;
{$IFDEF WINDOWS}
var
  Log: TSimpleLog;
  LockedActiveFile: TFileStream;
  ActiveContent: string;
  BackupContent: string;
{$ENDIF}
begin
  {$IFDEF WINDOWS}
  ActiveContent := StringOfChar('C', 1500);
  BackupContent := 'backup before locked rotation';
  WriteTextFile(FLogFile, ActiveContent);
  WriteTextFile(FLogFile + '.1', BackupContent);

  LockedActiveFile := TFileStream.Create(FLogFile,
    fmOpenRead or fmShareDenyWrite);
  try
    Log := TSimpleLog.FileLog(FLogFile).SetMaxFileSize(1024);
    Log.Info('write while active log is locked');
  finally
    LockedActiveFile.Free;
  end;

  AssertTrue('A failed active-file rename should preserve the active log',
    ReadTextFile(FLogFile) = ActiveContent + LineEnding);
  AssertTrue('A failed active-file rename should restore the previous backup',
    ReadTextFile(FLogFile + '.1') = BackupContent + LineEnding);
  AssertFalse('A failed active-file rename should not strand a temporary backup',
    FileExists(FLogFile + '.expired.tmp'));
  {$ELSE}
  AssertTrue('Locked active-file rename behavior is Windows-specific', True);
  {$ENDIF}
end;

procedure FillAndRotate(ALogger: TSimpleLog; const AMarker: string);
begin
  // Push the active log past 1KB, then trigger rotation on the next write.
  ALogger.Info(AMarker + ' ' + StringOfChar('x', 1100));
  ALogger.Info('after ' + AMarker);
end;

function ReadArchivedLog(const AZipFileName, AOutputDir, AEntryName: string): string;
var
  UnZipper: TUnZipper;
begin
  ForceDirectories(AOutputDir);
  UnZipper := TUnZipper.Create;
  try
    UnZipper.FileName := AZipFileName;
    UnZipper.OutputPath := AOutputDir;
    UnZipper.UnZipAllFiles;
  finally
    UnZipper.Free;
  end;
  Result := ReadTextFile(IncludeTrailingPathDelimiter(AOutputDir) + AEntryName);
  DeleteDirectoryTree(AOutputDir);
end;

procedure TSimpleLogTest.TestArchiveAndColorScopeDefaults;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.FileLog(FLogFile);
  AssertFalse('Archiving should be off by default', Log.ArchiveLogFiles);
  AssertEquals('Default plain backup count', 1, Log.MaxRotateFiles);
  AssertTrue('Default color scope should be level only', Log.ColorScope = ccsLevel);

  Log := Log.SetArchiveLogFiles(True);
  AssertEquals('Default archive count', DEFAULT_MAX_ROTATE_FILES, Log.MaxRotateFiles);

  Log := Log.SetMaxRotateFiles(3).SetColorScope(ccsLine);
  AssertTrue('Archiving should be enabled', Log.ArchiveLogFiles);
  AssertEquals('Archive count should be configurable', 3, Log.MaxRotateFiles);
  AssertTrue('Color scope should be configurable', Log.ColorScope = ccsLine);

  AssertEquals('Archive count should clamp to 1', 1, Log.SetMaxRotateFiles(0).MaxRotateFiles);
  AssertEquals('Archive count should clamp to the maximum', MAX_ROTATE_FILES,
    Log.SetMaxRotateFiles(MAX_ROTATE_FILES + 1).MaxRotateFiles);
end;

procedure TSimpleLogTest.TestArchiveRotationCreatesZip;
var
  Log: TSimpleLog;
  ArchivedText: string;
begin
  Log := TSimpleLog.FileLog(FLogFile)
    .SetMaxFileSize(1024)
    .SetArchiveLogFiles(True);
  FillAndRotate(Log, 'first-archive');

  AssertTrue('Rotation should create the first archive', FileExists(FLogFile + '.1.zip'));
  AssertFalse('Archiving should not leave a plain backup', FileExists(FLogFile + '.1'));
  AssertFalse('Archiving should not leave a temporary archive', FileExists(FLogFile + '.zip.tmp'));
  AssertLogContains(FLogFile, 'after first-archive');
  AssertFalse('The active log should start fresh after archiving',
    Pos('first-archive ', ReadTextFile(FLogFile)) > 0);

  ArchivedText := ReadArchivedLog(FLogFile + '.1.zip',
    FTestDir + PathDelim + 'unzipped', ExtractFileName(FLogFile));
  AssertTrue('The archive should hold the rotated log', Pos('first-archive ', ArchivedText) > 0);
end;

procedure TSimpleLogTest.TestArchiveRotationKeepsNewestArchives;
var
  Log: TSimpleLog;
  UnzipDir: string;
begin
  Log := TSimpleLog.FileLog(FLogFile)
    .SetMaxFileSize(1024)
    .SetArchiveLogFiles(True)
    .SetMaxRotateFiles(2);
  FillAndRotate(Log, 'batch-1');
  FillAndRotate(Log, 'batch-2');
  FillAndRotate(Log, 'batch-3');
  FillAndRotate(Log, 'batch-4');

  UnzipDir := FTestDir + PathDelim + 'unzipped';
  AssertTrue('Newest archive should be number 1',
    Pos('batch-4 ', ReadArchivedLog(FLogFile + '.1.zip', UnzipDir, ExtractFileName(FLogFile))) > 0);
  AssertTrue('Older archive should be number 2',
    Pos('batch-3 ', ReadArchivedLog(FLogFile + '.2.zip', UnzipDir, ExtractFileName(FLogFile))) > 0);
  AssertFalse('Archives beyond the limit should be dropped', FileExists(FLogFile + '.3.zip'));
end;

procedure TSimpleLogTest.TestFailedArchivePreservesLog;
var
  Log: TSimpleLog;
  ActiveContent: string;
begin
  ActiveContent := StringOfChar('D', 1500);
  WriteTextFile(FLogFile, ActiveContent);
  // A directory at the temporary archive path makes archiving fail.
  AssertTrue('Archive failure fixture directory should be created',
    CreateDir(FLogFile + '.zip.tmp'));

  Log := TSimpleLog.FileLog(FLogFile)
    .SetMaxFileSize(1024)
    .SetArchiveLogFiles(True);
  Log.Info('message after failed archive');

  AssertLogContains(FLogFile, ActiveContent);
  AssertLogContains(FLogFile, 'message after failed archive');
  AssertFalse('A failed archive should not create an archive', FileExists(FLogFile + '.1.zip'));
end;

procedure TSimpleLogTest.TestFailedArchiveRaisesWhenConfigured;
var
  Log: TSimpleLog;
  ActiveContent: string;
  ErrorRaised: Boolean;
begin
  ActiveContent := StringOfChar('E', 1500);
  WriteTextFile(FLogFile, ActiveContent);
  AssertTrue('Archive failure fixture directory should be created',
    CreateDir(FLogFile + '.zip.tmp'));

  Log := TSimpleLog.FileLog(FLogFile)
    .SetMaxFileSize(1024)
    .SetArchiveLogFiles(True)
    .SetErrorMode(lemRaise);
  ErrorRaised := False;
  try
    Log.Info('message rejected by failed archive');
  except
    on E: ESimpleLogError do
      ErrorRaised := True;
  end;

  AssertTrue('Raise mode should report an archive failure', ErrorRaised);
  AssertTrue('A failed archive should preserve the active log exactly',
    ReadTextFile(FLogFile) = ActiveContent + LineEnding);
end;

procedure TSimpleLogTest.TestColorScopeLevelOnly;
var
  Log: TSimpleLog;
  CapturedOutput: string;
  CaptureFile: string;
begin
  CaptureFile := FTestDir + PathDelim + 'console.log';

  Log := TSimpleLog.Console.SetColorMode(ccmAlways);
  CapturedOutput := CaptureConsoleOutput(CaptureFile, Log);
  AssertTrue('Level-only output should contain the level and message',
    Pos('[WARNING] redirected color test', StringReplace(CapturedOutput, #27'[0m', '',
      [rfReplaceAll])) > 0);
  {$IFDEF UNIX}
  AssertEquals('Level-only output should not color the timestamp', '[', Copy(CapturedOutput, 1, 1));
  AssertTrue('Level-only output should color the level tag',
    Pos(#27'[33m[WARNING]'#27'[0m redirected color test', CapturedOutput) > 0);

  Log := Log.SetColorScope(ccsLine);
  CapturedOutput := CaptureConsoleOutput(CaptureFile, Log);
  AssertEquals('Line output should start with a color escape', #27, Copy(CapturedOutput, 1, 1));
  AssertTrue('Line output should reset after the message',
    Pos('redirected color test'#27'[0m', CapturedOutput) > 0);
  {$ENDIF}
end;

procedure TSimpleLogTest.TestInfoTagColor;
var
  Log: TSimpleLog;
  CapturedOutput: string;
  CaptureFile: string;

  function CaptureInfo: string;
  begin
    Assign(Output, CaptureFile);
    Rewrite(Output);
    try
      Log.Info('info color test');
      Flush(Output);
    finally
      Close(Output);
      Assign(Output, '');
      Rewrite(Output);
    end;
    Result := ReadTextFile(CaptureFile);
  end;

begin
  CaptureFile := FTestDir + PathDelim + 'console.log';

  Log := TSimpleLog.Console.SetColorMode(ccmAlways);
  CapturedOutput := CaptureInfo;
  AssertTrue('Info output should contain the message', Pos('info color test', CapturedOutput) > 0);
  {$IFDEF UNIX}
  AssertTrue('Level-only output should color the INFO tag blue',
    Pos(#27'[34m[INFO]'#27'[0m    info color test', CapturedOutput) > 0);

  Log := Log.SetColorScope(ccsLine);
  CapturedOutput := CaptureInfo;
  AssertFalse('Whole-line INFO output should keep the default color',
    Pos(#27'[34m', CapturedOutput) > 0);
  {$ENDIF}
end;

procedure WriteArchiveFixtures(const ALogFile: string);
begin
  WriteTextFile(ALogFile, StringOfChar('F', 1500));
  WriteTextFile(ALogFile + '.1.zip', 'archive one');
  WriteTextFile(ALogFile + '.2.zip', 'archive two');
  WriteTextFile(ALogFile + '.3.zip', 'archive three');
end;

procedure TSimpleLogTest.TestUnmovableArchivePreservesArchives;
var
  Log: TSimpleLog;
begin
  WriteArchiveFixtures(FLogFile);
  // A directory in the newest slot blocks the new archive on every platform.
  AssertTrue('Fixture archive should be removed', DeleteFile(FLogFile + '.1.zip'));
  AssertTrue('Fixture directory should be created', CreateDir(FLogFile + '.1.zip'));

  Log := TSimpleLog.FileLog(FLogFile)
    .SetMaxFileSize(1024)
    .SetArchiveLogFiles(True)
    .SetMaxRotateFiles(3);
  Log.Info('first blocked write');
  Log.Info('second blocked write');

  AssertTrue('Archive two should be kept',
    ReadTextFile(FLogFile + '.2.zip') = 'archive two' + LineEnding);
  AssertTrue('Archive three should be kept',
    ReadTextFile(FLogFile + '.3.zip') = 'archive three' + LineEnding);
  AssertLogContains(FLogFile, StringOfChar('F', 1500));
  AssertLogContains(FLogFile, 'first blocked write');
  AssertLogContains(FLogFile, 'second blocked write');
end;

procedure TSimpleLogTest.TestLockedArchivePreservesArchives;
{$IFDEF WINDOWS}
var
  Log: TSimpleLog;
  LockedArchive: TFileStream;
{$ENDIF}
begin
  {$IFDEF WINDOWS}
  WriteArchiveFixtures(FLogFile);
  Log := TSimpleLog.FileLog(FLogFile)
    .SetMaxFileSize(1024)
    .SetArchiveLogFiles(True)
    .SetMaxRotateFiles(3);

  LockedArchive := TFileStream.Create(FLogFile + '.1.zip', fmOpenRead or fmShareDenyWrite);
  try
    Log.Info('first write while locked');
    Log.Info('second write while locked');
  finally
    LockedArchive.Free;
  end;

  AssertTrue('Archive one should be kept',
    ReadTextFile(FLogFile + '.1.zip') = 'archive one' + LineEnding);
  AssertTrue('Archive two should be kept',
    ReadTextFile(FLogFile + '.2.zip') = 'archive two' + LineEnding);
  AssertTrue('Archive three should be kept',
    ReadTextFile(FLogFile + '.3.zip') = 'archive three' + LineEnding);
  AssertLogContains(FLogFile, 'first write while locked');
  AssertLogContains(FLogFile, 'second write while locked');

  Log.Info('write after unlock');
  AssertTrue('Archiving should resume and shift archive one',
    ReadTextFile(FLogFile + '.2.zip') = 'archive one' + LineEnding);
  AssertTrue('Archiving should resume and shift archive two',
    ReadTextFile(FLogFile + '.3.zip') = 'archive two' + LineEnding);
  AssertFalse('Archiving should drop the oldest archive', FileExists(FLogFile + '.4.zip'));
  AssertFalse('Archiving should not strand the expired archive',
    FileExists(FLogFile + '.expired.tmp'));
  {$ELSE}
  AssertTrue('Locked-archive behavior is Windows-specific', True);
  {$ENDIF}
end;

procedure TSimpleLogTest.TestLockedActiveLogPreservesArchives;
{$IFDEF WINDOWS}
var
  Log: TSimpleLog;
  LockedLog: TFileStream;
{$ENDIF}
begin
  {$IFDEF WINDOWS}
  WriteArchiveFixtures(FLogFile);
  Log := TSimpleLog.FileLog(FLogFile)
    .SetMaxFileSize(1024)
    .SetArchiveLogFiles(True)
    .SetMaxRotateFiles(3);

  LockedLog := TFileStream.Create(FLogFile, fmOpenRead or fmShareDenyNone);
  try
    Log.Info('first write while open');
    Log.Info('second write while open');
  finally
    LockedLog.Free;
  end;

  AssertTrue('Archive one should be kept',
    ReadTextFile(FLogFile + '.1.zip') = 'archive one' + LineEnding);
  AssertTrue('Archive three should be kept',
    ReadTextFile(FLogFile + '.3.zip') = 'archive three' + LineEnding);
  AssertLogContains(FLogFile, 'first write while open');
  AssertLogContains(FLogFile, 'second write while open');
  {$ELSE}
  AssertTrue('Locked active-log behavior is Windows-specific', True);
  {$ENDIF}
end;

procedure TSimpleLogTest.TestInterruptedArchiveIsRecovered;
var
  Log: TSimpleLog;
begin
  // Simulates a crash after the active log was staged but before it was zipped.
  WriteTextFile(FLogFile + '.archive.tmp', 'entry from before the crash');
  Log := TSimpleLog.FileLog(FLogFile)
    .SetMaxFileSize(1024)
    .SetArchiveLogFiles(True);
  FillAndRotate(Log, 'after-crash');

  AssertTrue('The interrupted log should be archived, not overwritten',
    Pos('entry from before the crash', ReadArchivedLog(FLogFile + '.1.zip',
      FTestDir + PathDelim + 'unzipped', ExtractFileName(FLogFile))) > 0);
  AssertFalse('The staged log should be removed', FileExists(FLogFile + '.archive.tmp'));
  AssertLogContains(FLogFile, 'after after-crash');
end;

procedure TSimpleLogTest.TestTimestampIgnoresLocale;
var
  Log: TSimpleLog;
  OriginalSeparator: Char;
  Line: string;
begin
  OriginalSeparator := DefaultFormatSettings.TimeSeparator;
  DefaultFormatSettings.TimeSeparator := '.';
  try
    Log := TSimpleLog.FileLog(FLogFile);
    Log.Info('locale test');
  finally
    DefaultFormatSettings.TimeSeparator := OriginalSeparator;
  end;

  // [yyyy-mm-dd hh:nn:ss.zzz]
  Line := ReadTextFile(FLogFile);
  AssertEquals('Hour separator', ':', Line[15]);
  AssertEquals('Minute separator', ':', Line[18]);
  AssertEquals('Millisecond separator', '.', Line[21]);
end;

procedure TSimpleLogTest.TestClosedConsoleStillWritesFile;
var
  Log: TSimpleLog;
begin
  // Windows GUI applications start with Output closed.
  Log := TSimpleLog.Both(FLogFile).SetErrorMode(lemRaise);
  Close(Output);
  try
    Log.Info('written without a console');
    Log := Log.SetColorMode(ccmAlways);
    Log.Info('also without a console');
  finally
    Assign(Output, '');
    Rewrite(Output);
  end;

  AssertLogContains(FLogFile, 'written without a console');
  AssertLogContains(FLogFile, 'also without a console');
end;

procedure TSimpleLogTest.TestPlainRotationKeepsNewestBackups;
var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.FileLog(FLogFile)
    .SetMaxFileSize(1024)
    .SetMaxRotateFiles(2);
  FillAndRotate(Log, 'batch-1');
  FillAndRotate(Log, 'batch-2');
  FillAndRotate(Log, 'batch-3');

  AssertTrue('Newest backup should be number 1',
    Pos('batch-3 ', ReadTextFile(FLogFile + '.1')) > 0);
  AssertTrue('Older backup should be number 2',
    Pos('batch-2 ', ReadTextFile(FLogFile + '.2')) > 0);
  AssertFalse('Backups beyond the limit should be dropped', FileExists(FLogFile + '.3'));
  AssertEquals('Only the log and two backups should remain', 3,
    CountMatchingFiles(FLogFile + '*'));
end;

procedure TSimpleLogTest.TestPlainLinesAreNotPadded;
var
  Log: TSimpleLog;
  CaptureFile: string;
begin
  CaptureFile := FTestDir + PathDelim + 'console.log';
  Log := TSimpleLog.Both(FLogFile).SetColorMode(ccmNever);

  Assign(Output, CaptureFile);
  Rewrite(Output);
  try
    Log.Info('same everywhere');
  finally
    Close(Output);
    Assign(Output, '');
    Rewrite(Output);
  end;

  AssertEquals('Plain console lines should match the log file',
    ReadTextFile(FLogFile), ReadTextFile(CaptureFile));
  AssertLogContains(FLogFile, '[INFO] same everywhere');
end;

procedure TSimpleLogTest.TestStyledLinesAreAligned;
var
  Log: TSimpleLog;
  CaptureFile: string;
  Lines: TStringList;
  Line: string;
  i: Integer;
begin
  CaptureFile := FTestDir + PathDelim + 'console.log';
  Log := TSimpleLog.Console.SetColorMode(ccmAlways).SetColorScope(ccsLine);

  Assign(Output, CaptureFile);
  Rewrite(Output);
  try
    Log.Debug('message');
    Log.Info('message');
    Log.Warning('message');
    Log.Error('message');
    Log.Fatal('message');
  finally
    Close(Output);
    Assign(Output, '');
    Rewrite(Output);
  end;

  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(CaptureFile);
    AssertEquals('Every level should write one line', 5, Lines.Count);
    for i := 0 to Lines.Count - 1 do
    begin
      Line := Copy(Lines[i], Pos('[2', Lines[i]), MaxInt); // skip any color escape
      AssertEquals('Message column on line ' + IntToStr(i), 37, Pos('message', Line));
    end;
  finally
    Lines.Free;
  end;
end;

initialization
  RegisterTest(TSimpleLogTest);
end.

