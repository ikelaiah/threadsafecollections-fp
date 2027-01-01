program TestRunner;

{$mode objfpc}{$H+}{$J-}

uses
  {$IFDEF UNIX} cthreads, {$ENDIF}
  Classes
  , DOM, XMLWrite, XMLTestReport
  , consoletestrunner, testutils, testregistry, DateUtils, SysUtils
  , ThreadSafeListTests
  , ThreadSafeListStudentTests
  , ThreadSafeDictionaryTests
  , ThreadSafeCollections.DictionaryLockTests
  , ThreadSafeHashSetTests
  , AtomicWorkflowTests
  , StripedHashSetTests
  , StripedDictionaryTests
  , ThresholdTests
  , BatchTests
  , CompactionTests
  , CapacityTests
  , DictionaryBatchTests
  , SortedListTests
  , ThreadSafeDequeTests
  , ThreadSafeCollections.ConcurrencyTests
  , ThreadSafeCollections.DeadlockTests
  , ThreadSafeCollections.StressTests
  , ThreadSafeCollections.ApiConsistencyTests
  , ThreadSafeCollections.GenericsMixedTests;

type

  { TMyTestRunner }

  TMyTestRunner = class(TTestRunner)
  protected
    procedure ShowTestList; override;
    procedure WriteCustomHelp; override;
  end;

procedure TMyTestRunner.ShowTestList;
var
  Doc: TXMLDocument;
  Root: TDOMElement;
  Stream: TStringStream;
begin
  if FormatParam <> fXML then
  begin
    inherited ShowTestList;
    Exit;
  end;

  // FPCUnit 3.2.2 GetSuiteAsXML leaves the document allocated. Keep
  // FPCUnit's suite traversal and own the document and stream here.
  Doc := TXMLDocument.Create;
  try
    Root := Doc.CreateElement('TestSuites');
    Doc.AppendChild(Root);
    TestSuiteAsXML(Root, Doc, GetTestRegistry);
    Stream := TStringStream.Create('');
    try
      WriteXMLFile(Doc, Stream);
      Write(Stream.DataString);
    finally
      Stream.Free;
    end;
  finally
    Doc.Free;
  end;
end;

procedure TMyTestRunner.WriteCustomHelp;
begin
  writeln('Usage: ');
  writeln('-l or --list to show all available tests');
  writeln('-a or --all to run all tests');
  writeln('--suite=SuiteName to run one registered suite');
end;


var
  Application: TMyTestRunner;

begin
  try
    WriteLn('Starting test runner...');
    WriteLn('Time: ' + FormatDateTime('hh:nn:ss.zzz', Now));

    Application := TMyTestRunner.Create(nil);
    Application.Initialize;

    WriteLn('Running tests...');
    Application.Run;

    WriteLn('Tests completed.');
    WriteLn('Time: ' + FormatDateTime('hh:nn:ss.zzz', Now));

  finally
    Application.Free;
  end;
end.
