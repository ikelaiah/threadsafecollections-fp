program LockTokenDemo;

{$mode objfpc}{$H+}

uses
  ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.List;

type
  TJobs = specialize TThreadSafeList<string>;

procedure ScheduleOnce(Jobs: TJobs; const Name: string);
var
  Token: ILockToken;
begin
  Token := Jobs.Lock;
  try
    if not Jobs.Contains(Name) then
      Jobs.Add(Name);
  finally
    Token.Release;
  end;
end;

var
  Pending: TJobs;
  Job: string;
begin
  Pending := TJobs.Create(@StringComparer);
  try
    ScheduleOnce(Pending, 'build');
    ScheduleOnce(Pending, 'test');
    ScheduleOnce(Pending, 'build');
    for Job in Pending.ToArray do
      WriteLn(Job);
  finally
    Pending.Free;
  end;
end.
