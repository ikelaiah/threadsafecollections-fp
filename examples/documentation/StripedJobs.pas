program StripedJobs;

{$mode objfpc}{$H+}

uses
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.HashSet;

var
  Jobs: TStripedHashSetString;
  Shared: specialize IThreadSafeHashSet<string>;
  Token: ILockToken;
  Job: string;
  Visited: Integer;
begin
  Jobs := TStripedHashSetString.Create;
  Shared := Jobs;
  Shared.AddRange(['build', 'test', 'build']);
  Token := Shared.Lock;
  try
    Shared.Add('publish');
    WriteLn('queued: ', Shared.Count);
  finally
    Token.Release;
  end;

  Visited := 0;
  for Job in Jobs do
    if Shared.Remove(Job) then Inc(Visited);
  WriteLn('claimed: ', Visited);
  WriteLn('remaining: ', Shared.Count);
end.
