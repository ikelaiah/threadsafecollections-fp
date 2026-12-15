program SimpleTodoList;

{$mode objfpc}{$H+}

uses
  Classes, SysUtils, ThreadSafeCollections.List;

var
  TodoList: specialize TThreadSafeList<string>;
  Command, Task: string;
  I, TaskNumber: Integer;
begin
  TodoList := specialize TThreadSafeList<string>.Create(@StringComparer);
  try
    WriteLn('Simple Todo List (enter ''quit'' to exit)');
    WriteLn('Commands: add <task>, list, sort, remove <number>');

    while True do
    begin
      Write('> ');
      Flush(Output);
      if EOF(Input) then
        Break;
      ReadLn(Command);
      Command := Trim(Command);
      if Command = 'quit' then
        Break;

      if Copy(Command, 1, 4) = 'add ' then
      begin
        Task := Copy(Command, 5, Length(Command));
        TodoList.Add(Task);
        WriteLn('Task added!');
      end
      else if Command = 'list' then
      begin
        if TodoList.Count = 0 then
          WriteLn('No tasks.')
        else
          for I := 0 to TodoList.Count - 1 do
            WriteLn(Format('%d. %s', [I + 1, TodoList[I]]));
      end
      else if Command = 'sort' then
      begin
        TodoList.Sort;
        WriteLn('Tasks sorted alphabetically!');
      end
      else if Copy(Command, 1, 7) = 'remove ' then
      begin
        if TryStrToInt(Trim(Copy(Command, 8, Length(Command))), TaskNumber) and
           (TaskNumber >= 1) and (TaskNumber <= TodoList.Count) then
          WriteLn('Removed ', TodoList.ExtractAt(TaskNumber - 1))
        else
          WriteLn('Use a task number shown by list.');
      end
      else
        WriteLn('Use add <task>, list, sort, remove <number>, or quit.');
    end;
  finally
    TodoList.Free;
  end;
end.
