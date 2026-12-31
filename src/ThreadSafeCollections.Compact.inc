// Shared by the Dictionary and HashSet. The caller holds the table lock.
// Both use cached hashes, a 3/4 load limit and fixed-size entry blocks.
var
  Block: PEntryBlock;
  Remaining, NewSize, I, Bucket: Integer;
  Entry, Dest: PEntry;
  NewBuckets: array of PEntry;
  Fresh, Old: TEntryAllocator;
begin
  NewSize := RoundedCollectionCapacity((Int64(FCount) * 4 + 2) div 3);

  // When even perfectly packed entries would need every block, changing
  // the bucket count alone is sufficient. No per-insert accounting needed.
  Block := FAllocator.FBlocks;
  Remaining := FCount;
  while Remaining > 0 do
  begin
    Block := Block^.Next;
    Dec(Remaining, ENTRY_BLOCK_SIZE);
  end;
  if Block = nil then
  begin
    if NewSize < Length(FBuckets) then Resize(NewSize);
    Exit;
  end;

  // Keep the old table intact until all managed copies have succeeded.
  // Do not call user hash/equality functions or reinsert through Add.
  SetLength(NewBuckets, NewSize);
  Fresh.Init;
  try
    for I := 0 to High(FBuckets) do
    begin
      Entry := FBuckets[I];
      while Entry <> nil do
      begin
        Dest := Fresh.Alloc;
        Dest^ := Entry^;
        Bucket := Dest^.Hash and (NewSize - 1);
        Dest^.Next := NewBuckets[Bucket];
        NewBuckets[Bucket] := Dest;
        Entry := Entry^.Next;
      end;
    end;
  except
    Fresh.ReleaseAll;
    raise;
  end;

  Old := FAllocator;
  FAllocator := Fresh;
  FBuckets := NewBuckets;
  Old.ReleaseAll;
end;
