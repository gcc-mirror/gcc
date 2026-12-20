-- { dg-do compile }

procedure Coext1 is

  type Probe is record
    Id : Integer;
  end record;

  type Owner (Ref : not null access Probe) is null record;

  function Local return Owner is
    X : Owner (new Probe'(Id => 14));
  begin
    return X; -- { dg-error "too deep in return" }
  end;

  O : constant Owner := Local;

begin
  if O.Ref.Id /= 14 then
     raise Program_Error;
  end if;
end;
