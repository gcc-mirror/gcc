-- { dg-do compile }
-- { dg-options "-gnat2022" }

procedure Aggr37 is
  
  Values   : constant array (Positive range <>) of Integer :=
    [for I in 4 .. 10 => I];  
  Reversed : constant array (Positive range <>) of Integer :=
    [for I in reverse 4 .. 10 => I]; -- { dg-error "not allowed for a choice list" }

begin
  null;
end;
