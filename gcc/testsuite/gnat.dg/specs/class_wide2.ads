-- { dg-do compile }

package Class_Wide2 is

   type Root is interface;
   function Ready (X : Root) return Boolean is abstract;
   procedure Act (X : Root) is abstract
     -- with Pre'Class => X.Ready;  --  COMPILES
     with Pre'Class => Ready (X);   --  DOES NOT COMPILE

   type Base is new Root with null record;
   overriding function Ready (X : Base) return Boolean is (True);
   overriding procedure Act (X : Base) is null;

   type Middle is new Base with null record;
   overriding procedure Act (X : Middle) is null;

   type Leaf is new Middle with null record;
   overriding procedure Act (X : Leaf) is null;

end Class_Wide2;
