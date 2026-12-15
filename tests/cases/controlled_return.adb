with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;

procedure Controlled_Return is
   package P is
      type Buf is tagged private;
      function Make return Buf;
      function "&" (Left : Buf; Right : Buf) return Buf;
      function Length (Item : Buf) return Natural;
   private
      type String_Access is access all String;
      type Buf is new Ada.Finalization.Controlled with record
         Text : String_Access := new String'("");
      end record;
      procedure Finalize (Item : in out Buf);
   end P;

   package body P is
      function Make return Buf is
         Result : Buf := (Ada.Finalization.Controlled with
                          Text => new String (1 .. 5));
      begin
         Result.Text.all := "hello";
         return Result;
      end Make;

      function "&" (Left : Buf; Right : Buf) return Buf is
         Result : Buf := (Ada.Finalization.Controlled with
                          Text => new String (1 .. Left.Text.all'Length +
                                              Right.Text.all'Length));
      begin
         Result.Text.all (1 .. Left.Text.all'Length) := Left.Text.all;
         Result.Text.all (Left.Text.all'Length + 1 .. Result.Text.all'Length)
           := Right.Text.all;
         return Result;
      end "&";

      function Length (Item : Buf) return Natural is
      begin
         return Item.Text.all'Length;
      end Length;

      procedure Finalize (Item : in out Buf) is
      begin
         Item.Text := null;
      end Finalize;
   end P;

   use P;

   A : Buf := Make;
   B : Buf := Make;
   C : Buf := A & B;
begin
   Put_Line (Integer'Image (Length (A)));
   Put_Line (Integer'Image (Length (C)));
end Controlled_Return;
