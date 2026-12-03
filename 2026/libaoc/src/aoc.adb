with Ada.Command_Line;
with Ada.Directories;
with Ada.Text_IO;
with Ada.Text_IO.Text_Streams;
with GNAT.OS_Lib;

package body AOC is
   type Any_String is access String;
   Text : Any_String := null;
   Cursor : Natural := 0;
   Length : Natural := 0;

   procedure Open
      (Filename : String)
   is
      File : Ada.Text_IO.File_Type;
   begin
      Length := Natural (Ada.Directories.Size (Filename));
      Text := new String (1 .. Length);
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Filename);
      String'Read (Ada.Text_IO.Text_Streams.Stream (File), Text.all);
      Ada.Text_IO.Close (File);
      Cursor := Text'First;
   end Open;

   function End_Of_Input
      return Boolean
   is (Cursor > Text'Last);

   function Peek
      return Character
   is
   begin
      if not End_Of_Input then
         return Text (Cursor);
      else
         return ASCII.NUL;
      end if;
   end Peek;

   procedure Advance is
   begin
      Cursor := Cursor + 1;
   end Advance;

   function Next
      return Character
   is
      Ch : Character;
   begin
      Ch := Peek;
      Cursor := Cursor + 1;
      return Ch;
   end Next;

   procedure Seek
      (Count : Integer;
       From  : Seek_From := Current)
   is
   begin
      if From = First then
         Cursor := Text'First;
      elsif From = Last then
         Cursor := Text'Last;
      end if;
      Cursor := Cursor + Count;
   end Seek;

   function Get_Integer
      return Integer
   is
      Negate : Integer := 1;
      X : Integer := 0;
      N : Integer;
   begin
      if Peek = '-' then
         Advance;
         Negate := -1;
      end if;

      while Peek in '0' .. '9' loop
         N := Character'Pos (Next) - Character'Pos ('0');
         X := X * 10 + N;
      end loop;

      return Negate * X;
   end Get_Integer;

   function Line_Length
      return Natural
   is
      Start : constant Natural := Cursor;
      Length : Natural := 0;
   begin
      while Next /= ASCII.LF loop
         Length := Length + 1;
      end loop;
      Cursor := Start;
      return Length;
   end Line_Length;

   function To_String
      (X : Integer)
      return String
   is
      S : String (1 .. 32) := (others => ASCII.NUL);
      I : Natural := S'Last;
      N : Integer := abs X;
   begin
      if X = 0 then
         S (I) := '0';
         return S (I .. I);
      end if;

      while I in S'First + 1 .. S'Last and then N > 0 loop
         S (I) := Character'Val (Character'Pos ('0') + N mod 10);
         N := N / 10;
         I := I - 1;
      end loop;

      if X < 0 then
         S (I) := '-';
         I := I - 1;
      end if;

      return S (I + 1 .. S'Last);
   end To_String;

   procedure Put_Integer
      (I : Integer)
   is
   begin
      Ada.Text_IO.Put_Line (To_String (I));
   end Put_Integer;

   procedure Log
      (Message : String)
   is
      use Ada.Text_IO;
      ESC : constant Character := Character'Val (16#1B#);
   begin
      Put (ESC & "[1m"); --  Bold
      Put (ESC & "[32m"); --  Green
      Put (Message);
      Put (ESC & "[0m");
      New_Line;
   end Log;

   procedure Show_Help is
      use Ada.Text_IO;
   begin
      Put ("Usage: ");
      Put (Ada.Command_Line.Command_Name);
      Put (" [filename]");
      New_Line;
      GNAT.OS_Lib.OS_Exit (1);
   end Show_Help;
begin
   if Ada.Command_Line.Argument_Count >= 1 then
      Open (Ada.Command_Line.Argument (1));
   else
      Show_Help;
   end if;
end AOC;
