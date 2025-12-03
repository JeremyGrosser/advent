pragma Ada_2022;
pragma Style_Checks ("M120");
pragma Extensions_Allowed (On);
with Advent.Input;
with Advent.Output;
with Advent;

procedure Day3_1
   (Input  : in out Advent.Input.Buffer;
    Output : Advent.Output.Buffer)
is
   subtype Bank_Index is Natural;
   type Bank_Array is array (Bank_Index range <>) of Character;

   function To_Natural (Ch : Character) return Natural
   is (Character'Pos (Ch) - Character'Pos ('0'));

   function Calculate_Joltage
      (Bank : Bank_Array)
      return Natural
   is
      Max, N : Natural := 0;
   begin
      for I in Bank'Range loop
         for J in I + 1 .. Bank'Last loop
            N := Natural'Value (Bank (I) & Bank (J));
            if N > Max then
               Max := N;
            end if;
         end loop;
      end loop;
      Output.Log (Bank'Image);
      Output.Log (Max);
      return Max;
   end Calculate_Joltage;

   Sum   : Natural := 0;
   Bank  : Bank_Array (1 .. Bank_Index (Input.Line_Length));
   I     : Bank_Index := 1;
begin
   while not Input.End_Of_Input loop
      case Input.Peek is
         when '0' .. '9' =>
            Input.Get (Bank (I));
            I := I + 1;
         when ASCII.LF =>
            Sum := Sum + Calculate_Joltage (Bank);
            I := 1;
            Input.Seek (1);
         when others =>
            raise Program_Error with "Invalid character in input: " & Input.Peek;
      end case;
   end loop;
   Sum := Sum + Calculate_Joltage (Bank);
   Output.Put (Sum);
end Day3_1;
