--  Ada_Modbus.Energy.SunSpec - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

package body Ada_Modbus.Energy.SunSpec
  with SPARK_Mode => On
is

   ---------------------
   -- To_Scale_Factor --
   ---------------------

   function To_Scale_Factor (Value : Register_Value) return Scale_Factor is
   begin
      return Scaling.To_SF (Value);
   end To_Scale_Factor;

   ------------------
   -- To_Signed_16 --
   ------------------

   function To_Signed_16 (Value : Register_Value) return Integer is
   begin
      return Scaling.To_Signed (Value);
   end To_Signed_16;

   --------------------
   -- Is_Implemented --
   --------------------

   function Is_Implemented (Value : Register_Value) return Boolean is
   begin
      return Scaling.Valid_U16 (Value);
   end Is_Implemented;

   --------------------------
   -- Is_Implemented_Int16 --
   --------------------------

   function Is_Implemented_Int16 (Value : Register_Value) return Boolean is
   begin
      return Scaling.Valid_S16 (Value);
   end Is_Implemented_Int16;

   -----------------
   -- Apply_Scale --
   -----------------

   function Apply_Scale (Value : Register_Value; SF : Scale_Factor) return Float
   is
   begin
      return Scaling.Apply (Value, SF);
   end Apply_Scale;

   ------------------------
   -- Apply_Scale_Signed --
   ------------------------

   function Apply_Scale_Signed
     (Value : Register_Value; SF : Scale_Factor) return Float
   is
   begin
      return Scaling.Apply_Signed (Value, SF);
   end Apply_Scale_Signed;

   -------------------
   -- Decode_String --
   -------------------

   procedure Decode_String
     (Registers : Register_Array;
      Result    : out SunSpec_String;
      Length    : out Natural)
   is
      Idx : Natural := 0;
   begin
      Result := (others => ' ');
      Length := 0;

      for R of Registers loop
         --  High byte first (big-endian); stop at first NUL terminator
         declare
            Hi : constant Character := Character'Val (Natural (R / 256) mod 256);
            Lo : constant Character := Character'Val (Natural (R) mod 256);
         begin
            exit when Hi = ASCII.NUL;
            if Idx < 32 then
               Idx := Idx + 1;
               Result (Idx) := Hi;
               Length := Idx;
            end if;

            exit when Lo = ASCII.NUL;
            if Idx < 32 then
               Idx := Idx + 1;
               Result (Idx) := Lo;
               Length := Idx;
            end if;
         end;
      end loop;
   end Decode_String;

   ---------------------------------
   -- Encode_Check_SunSpec_Request --
   ---------------------------------

   procedure Encode_Check_SunSpec_Request
     (Base_Address : Register_Address;
      Buffer       : out Protocol.PDU_Buffer;
      Length       : out Natural)
   is
   begin
      Protocol.Encode_Read_Registers_Request
        (FC            => FC_Read_Holding_Registers,
         Start_Address => Base_Address,
         Quantity      => 2,
         Buffer        => Buffer,
         Length        => Length);
   end Encode_Check_SunSpec_Request;

   ----------------------------------
   -- Decode_Check_SunSpec_Response --
   ----------------------------------

   procedure Decode_Check_SunSpec_Response
     (Buffer   : Protocol.PDU_Buffer;
      Length   : Natural;
      Is_Valid : out Boolean;
      Result   : out Status)
   is
      Values    : Register_Array (0 .. 1);
      Reg_Count : Natural;
   begin
      Is_Valid := False;

      Protocol.Decode_Read_Registers_Response
        (Buffer   => Buffer,
         Length   => Length,
         Values   => Values,
         Count    => Reg_Count,
         Response => Result);

      if Result = Success then
         if Reg_Count = 2 then
            Is_Valid := Values (0) = SunS_ID_High and then
                        Values (1) = SunS_ID_Low;
         else
            Result := Invalid_Response;
         end if;
      end if;
   end Decode_Check_SunSpec_Response;

   -------------------------------------
   -- Encode_Read_Model_Header_Request --
   -------------------------------------

   procedure Encode_Read_Model_Header_Request
     (Base_Address : Register_Address;
      Offset       : Register_Address;
      Buffer       : out Protocol.PDU_Buffer;
      Length       : out Natural)
   is
   begin
      Protocol.Encode_Read_Registers_Request
        (FC            => FC_Read_Holding_Registers,
         Start_Address => Base_Address + Offset,
         Quantity      => 2,
         Buffer        => Buffer,
         Length        => Length);
   end Encode_Read_Model_Header_Request;

   ---------------------------------
   -- Decode_Model_Header_Response --
   ---------------------------------

   procedure Decode_Model_Header_Response
     (Buffer : Protocol.PDU_Buffer;
      Length : Natural;
      Header : out Model_Header;
      Result : out Status)
   is
      Values    : Register_Array (0 .. 1);
      Reg_Count : Natural;
   begin
      Header := (ID => 0, Length => 0);

      Protocol.Decode_Read_Registers_Response
        (Buffer   => Buffer,
         Length   => Length,
         Values   => Values,
         Count    => Reg_Count,
         Response => Result);

      if Result = Success then
         if Reg_Count = 2 then
            Header.ID     := Model_ID (Values (0));
            Header.Length := Model_Length (Values (1));
         else
            Result := Invalid_Response;
         end if;
      end if;
   end Decode_Model_Header_Response;

   ---------------------
   -- Model Discovery --
   ---------------------

   -------------------------
   -- Init_Model_Iterator --
   -------------------------

   procedure Init_Model_Iterator
     (Iterator     : out Model_Iterator;
      Base_Address : Register_Address := Default_Base_Address;
      Max_Offset   : Register_Address := 1000)
   is
   begin
      Iterator := (Base_Address   => Base_Address,
                   Current_Offset => 2,  --  Skip SunS identifier
                   Max_Offset     => Max_Offset,
                   Is_Valid       => True);
   end Init_Model_Iterator;

   ----------------------------
   -- Advance_Model_Iterator --
   ----------------------------

   procedure Advance_Model_Iterator
     (Iterator : in out Model_Iterator;
      Length   : Model_Length)
   is
      New_Offset : constant Natural :=
        Natural (Iterator.Current_Offset) + 2 + Natural (Length);
   begin
      --  Move past header (2) + model data without 16-bit wraparound
      if New_Offset >= Natural (Iterator.Max_Offset)
        or else Natural (Iterator.Base_Address) + New_Offset > 65534
      then
         Iterator.Is_Valid := False;
      else
         Iterator.Current_Offset := Register_Address (New_Offset);
      end if;
   end Advance_Model_Iterator;

   ------------------
   -- Is_End_Model --
   ------------------

   function Is_End_Model (Header : Model_Header) return Boolean is
   begin
      return Header.ID = Model_ID (End_Model_ID);
   end Is_End_Model;

   ------------------------
   -- Get_Header_Address --
   ------------------------

   function Get_Header_Address (Iterator : Model_Iterator) return Register_Address is
   begin
      return Iterator.Base_Address + Iterator.Current_Offset;
   end Get_Header_Address;

   ----------------------
   -- Get_Data_Address --
   ----------------------

   function Get_Data_Address
     (Base_Address : Register_Address;
      Model_Offset : Register_Address) return Register_Address
   is
   begin
      return Base_Address + Model_Offset + 2;
   end Get_Data_Address;

   -----------------------
   -- Is_Inverter_Model --
   -----------------------

   function Is_Inverter_Model (ID : Model_ID) return Boolean is
   begin
      return ID in 101 .. 103;
   end Is_Inverter_Model;

   --------------------
   -- Is_Meter_Model --
   --------------------

   function Is_Meter_Model (ID : Model_ID) return Boolean is
   begin
      return ID in 201 .. 204;
   end Is_Meter_Model;

end Ada_Modbus.Energy.SunSpec;
