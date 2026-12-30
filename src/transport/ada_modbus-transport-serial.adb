--  Ada_Modbus.Transport.Serial - Serial port transport implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada.Real_Time;
with Ada.Streams;
with Ada_Modbus.Transport.Serial.Platform;

package body Ada_Modbus.Transport.Serial is

   use type Ada.Streams.Stream_Element_Offset;

   --  Convert our Baud_Rate to GNAT's Data_Rate
   function To_Data_Rate (Rate : Baud_Rate) return GSC.Data_Rate is
   begin
      case Rate is
         when B1200   => return GSC.B1200;
         when B2400   => return GSC.B2400;
         when B4800   => return GSC.B4800;
         when B9600   => return GSC.B9600;
         when B19200  => return GSC.B19200;
         when B38400  => return GSC.B38400;
         when B57600  => return GSC.B57600;
         when B115200 => return GSC.B115200;
      end case;
   end To_Data_Rate;

   --  Convert our Parity_Mode to GNAT's Parity_Check
   function To_Parity (P : Parity_Mode) return GSC.Parity_Check is
   begin
      case P is
         when None => return GSC.None;
         when Even => return GSC.Even;
         when Odd  => return GSC.Odd;
      end case;
   end To_Parity;

   --  Convert our Stop_Bits_Count to GNAT's Stop_Bits_Number
   function To_Stop_Bits (S : Stop_Bits_Count) return GSC.Stop_Bits_Number is
   begin
      case S is
         when One => return GSC.One;
         when Two => return GSC.Two;
      end case;
   end To_Stop_Bits;

   --  Convert our Data_Bits_Count to GNAT's Data_Bits
   function To_Data_Bits (D : Data_Bits_Count) return GSC.Data_Bits is
   begin
      case D is
         when Seven => return GSC.CS7;
         when Eight => return GSC.CS8;
      end case;
   end To_Data_Bits;

   --  Set error message
   procedure Set_Error (Conn : in out Serial_Connection; Msg : String) is
      Len : constant Natural := Natural'Min (Msg'Length, Conn.Error_Msg'Length);
   begin
      Conn.Error_Msg := [others => ' '];
      Conn.Error_Msg (1 .. Len) := Msg (Msg'First .. Msg'First + Len - 1);
      Conn.Error_Len := Len;
      Conn.Current_State := Error;
   end Set_Error;

   -----------
   -- State --
   -----------

   function State (Conn : Serial_Connection) return Connection_State is
   begin
      return Conn.Current_State;
   end State;

   ----------------
   -- Last_Error --
   ----------------

   function Last_Error (Conn : Serial_Connection) return String is
   begin
      return Conn.Error_Msg (1 .. Conn.Error_Len);
   end Last_Error;

   ----------
   -- Open --
   ----------

   procedure Open
     (Conn      : in out Serial_Connection;
      Port_Name : String;
      Config    : Serial_Config := Default_Config;
      Result    : out Status)
   is
   begin
      --  Close if already open (including Error state)
      if Conn.Port_Open then
         Close (Conn);
      end if;

      --  Open the port
      GSC.Open (Conn.Port, GSC.Port_Name (Port_Name));
      Conn.Port_Open := True;

      --  Configure the port
      GSC.Set (Conn.Port,
               Rate      => To_Data_Rate (Config.Rate),
               Parity    => To_Parity (Config.Parity),
               Bits      => To_Data_Bits (Config.Data_Bits),
               Stop_Bits => To_Stop_Bits (Config.Stop_Bits),
               Block     => False);  -- Non-blocking for timeout support

      Conn.Current_State := Open;
      Conn.Current_Rate := Config.Rate;
      Conn.Error_Len := 0;
      Result := Success;
   exception
      when GSC.Serial_Error =>
         if Conn.Port_Open then
            begin
               GSC.Close (Conn.Port);
            exception
               when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort port close after configure failure
            end;
            Conn.Port_Open := False;
         end if;
         Set_Error (Conn, "Failed to open serial port: " & Port_Name);
         Result := Frame_Error;
      when others =>
         if Conn.Port_Open then
            begin
               GSC.Close (Conn.Port);
            exception
               when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort port close after configure failure
            end;
            Conn.Port_Open := False;
         end if;
         Set_Error (Conn, "Unknown error opening serial port");
         Result := Frame_Error;
   end Open;

   ---------------------
   -- Configure_RS485 --
   ---------------------

   procedure Configure_RS485
     (Conn   : in out Serial_Connection;
      Config : RS485_Config;
      Result : out Status)
   is
   begin
      if Conn.Current_State /= Open then
         Set_Error (Conn, "Serial port is not open");
         Result := Frame_Error;
         return;
      end if;

      Result := Platform.Configure_RS485 (Conn.Port, Config);
      if Result = Frame_Error then
         Set_Error (Conn, "Failed to configure RS-485 mode");
      end if;
   end Configure_RS485;

   -----------
   -- Close --
   -----------

   procedure Close (Conn : in out Serial_Connection) is
   begin
      if Conn.Port_Open then
         GSC.Close (Conn.Port);
         Conn.Port_Open := False;
      end if;
      Conn.Current_State := Closed;
   exception
      when others =>
         Conn.Port_Open := False;
         Conn.Current_State := Closed;
   end Close;

   ----------
   -- Send --
   ----------

   function Send (Conn : in out Serial_Connection; Data : Byte_Array) return Natural is
   begin
      if Conn.Current_State /= Open or else Data'Length = 0 then
         return 0;
      end if;

      declare
         Buffer : Ada.Streams.Stream_Element_Array (1 .. Data'Length);
      begin
         for I in Data'Range loop
            Buffer (Ada.Streams.Stream_Element_Offset (I - Data'First + 1)) :=
              Ada.Streams.Stream_Element (Data (I));
         end loop;

         GSC.Write (Conn.Port, Buffer);
         return Data'Length;
      end;
   exception
      when others =>
         Set_Error (Conn, "Send failed");
         return 0;
   end Send;

   -------------
   -- Receive --
   -------------

   function Receive
     (Conn       : in out Serial_Connection;
      Buffer     : out Byte_Array;
      Max_Length : Natural;
      Timeout_Ms : Natural) return Natural
   is
      use Ada.Real_Time;

      Limit          : constant Natural := Natural'Min (Max_Length, Buffer'Length);
      Total          : Natural := 0;
      Got_Data       : Boolean := False;
      Last_Byte_Time : Time := Clock;
      Inter_Frame_Us : constant Natural :=
        Natural'Max (Get_Inter_Frame_Delay_Us (Conn.Current_Rate), 2000);
      Deadline       : constant Time := Clock + Milliseconds (Timeout_Ms);
   begin
      --  Initialize buffer before any return path
      Buffer := [others => 0];

      if Conn.Current_State /= Open or else Limit = 0 then
         return 0;
      end if;

      declare
         Temp : Ada.Streams.Stream_Element_Array
           (1 .. Ada.Streams.Stream_Element_Offset (Limit));
         Last : Ada.Streams.Stream_Element_Offset;
      begin
         while Clock < Deadline and then Total < Limit loop
            GSC.Read
              (Conn.Port,
               Temp (1 .. Ada.Streams.Stream_Element_Offset (Limit - Total)),
               Last);

            if Last >= 1 then
               for I in 1 .. Last loop
                  Buffer (Buffer'First + Total) := Byte (Temp (I));
                  Total := Total + 1;
               end loop;
               Got_Data := True;
               Last_Byte_Time := Clock;
            elsif Got_Data
              and then Clock - Last_Byte_Time >= Microseconds (Inter_Frame_Us)
            then
               exit;
            else
               delay 0.001;
            end if;
         end loop;
      end;

      return Total;
   exception
      when GSC.Serial_Error =>
         Set_Error (Conn, "Serial read error");
         return Total;
      when others =>
         Set_Error (Conn, "Unexpected serial read error");
         return Total;
   end Receive;

   -----------------
   -- Flush_Input --
   -----------------

   procedure Flush_Input (Conn : in out Serial_Connection) is
      Temp : Ada.Streams.Stream_Element_Array (1 .. 256);
      Last : Ada.Streams.Stream_Element_Offset;
   begin
      if Conn.Current_State /= Open then
         return;
      end if;

      --  Read and discard until empty
      loop
         begin
            GSC.Read (Conn.Port, Temp, Last);  --  adalang-analyzer: ignore Dead_Store -- rationale: flush intentionally discards read bytes
            exit when Last < 1;
         exception
            when others => exit;
         end;
      end loop;
   end Flush_Input;

   ------------------
   -- Flush_Output --
   ------------------

   procedure Flush_Output (Conn : Serial_Connection) is
      Delay_Us : constant Natural :=
        Natural'Max (Get_Inter_Frame_Delay_Us (Conn.Current_Rate), 5000);
   begin
      if Conn.Current_State /= Open then
         return;
      end if;

      --  Prefer OS-level tcdrain/FlushFileBuffers; fall back to 3.5 char delay
      if not Platform.Drain_Output (Conn.Port) then
         delay Duration (Delay_Us) / 1_000_000.0;
      end if;
   end Flush_Output;

   --------------------------------
   -- Get_Inter_Char_Timeout_Us --
   --------------------------------

   function Get_Inter_Char_Timeout_Us (Rate : Baud_Rate) return Natural is
      --  Modbus RTU spec §2.5.1.1: fixed 750 us above 19200 baud
      Bits_Per_Char : constant := 11;
      Baud          : Natural;
   begin
      case Rate is
         when B1200   => Baud := 1200;
         when B2400   => Baud := 2400;
         when B4800   => Baud := 4800;
         when B9600   => Baud := 9600;
         when B19200  => Baud := 19200;
         when B38400 | B57600 | B115200 => return 750;
      end case;

      --  1.5 chars * 11 bits * 1_000_000 us / baud
      return (15 * Bits_Per_Char * 100_000) / Baud;
   end Get_Inter_Char_Timeout_Us;

   -------------------------------
   -- Get_Inter_Frame_Delay_Us --
   -------------------------------

   function Get_Inter_Frame_Delay_Us (Rate : Baud_Rate) return Natural is
      --  Modbus RTU spec §2.5.1.1: fixed 1750 us above 19200 baud
      Bits_Per_Char : constant := 11;
      Baud          : Natural;
   begin
      case Rate is
         when B1200   => Baud := 1200;
         when B2400   => Baud := 2400;
         when B4800   => Baud := 4800;
         when B9600   => Baud := 9600;
         when B19200  => Baud := 19200;
         when B38400 | B57600 | B115200 => return 1750;
      end case;

      --  3.5 chars * 11 bits * 1_000_000 us / baud
      return (35 * Bits_Per_Char * 100_000) / Baud;
   end Get_Inter_Frame_Delay_Us;

end Ada_Modbus.Transport.Serial;
