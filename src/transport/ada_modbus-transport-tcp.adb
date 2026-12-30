--  Ada_Modbus.Transport.TCP - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada.Real_Time;
with Ada.Streams;
with GNAT.Sockets; use GNAT.Sockets;

package body Ada_Modbus.Transport.TCP is

   use Ada.Real_Time;
   use type Ada.Streams.Stream_Element_Offset;

   function Strip_Brackets (Host : String) return String is
   begin
      if Host'Length >= 2
        and then Host (Host'First) = '['
        and then Host (Host'Last) = ']'
      then
         return Host (Host'First + 1 .. Host'Last - 1);
      end if;
      return Host;
   end Strip_Brackets;

   procedure Set_Error (Conn : in out TCP_Connection; Msg : String) is
      Len : constant Natural := Natural'Min (Msg'Length, Conn.Error_Msg'Length);
   begin
      Conn.Error_Msg := [others => ' '];
      Conn.Error_Msg (1 .. Len) := Msg (Msg'First .. Msg'First + Len - 1);
      Conn.Error_Len := Len;
      Conn.Current_State := Error;
   end Set_Error;

   procedure Recv_Exact
     (Conn     : in out TCP_Connection;
      Target   : out Byte_Array;
      Deadline : Time;
      Received : out Natural)
   is
      Total : Natural := 0;
   begin
      Target := [others => 0];
      Received := 0;

      while Total < Target'Length loop
         if Conn.Current_State /= Connected then
            Received := Total;
            return;
         end if;

         declare
            Remaining : constant Time_Span := Deadline - Clock;
            Wait_Ms   : Natural;
            Chunk_Len : constant Natural := Target'Length - Total;
            Chunk     : Byte_Array (0 .. Chunk_Len - 1);
            Got       : Natural;
         begin
            if Remaining <= Time_Span_Zero then
               Received := Total;
               return;
            end if;

            Wait_Ms := Natural (To_Duration (Remaining) * 1000.0);
            if Wait_Ms = 0 then
               Wait_Ms := 1;
            end if;

            Got := Receive (Conn, Chunk, Chunk_Len, Wait_Ms);
            if Got = 0 then
               Received := Total;
               return;
            end if;

            for I in 0 .. Got - 1 loop
               Target (Target'First + Total + I) := Chunk (I);
            end loop;
            Total := Total + Got;
         end;
      end loop;

      Received := Total;
   end Recv_Exact;

   -----------
   -- State --
   -----------

   function State (Conn : TCP_Connection) return Connection_State is
   begin
      return Conn.Current_State;
   end State;

   ----------------
   -- Last_Error --
   ----------------

   function Last_Error (Conn : TCP_Connection) return String is
   begin
      return Conn.Error_Msg (1 .. Conn.Error_Len);
   end Last_Error;

   -------------
   -- Connect --
   -------------

   procedure Connect
     (Conn    : in out TCP_Connection;
      Host    : String;
      Port    : Natural := 502;
      Timeout : Duration := 5.0;
      Result  : out Status)
   is
      Address   : Sock_Addr_Type;
      Lit_Addr  : Inet_Addr_Type;
      Is_Lit    : Boolean := False;
      Conn_Stat : Selector_Status;
   begin
      if Conn.Socket /= No_Socket then
         Disconnect (Conn);
      end if;

      if Port < 1 or else Port > 65535 then
         Set_Error (Conn, "Invalid port");
         Result := Invalid_Request;
         return;
      end if;

      --  Resolve host before creating socket so Host_Error cannot leak an FD
      declare
         Clean_Host : constant String := Strip_Brackets (Host);
      begin
         begin
            Lit_Addr := Inet_Addr (Clean_Host);
            Is_Lit   := True;
         exception
            when Socket_Error =>
               Is_Lit := False;
         end;

         if Is_Lit then
            Address :=
              (Family => Lit_Addr.Family,
               Addr   => Lit_Addr,
               Port   => Port_Type (Port));
         else
            declare
               Resolved : constant Inet_Addr_Type :=
                 Addresses (Get_Host_By_Name (Clean_Host), 1);
            begin
               Address :=
                 (Family => Resolved.Family,
                  Addr   => Resolved,
                  Port   => Port_Type (Port));
            end;
         end if;
      end;

      --  Create socket
      Create_Socket (Conn.Socket, Address.Family, Socket_Stream);

      --  Set send/receive timeout
      if Timeout > 0.0 then
         Set_Socket_Option (Conn.Socket, Socket_Level, (Send_Timeout, Timeout));
         Set_Socket_Option (Conn.Socket, Socket_Level, (Receive_Timeout, Timeout));
      end if;

      --  Connect with timeout
      if Timeout > 0.0 then
         Connect_Socket (Conn.Socket, Address, Timeout, null, Conn_Stat);
         if Conn_Stat = Expired then
            Close_Socket (Conn.Socket);
            Conn.Socket := No_Socket;
            Set_Error (Conn, "Connect timed out");
            Result := Ada_Modbus.Timeout;
            return;
         elsif Conn_Stat /= Completed then
            Close_Socket (Conn.Socket);
            Conn.Socket := No_Socket;
            Set_Error (Conn, "Connect aborted");
            Result := Frame_Error;
            return;
         end if;
      else
         Connect_Socket (Conn.Socket, Address);
      end if;

      Conn.Address := Address;
      Conn.Current_State := Connected;
      Result := Success;
   exception
      when Socket_Error =>
         if Conn.Socket /= No_Socket then
            Close_Socket (Conn.Socket);
            Conn.Socket := No_Socket;
         end if;
         Set_Error (Conn, "Socket error during connect");
         Result := Frame_Error;
      when Host_Error =>
         if Conn.Socket /= No_Socket then
            Close_Socket (Conn.Socket);
            Conn.Socket := No_Socket;
         end if;
         Set_Error (Conn, "Host not found: " & Host);
         Result := Frame_Error;
      when others =>  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: return transport error status without leaking socket
         if Conn.Socket /= No_Socket then
            Close_Socket (Conn.Socket);
            Conn.Socket := No_Socket;
         end if;
         Set_Error (Conn, "Unexpected error during connect");
         Result := Frame_Error;
   end Connect;

   ----------------
   -- Disconnect --
   ----------------

   procedure Disconnect (Conn : in out TCP_Connection) is
   begin
      if Conn.Socket /= No_Socket then
         begin
            Shutdown_Socket (Conn.Socket, Shut_Read_Write);
         exception
            when Socket_Error => null;  --  adalang-analyzer: ignore Empty_Exception_Handler -- rationale: best-effort socket shutdown during disconnect
         end;
         Close_Socket (Conn.Socket);
         Conn.Socket := No_Socket;
      end if;
      Conn.Current_State := Disconnected;
   end Disconnect;

   ------------
   -- Listen --
   ------------

   procedure Listen
     (Conn         : in out TCP_Connection;
      Bind_Address : String;
      Port         : Natural := 502;
      Result       : out Status)
   is
      Clean_Addr : constant String := Strip_Brackets (Bind_Address);
      Bind_Addr  : Inet_Addr_Type;
      Address    : Sock_Addr_Type;
   begin
      if Conn.Server_Socket /= No_Socket then
         Close_Server (Conn);
      end if;

      if Port < 1 or else Port > 65535 then
         Set_Error (Conn, "Invalid port");
         Result := Invalid_Request;
         return;
      end if;

      Bind_Addr := Inet_Addr (Clean_Addr);

      Create_Socket (Conn.Server_Socket, Bind_Addr.Family, Socket_Stream);

      --  Allow address reuse
      Set_Socket_Option (Conn.Server_Socket, Socket_Level, (Reuse_Address, True));

      Address :=
        (Family => Bind_Addr.Family,
         Addr   => Bind_Addr,
         Port   => Port_Type (Port));

      Bind_Socket (Conn.Server_Socket, Address);
      Listen_Socket (Conn.Server_Socket, 5);

      Conn.Current_State := Listening;
      Result := Success;
   exception
      when Socket_Error =>
         if Conn.Server_Socket /= No_Socket then
            Close_Socket (Conn.Server_Socket);
            Conn.Server_Socket := No_Socket;
         end if;
         Set_Error (Conn, "Socket error during listen");
         Result := Frame_Error;
   end Listen;

   procedure Listen
     (Conn   : in out TCP_Connection;
      Port   : Natural := 502;
      Result : out Status)
   is
   begin
      Listen (Conn, "0.0.0.0", Port, Result);
   end Listen;

   -----------------------
   -- Accept_Connection --
   -----------------------

   procedure Accept_Connection
     (Server : TCP_Connection;
      Client : out TCP_Connection;
      Result : out Status)
   is
   begin
      Accept_Socket (Server.Server_Socket, Client.Socket, Client.Address);
      Client.Current_State := Connected;
      Result := Success;
   exception
      when Socket_Error =>
         Client.Current_State := Error;
         Result := Frame_Error;
   end Accept_Connection;

   ------------------
   -- Close_Server --
   ------------------

   procedure Close_Server (Conn : in out TCP_Connection) is
   begin
      if Conn.Server_Socket /= No_Socket then
         Close_Socket (Conn.Server_Socket);
         Conn.Server_Socket := No_Socket;
      end if;
      Conn.Current_State := Disconnected;
   end Close_Server;

   ----------
   -- Send --
   ----------

   function Send (Conn : in out TCP_Connection; Data : Byte_Array) return Natural is
      use Ada.Streams;
   begin
      if Conn.Current_State /= Connected or else Data'Length = 0 then
         return 0;
      end if;

      declare
         Buffer : Stream_Element_Array (1 .. Stream_Element_Offset (Data'Length));
         Offset : Stream_Element_Offset := 1;
         Last   : Stream_Element_Offset;
      begin
         for I in Data'Range loop
            Buffer (Stream_Element_Offset (I - Data'First + 1)) := Stream_Element (Data (I));
         end loop;

         while Offset <= Buffer'Last loop
            Send_Socket (Conn.Socket, Buffer (Offset .. Buffer'Last), Last);
            if Last < Offset then
               Disconnect (Conn);
               return Natural (Offset - 1);
            end if;
            Offset := Last + 1;
         end loop;

         return Data'Length;
      end;
   exception
      when Socket_Error =>
         Disconnect (Conn);
         return 0;
   end Send;

   -------------
   -- Receive --
   -------------

   function Receive
     (Conn       : in out TCP_Connection;
      Buffer     : out Byte_Array;
      Max_Length : Natural;
      Timeout_Ms : Natural) return Natural
   is
      use Ada.Streams;
      To_Read    : constant Natural := Natural'Min (Max_Length, Buffer'Length);
      Selector   : Selector_Type;
      Sel_Open   : Boolean := False;
      R_Set      : Socket_Set_Type;
      W_Set      : Socket_Set_Type;
      Status_Sel : Selector_Status;
      Timeout_Dur : constant Duration := Duration (Timeout_Ms) / 1000.0;
   begin
      Buffer := [others => 0];

      if Conn.Current_State /= Connected or else To_Read = 0 then
         return 0;
      end if;

      --  Use selector for timeout
      Create_Selector (Selector);
      Sel_Open := True;
      Empty (R_Set);
      Empty (W_Set);
      Set (R_Set, Conn.Socket);

      Check_Selector (Selector, R_Set, W_Set, Status_Sel, Timeout_Dur);
      Close_Selector (Selector);
      Sel_Open := False;

      if Status_Sel = Expired then
         return 0;  --  Timeout
      end if;

      if Status_Sel = Completed and then Is_Set (R_Set, Conn.Socket) then
         declare
            Recv_Buffer : Stream_Element_Array (1 .. Stream_Element_Offset (To_Read));
            Last        : Stream_Element_Offset;
         begin
            Receive_Socket (Conn.Socket, Recv_Buffer, Last);

            if Last < 1 then
               --  Connection closed by peer
               Disconnect (Conn);
               return 0;
            end if;

            for I in 1 .. Last loop
               Buffer (Buffer'First + Natural (I) - 1) := Byte (Recv_Buffer (I));
            end loop;

            return Natural (Last);
         end;
      end if;

      return 0;
   exception
      when Socket_Error =>
         if Sel_Open then
            begin
               Close_Selector (Selector);
            exception
               when Socket_Error => null;  --  adalang-analyzer: ignore Empty_Exception_Handler -- rationale: best-effort selector cleanup
            end;
         end if;
         Disconnect (Conn);
         return 0;
   end Receive;

   ----------------
   -- Send_Frame --
   ----------------

   procedure Send_Frame
     (Conn   : in out TCP_Connection;
      Frame  : Byte_Array;
      Result : out Status)
   is
      Sent : constant Natural := Send (Conn, Frame);
   begin
      if Sent = Frame'Length then
         Result := Success;
      else
         Result := Frame_Error;
      end if;
   end Send_Frame;

   -------------------
   -- Receive_Frame --
   -------------------

   procedure Receive_Frame
     (Conn       : in out TCP_Connection;
      Buffer     : out Byte_Array;
      Length     : out Natural;
      Timeout_Ms : Natural;
      Result     : out Status)
   is
      Deadline    : constant Time := Clock + Milliseconds (Timeout_Ms);
      Header      : Byte_Array (0 .. 5);
      Header_Recv : Natural;
      Data_Length : Natural;
      Data_Recv   : Natural;
   begin
      Buffer := [others => 0];
      Length := 0;

      if Buffer'Length < 8 then
         Result := Buffer_Too_Small;
         return;
      end if;

      --  Receive MBAP header (6 bytes: Trans ID + Proto ID + Length)
      Recv_Exact (Conn, Header, Deadline, Header_Recv);

      if Header_Recv < 6 then
         Result := (if Conn.Current_State /= Connected then Frame_Error else Timeout);
         return;
      end if;

      --  Validate MBAP Protocol ID (must be 0x0000 for Modbus TCP)
      if Header (2) /= 0 or else Header (3) /= 0 then
         Disconnect (Conn);
         Result := Frame_Error;
         return;
      end if;

      --  Extract and validate length from header (bytes 4-5, big endian)
      Data_Length := Natural (Header (4)) * 256 + Natural (Header (5));
      if Data_Length < 2 or else Data_Length > 254 then
         Disconnect (Conn);
         Result := Frame_Error;
         return;
      end if;

      if 6 + Data_Length > Buffer'Length then
         --  6 header bytes already consumed from stream; disconnect to prevent desync
         Disconnect (Conn);
         Result := Buffer_Too_Small;
         return;
      end if;

      --  Receive remaining data (Unit ID + PDU) within the same timeout budget
      declare
         Data_Buffer : Byte_Array (0 .. Data_Length - 1);
      begin
         Recv_Exact (Conn, Data_Buffer, Deadline, Data_Recv);

         if Data_Recv < Data_Length then
            Result := (if Conn.Current_State /= Connected then Frame_Error else Timeout);
            return;
         end if;

         --  Combine header and data into buffer
         Buffer (Buffer'First .. Buffer'First + 5) := Header;
         for I in 0 .. Data_Length - 1 loop
            Buffer (Buffer'First + 6 + I) := Data_Buffer (I);
         end loop;

         Length := 6 + Data_Length;
         Result := Success;
      end;
   exception
      when Socket_Error =>
         Disconnect (Conn);
         Result := Frame_Error;
   end Receive_Frame;

end Ada_Modbus.Transport.TCP;
