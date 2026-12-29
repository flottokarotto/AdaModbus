--  Ada_Modbus.Transport.TLS - TLS/SSL Transport Layer Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

with Ada.Calendar;
with Ada.Calendar.Formatting;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Real_Time;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Unchecked_Deallocation;
with GNAT.Semaphores;
with SPARKTLS.Cert_Verify;
with SPARKTLS.Client;
with SPARKTLS.Credentials;
with SPARKTLS.Initialize;
with SPARKTLS.PEM;
with SPARKTLS.Server;
with System;
with X509;

package body Ada_Modbus.Transport.TLS is

   use Ada.Real_Time;
   use Ada.Streams;
   use type GNAT.Sockets.Family_Type;
   use type GNAT.Sockets.Selector_Status;
   use type GNAT.Sockets.Socket_Type;
   use type SPARKNaCl.N32;
   use type SPARKTLS.Connection_State;

   procedure Free_Client_Session is new Ada.Unchecked_Deallocation
     (SPARKTLS.Client_Session, Client_Session_Ptr);

   procedure Free_Server_Session is new Ada.Unchecked_Deallocation
     (SPARKTLS.Server_Session, Server_Session_Ptr);

   procedure Free_Pool is new Ada.Unchecked_Deallocation
     (SPARKTLS.Handshake_Pool, Handshake_Pool_Ptr);

   procedure Free_Identity is new Ada.Unchecked_Deallocation
     (SPARKTLS.Identity, Identity_Ptr);

   procedure Free_Trust_Store is new Ada.Unchecked_Deallocation
     (SPARKTLS.Trust_Store, Trust_Store_Ptr);

   type String_Ptr is access all String;
   type Stream_Buf_Ptr is access all Stream_Element_Array;

   procedure Free_String is new Ada.Unchecked_Deallocation (String, String_Ptr);
   procedure Free_Stream_Buf is new Ada.Unchecked_Deallocation
     (Stream_Element_Array, Stream_Buf_Ptr);

   ---------------------------------------------------------------------------
   --  Heap-backed PEM trust store loader (avoids multi-MB Trust_Store /
   --  1 MB Read_File stack allocations inside Ada tasks)
   ---------------------------------------------------------------------------

   procedure Load_CA_Bundle
     (Store : in out SPARKTLS.Trust_Store;
      Path  : String;
      OK    : out Boolean)
   is
      use Ada.Streams.Stream_IO;
      use type X509.N32;

      Cap      : constant Stream_Element_Offset :=
        Stream_Element_Offset (SPARKTLS.PEM.Max_PEM_Input) + 1;
      F        : File_Type;
      SE       : Stream_Buf_Ptr := null;
      Text     : String_Ptr := null;
      Last     : Stream_Element_Offset := 0;
      Text_Len : Natural := 0;
      Pos      : Positive;
      Loaded   : Natural := 0;
   begin
      OK := False;

      Open (F, In_File, Path);
      SE := new Stream_Element_Array (1 .. Cap);
      Read (F, SE.all, Last);
      Close (F);

      if Last = 0 or else Last > Cap - 1 then
         Free_Stream_Buf (SE);
         return;
      end if;

      Text_Len := Natural (Last);
      Text     := new String (1 .. Text_Len);
      for I in 1 .. Text_Len loop
         Text (I) := Character'Val (SE (Stream_Element_Offset (I)));
      end loop;
      Free_Stream_Buf (SE);

      Pos := 1;
      while Pos <= Text_Len loop
         declare
            Begin_Marker : constant String := "-----BEGIN ";
            Found        : Boolean := False;
         begin
            while Pos + Begin_Marker'Length - 1 <= Text_Len loop
               if Text (Pos .. Pos + Begin_Marker'Length - 1) = Begin_Marker then
                  Found := True;
                  exit;
               end if;
               Pos := Pos + 1;
            end loop;
            exit when not Found;
         end;

         declare
            R      : SPARKTLS.PEM.Decode_Result;
            Add_OK : Boolean;
         begin
            SPARKTLS.PEM.Decode
              (Text (Pos .. Text_Len),
               R,
               Expected_Label => SPARKTLS.PEM.Label_Certificate);

            if R.OK
              and then R.DER_Len > 0
              and then R.DER_Len <= X509.N32 (SPARKTLS.Max_Cert_DER)
              and then Store.Root_Count < SPARKTLS.Max_Root_Pool_Size
            then
               SPARKTLS.Cert_Verify.Add_Root
                 (Store, R.DER (0 .. R.DER_Len - 1), Add_OK);
               if Add_OK then
                  Loaded := Loaded + 1;
               end if;
            end if;

            if R.Next_Pos > Pos then
               Pos := R.Next_Pos;
            else
               Pos := Pos + 11;
            end if;
         end;
      end loop;

      Free_String (Text);
      OK := Loaded > 0;
   exception
      when others =>
         if Is_Open (F) then
            Close (F);
         end if;
         if SE /= null then
            Free_Stream_Buf (SE);
         end if;
         if Text /= null then
            Free_String (Text);
         end if;
         OK := False;
   end Load_CA_Bundle;

   ---------------------------------------------------------------------------
   --  Library-level SPARKTLS & System Roots initialization
   ---------------------------------------------------------------------------

   System_Roots_Cache : aliased SPARKTLS.Trust_Store;

   Init_Lock : GNAT.Semaphores.Binary_Semaphore
     (Initially_Available => True, Ceiling => System.Default_Priority);

   TLS_Init_Done   : Boolean := False;
   TLS_Init_OK     : Boolean := False;
   Roots_Init_Done : Boolean := False;
   Roots_Init_OK   : Boolean := False;

   procedure Ensure_TLS_Initialized (OK : out Boolean) is
   begin
      Init_Lock.Seize;
      begin
         if not TLS_Init_Done then
            SPARKTLS.Initialize (TLS_Init_OK, Mode => SPARKTLS.Non_FIPS);
            TLS_Init_Done := True;
         end if;
         OK := TLS_Init_OK;
      exception
         when others =>
            Init_Lock.Release;
            raise;
      end;
      Init_Lock.Release;
   end Ensure_TLS_Initialized;

   procedure Ensure_System_Roots (OK : out Boolean) is
      procedure Try_Bundle (Path : String) is
      begin
         if not Roots_Init_OK and then Ada.Directories.Exists (Path) then
            Load_CA_Bundle (System_Roots_Cache, Path, Roots_Init_OK);
         end if;
      end Try_Bundle;
   begin
      Init_Lock.Seize;
      begin
         if not Roots_Init_Done then
            Roots_Init_OK := False;
            Try_Bundle ("/etc/ssl/certs/ca-certificates.crt");
            Try_Bundle ("/etc/pki/tls/certs/ca-bundle.crt");
            Try_Bundle ("/etc/ssl/ca-bundle.pem");
            if Roots_Init_OK then
               Roots_Init_Done := True;
            end if;
         end if;
         OK := Roots_Init_OK;
      exception
         when others =>
            Init_Lock.Release;
            raise;
      end;
      Init_Lock.Release;
   end Ensure_System_Roots;

   ---------------------------------------------------------------------------
   --  UTC clock callback for X.509 certificate validity checking
   ---------------------------------------------------------------------------

   function Current_UTC_Time return X509.Date_Time is
      Now : constant Ada.Calendar.Time := Ada.Calendar.Clock;
      Y   : Ada.Calendar.Year_Number;
      Mo  : Ada.Calendar.Month_Number;
      D   : Ada.Calendar.Day_Number;
      Hr  : Ada.Calendar.Formatting.Hour_Number;
      Mn  : Ada.Calendar.Formatting.Minute_Number;
      Sc  : Ada.Calendar.Formatting.Second_Number;
      SS  : Ada.Calendar.Formatting.Second_Duration;
   begin
      Ada.Calendar.Formatting.Split
        (Now, Y, Mo, D, Hr, Mn, Sc, SS, Time_Zone => 0);  --  adalang-analyzer: ignore Dead_Store -- rationale: sub-second SS not used by UTC_Time
      return
        (Year   => Y,
         Month  => Mo,
         Day    => D,
         Hour   => Hr,
         Minute => Mn,
         Second => Sc);
   end Current_UTC_Time;

   ---------------------------------------------------------------------------
   --  State & error helpers
   ---------------------------------------------------------------------------

   procedure Set_Error
     (Connection : in out TLS_Connection;
      Message    : String)
   is
   begin
      Connection.Current_State := Error;
      Connection.Error_Message := To_Unbounded_String (Message);
   end Set_Error;

   procedure Cleanup_Resources (Connection : in out TLS_Connection) is
   begin
      if Connection.Client_Sess /= null then
         if Connection.TLS_Pool /= null then
            begin
               SPARKTLS.Drop (Connection.Client_Sess.all, Connection.TLS_Pool.all);
            exception
               when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort resource cleanup
            end;
         end if;
         Free_Client_Session (Connection.Client_Sess);
      end if;

      if Connection.Server_Sess /= null then
         if Connection.TLS_Pool /= null then
            begin
               SPARKTLS.Drop (Connection.Server_Sess.all, Connection.TLS_Pool.all);
            exception
               when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort resource cleanup
            end;
         end if;
         Free_Server_Session (Connection.Server_Sess);
      end if;

      if Connection.TLS_Pool /= null then
         Free_Pool (Connection.TLS_Pool);
      end if;

      if Connection.Own_Identity /= null then
         SPARKTLS.Cert_Verify.Sanitize_Identity (Connection.Own_Identity.all);
         Free_Identity (Connection.Own_Identity);
      end if;

      if Connection.Custom_Roots /= null then
         Free_Trust_Store (Connection.Custom_Roots);
      end if;

      if Connection.Sock /= GNAT.Sockets.No_Socket then
         begin
            GNAT.Sockets.Close_Socket (Connection.Sock);
         exception
            when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort resource cleanup
         end;
         Connection.Sock := GNAT.Sockets.No_Socket;
      end if;

      Connection.Plain_Buf := [others => 0];
      Connection.Plain_Pos := 1;
      Connection.Plain_Len := 0;
      Connection.Wire_Buf  := [others => 0];
      Connection.Wire_Pos  := 0;
      Connection.Wire_Len  := 0;
   end Cleanup_Resources;

   function Active_Session_State
     (Connection : TLS_Connection) return SPARKTLS.Connection_State
   is
   begin
      if Connection.Client_Sess /= null then
         return SPARKTLS.State (Connection.Client_Sess.all);
      elsif Connection.Server_Sess /= null then
         return SPARKTLS.State (Connection.Server_Sess.all);
      else
         return SPARKTLS.Idle;
      end if;
   end Active_Session_State;

   function Active_Last_Error (Connection : TLS_Connection) return String is
   begin
      if Connection.Client_Sess /= null then
         return SPARKTLS.Describe (SPARKTLS.Last_Error (Connection.Client_Sess.all));
      elsif Connection.Server_Sess /= null then
         return SPARKTLS.Describe (SPARKTLS.Last_Error (Connection.Server_Sess.all));
      else
         return "No active TLS session";
      end if;
   end Active_Last_Error;

   function Active_Peer_Closed_Cleanly (Connection : TLS_Connection) return Boolean is
   begin
      if Connection.Client_Sess /= null then
         return SPARKTLS.Peer_Closed_Cleanly (Connection.Client_Sess.all);
      elsif Connection.Server_Sess /= null then
         return SPARKTLS.Peer_Closed_Cleanly (Connection.Server_Sess.all);
      else
         return False;
      end if;
   end Active_Peer_Closed_Cleanly;

   function Active_Has_Plaintext (Connection : TLS_Connection) return Boolean is
   begin
      if Connection.Client_Sess /= null then
         return SPARKTLS.Has_Plaintext (Connection.Client_Sess.all);
      elsif Connection.Server_Sess /= null then
         return SPARKTLS.Has_Plaintext (Connection.Server_Sess.all);
      else
         return False;
      end if;
   end Active_Has_Plaintext;

   procedure Active_Read_Plaintext
     (Connection : in out TLS_Connection;
      Dest       : out SPARKNaCl.Byte_Seq;
      Bytes_Read : out SPARKNaCl.N32)
   is
   begin
      if Connection.Client_Sess /= null then
         SPARKTLS.Read_Plaintext (Connection.Client_Sess.all, Dest, Bytes_Read);
      elsif Connection.Server_Sess /= null then
         SPARKTLS.Read_Plaintext (Connection.Server_Sess.all, Dest, Bytes_Read);
      else
         Dest       := [others => 0];
         Bytes_Read := 0;
      end if;
   end Active_Read_Plaintext;

   procedure Active_Advance
     (Connection : in out TLS_Connection;
      Res        : out SPARKTLS.Action)
   is
   begin
      if Connection.Client_Sess /= null then
         SPARKTLS.Client.Advance
           (Connection.Client_Sess.all, Connection.TLS_Pool.all, Res);
      elsif Connection.Server_Sess /= null then
         SPARKTLS.Server.Advance
           (Connection.Server_Sess.all, Connection.TLS_Pool.all, Res);
      else
         Res := SPARKTLS.Error_Alert;
      end if;
   end Active_Advance;

   ---------------------------------------------------------------------------
   --  Low-level socket & TLS record I/O helpers
   ---------------------------------------------------------------------------

   type IO_Outcome is (IO_OK, IO_Timeout, IO_EOF, IO_Error);

   procedure Send_Stream_All
     (Sock     : GNAT.Sockets.Socket_Type;
      Data     : Stream_Element_Array;
      Deadline : Time;
      OK       : out Boolean;
      Err      : out Unbounded_String)
   is
      Offset   : Stream_Element_Offset := Data'First;
      Last     : Stream_Element_Offset;
      Selector : GNAT.Sockets.Selector_Type;
      R_Set    : GNAT.Sockets.Socket_Set_Type;
      W_Set    : GNAT.Sockets.Socket_Set_Type;
      Sel_Stat : GNAT.Sockets.Selector_Status;
      Sel_Open : Boolean := False;
   begin
      OK  := False;
      Err := Null_Unbounded_String;

      if Data'Length = 0 then
         OK := True;
         return;
      end if;

      GNAT.Sockets.Create_Selector (Selector);
      Sel_Open := True;

      while Offset <= Data'Last loop
         declare
            Remaining : constant Time_Span := Deadline - Clock;
         begin
            if Remaining <= Time_Span_Zero then
               GNAT.Sockets.Close_Selector (Selector);
               Sel_Open := False;
               Err := To_Unbounded_String ("Socket send timeout");
               return;
            end if;

            GNAT.Sockets.Empty (R_Set);
            GNAT.Sockets.Empty (W_Set);
            GNAT.Sockets.Set (W_Set, Sock);
            GNAT.Sockets.Check_Selector
              (Selector, R_Set, W_Set, Sel_Stat, To_Duration (Remaining));
         end;

         if Sel_Stat = GNAT.Sockets.Expired then
            GNAT.Sockets.Close_Selector (Selector);
            Sel_Open := False;
            Err := To_Unbounded_String ("Socket send timeout");
            return;
         elsif Sel_Stat /= GNAT.Sockets.Completed
           or else not GNAT.Sockets.Is_Set (W_Set, Sock)
         then
            GNAT.Sockets.Close_Selector (Selector);
            Sel_Open := False;
            Err := To_Unbounded_String ("Socket write selector aborted");
            return;
         end if;

         GNAT.Sockets.Send_Socket (Sock, Data (Offset .. Data'Last), Last);
         if Last < Offset then
            GNAT.Sockets.Close_Selector (Selector);
            Sel_Open := False;
            Err := To_Unbounded_String ("Socket closed while writing data");
            return;
         end if;
         Offset := Last + 1;
      end loop;

      GNAT.Sockets.Close_Selector (Selector);
      Sel_Open := False;
      OK := True;
   exception
      when E : GNAT.Sockets.Socket_Error =>
         if Sel_Open then
            begin
               GNAT.Sockets.Close_Selector (Selector);
            exception
               when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort resource cleanup
            end;
         end if;
         Err := To_Unbounded_String
           ("Socket send error: " & Ada.Exceptions.Exception_Message (E));
         OK := False;
      when E : others =>
         if Sel_Open then
            begin
               GNAT.Sockets.Close_Selector (Selector);
            exception
               when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort resource cleanup
            end;
         end if;
         Err := To_Unbounded_String (Ada.Exceptions.Exception_Message (E));
         OK := False;
   end Send_Stream_All;

   procedure Drain_And_Send
     (Connection : in out TLS_Connection;
      Deadline   : Time;
      OK         : out Boolean;
      Err        : out Unbounded_String)
   is
      Out_Buf : SPARKNaCl.Byte_Seq (0 .. 16644);
      N       : SPARKNaCl.N32;
   begin
      OK  := True;
      Err := Null_Unbounded_String;
      loop
         if Connection.Client_Sess /= null then
            SPARKTLS.Drain_Ciphertext (Connection.Client_Sess.all, Out_Buf, N);
         elsif Connection.Server_Sess /= null then
            SPARKTLS.Drain_Ciphertext (Connection.Server_Sess.all, Out_Buf, N);
         else
            N := 0;
         end if;
         exit when N = 0;

         declare
            Raw : Stream_Element_Array (1 .. Stream_Element_Offset (N));
         begin
            for I in 0 .. N - 1 loop
               Raw (Stream_Element_Offset (I) + 1) := Stream_Element (Out_Buf (I));
            end loop;
            Send_Stream_All (Connection.Sock, Raw, Deadline, OK, Err);
            exit when not OK;
         end;
      end loop;
   end Drain_And_Send;

   --  Stream-preserving ciphertext feed: never drops partial record bytes on timeout
   procedure Feed_Wire_Chunk
     (Connection : in out TLS_Connection;
      Deadline   : Time;
      Outcome    : out IO_Outcome;
      Err        : out Unbounded_String)
   is
      procedure Feed_Pending (Fed : out SPARKNaCl.N32) is
         Pending_Len : constant SPARKNaCl.N32 :=
           Connection.Wire_Len - Connection.Wire_Pos;
         Slice       : SPARKNaCl.Byte_Seq (0 .. Pending_Len - 1);
      begin
         for I in 0 .. Pending_Len - 1 loop
            Slice (I) := Connection.Wire_Buf (Connection.Wire_Pos + I);
         end loop;

         if Connection.Client_Sess /= null then
            SPARKTLS.Feed_Ciphertext (Connection.Client_Sess.all, Slice, Fed);
         elsif Connection.Server_Sess /= null then
            SPARKTLS.Feed_Ciphertext (Connection.Server_Sess.all, Slice, Fed);
         else
            Fed := 0;
         end if;

         Connection.Wire_Pos := Connection.Wire_Pos + Fed;
         if Connection.Wire_Pos >= Connection.Wire_Len then
            Connection.Wire_Pos := 0;
            Connection.Wire_Len := 0;
         end if;
      end Feed_Pending;

      Selector : GNAT.Sockets.Selector_Type;
      R_Set    : GNAT.Sockets.Socket_Set_Type;
      W_Set    : GNAT.Sockets.Socket_Set_Type;
      Sel_Stat : GNAT.Sockets.Selector_Status;
      Sel_Open : Boolean := False;
      Raw      : Stream_Element_Array (1 .. Stream_Element_Offset (Wire_Buf_Capacity));
      Last     : Stream_Element_Offset;
      Fed      : SPARKNaCl.N32;
   begin
      Outcome := IO_Error;
      Err     := Null_Unbounded_String;

      if Connection.Wire_Pos < Connection.Wire_Len then
         Feed_Pending (Fed);
         if Fed > 0 then
            Outcome := IO_OK;
         else
            Err     := To_Unbounded_String ("SPARKTLS input buffer full");
            Outcome := IO_Error;
         end if;
         return;
      end if;

      declare
         Remaining : constant Time_Span := Deadline - Clock;
      begin
         if Remaining <= Time_Span_Zero then
            Outcome := IO_Timeout;
            return;
         end if;

         GNAT.Sockets.Create_Selector (Selector);
         Sel_Open := True;
         GNAT.Sockets.Empty (R_Set);
         GNAT.Sockets.Empty (W_Set);
         GNAT.Sockets.Set (R_Set, Connection.Sock);
         GNAT.Sockets.Check_Selector
           (Selector, R_Set, W_Set, Sel_Stat, To_Duration (Remaining));
         GNAT.Sockets.Close_Selector (Selector);
         Sel_Open := False;
      end;

      if Sel_Stat = GNAT.Sockets.Expired then
         Outcome := IO_Timeout;
         return;
      elsif Sel_Stat /= GNAT.Sockets.Completed
        or else not GNAT.Sockets.Is_Set (R_Set, Connection.Sock)
      then
         Err     := To_Unbounded_String ("Socket selector aborted");
         Outcome := IO_Error;
         return;
      end if;

      GNAT.Sockets.Receive_Socket (Connection.Sock, Raw, Last);
      if Last < 1 then
         Outcome := IO_EOF;
         return;
      end if;

      for I in 1 .. Last loop
         Connection.Wire_Buf (SPARKNaCl.N32 (I - 1)) := SPARKNaCl.Byte (Raw (I));
      end loop;
      Connection.Wire_Pos := 0;
      Connection.Wire_Len := SPARKNaCl.N32 (Last);

      Feed_Pending (Fed);
      if Fed = 0 then
         Err     := To_Unbounded_String ("SPARKTLS input buffer full");
         Outcome := IO_Error;
         return;
      end if;

      Outcome := IO_OK;
   exception
      when E : GNAT.Sockets.Socket_Error =>
         if Sel_Open then
            begin
               GNAT.Sockets.Close_Selector (Selector);
            exception
               when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort resource cleanup
            end;
         end if;
         Err     := To_Unbounded_String
           ("Socket receive error: " & Ada.Exceptions.Exception_Message (E));
         Outcome := IO_Error;
      when E : others =>
         if Sel_Open then
            begin
               GNAT.Sockets.Close_Selector (Selector);
            exception
               when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort resource cleanup
            end;
         end if;
         Err     := To_Unbounded_String (Ada.Exceptions.Exception_Message (E));
         Outcome := IO_Error;
   end Feed_Wire_Chunk;

   procedure Compact_Plain_Buf (Connection : in out TLS_Connection) is
      Remaining : Natural;
   begin
      if Connection.Plain_Pos > Connection.Plain_Len then
         Connection.Plain_Pos := 1;
         Connection.Plain_Len := 0;
      elsif Connection.Plain_Pos > 1 then
         Remaining := Connection.Plain_Len - Connection.Plain_Pos + 1;
         Connection.Plain_Buf (1 .. Remaining) :=
           Connection.Plain_Buf (Connection.Plain_Pos .. Connection.Plain_Len);
         Connection.Plain_Pos := 1;
         Connection.Plain_Len := Remaining;
      end if;
   end Compact_Plain_Buf;

   procedure Append_Plain_Bytes
     (Connection : in out TLS_Connection;
      Data       : SPARKNaCl.Byte_Seq;
      OK         : out Boolean)
   is
   begin
      Compact_Plain_Buf (Connection);
      if Connection.Plain_Len + Data'Length > Plain_Buf_Capacity then
         OK := False;
         return;
      end if;
      for I in Data'Range loop
         Connection.Plain_Len := Connection.Plain_Len + 1;
         Connection.Plain_Buf (Connection.Plain_Len) := Byte (Data (I));
      end loop;
      OK := True;
   end Append_Plain_Bytes;

   procedure Run_Handshake_Loop
     (Connection : in out TLS_Connection;
      Timeout_Ms : Natural;
      Result     : out Status)
   is
      Deadline : constant Time :=
        Clock + Milliseconds (Natural'Max (Timeout_Ms, 1000));
      Res      : SPARKTLS.Action;
      App_Buf  : SPARKNaCl.Byte_Seq (0 .. 16383);
      App_N    : SPARKNaCl.N32;
      Send_OK  : Boolean;
      Append_OK : Boolean;
      Outcome  : IO_Outcome;
      Err      : Unbounded_String;
   begin
      loop
         if Clock >= Deadline then
            Set_Error (Connection, "TLS handshake timeout");
            Result := Timeout;
            return;
         end if;

         Active_Advance (Connection, Res);

         case Res is
            when SPARKTLS.Has_Output =>
               Drain_And_Send (Connection, Deadline, Send_OK, Err);
               if not Send_OK then
                  Set_Error (Connection, To_String (Err));
                  Result := Frame_Error;
                  return;
               end if;
               if Active_Session_State (Connection) = SPARKTLS.Error_State then
                  Set_Error
                    (Connection,
                     "TLS handshake failed: " & Active_Last_Error (Connection));
                  Result := Frame_Error;
                  return;
               end if;

            when SPARKTLS.Need_Input =>
               Feed_Wire_Chunk (Connection, Deadline, Outcome, Err);
               case Outcome is
                  when IO_OK =>
                     null;
                  when IO_Timeout =>
                     Set_Error (Connection, "TLS handshake timeout");
                     Result := Timeout;
                     return;
                  when IO_EOF =>
                     Set_Error
                       (Connection, "Connection closed during TLS handshake");
                     Result := Frame_Error;
                     return;
                  when IO_Error =>
                     Set_Error (Connection, To_String (Err));
                     Result := Frame_Error;
                     return;
               end case;

            when SPARKTLS.Handshake_Done =>
               Result := Success;
               return;

            when SPARKTLS.Plaintext_Ready =>
               Active_Read_Plaintext (Connection, App_Buf, App_N);
               if App_N > 0 then
                  Append_Plain_Bytes
                    (Connection, App_Buf (0 .. App_N - 1), Append_OK);
                  if not Append_OK then
                     Set_Error (Connection, "Plaintext buffer overflow");
                     Result := Frame_Error;
                     return;
                  end if;
               end if;

            when SPARKTLS.Error_Alert =>
               declare
                  Msg : constant String := Active_Last_Error (Connection);
               begin
                  Drain_And_Send (Connection, Deadline, Send_OK, Err);
                  Set_Error (Connection, "TLS handshake failed: " & Msg);
                  Result := Frame_Error;
                  return;
               end;

            when SPARKTLS.Shutdown =>
               Set_Error
                 (Connection, "Peer closed connection during TLS handshake");
               Result := Frame_Error;
               return;

            when SPARKTLS.OK =>
               null;
         end case;
      end loop;
   end Run_Handshake_Loop;

   procedure Fill_Plain_Buffer
     (Connection : in out TLS_Connection;
      Deadline   : Time;
      Result     : out Status)
   is
      Res       : SPARKTLS.Action;
      App_Buf   : SPARKNaCl.Byte_Seq (0 .. 16383);
      App_N     : SPARKNaCl.N32;
      Send_OK   : Boolean;
      Append_OK : Boolean;
      Outcome   : IO_Outcome;
      Err       : Unbounded_String;
   begin
      Compact_Plain_Buf (Connection);
      if Connection.Plain_Len >= Plain_Buf_Capacity then
         Set_Error (Connection, "Plaintext receive buffer full");
         Result := Frame_Error;
         return;
      end if;

      loop
         if Active_Has_Plaintext (Connection) then
            Active_Read_Plaintext (Connection, App_Buf, App_N);
            if App_N > 0 then
               Append_Plain_Bytes
                 (Connection, App_Buf (0 .. App_N - 1), Append_OK);
               if not Append_OK then
                  Set_Error (Connection, "Plaintext buffer overflow");
                  Result := Frame_Error;
                  return;
               end if;
               Result := Success;
               return;
            end if;
         end if;

         if Clock >= Deadline then
            Result := Timeout;
            return;
         end if;

         Active_Advance (Connection, Res);

         case Res is
            when SPARKTLS.Plaintext_Ready =>
               Active_Read_Plaintext (Connection, App_Buf, App_N);
               if App_N > 0 then
                  Append_Plain_Bytes
                    (Connection, App_Buf (0 .. App_N - 1), Append_OK);
                  if not Append_OK then
                     Set_Error (Connection, "Plaintext buffer overflow");
                     Result := Frame_Error;
                     return;
                  end if;
                  Result := Success;
                  return;
               end if;

            when SPARKTLS.Has_Output =>
               Drain_And_Send (Connection, Deadline, Send_OK, Err);
               if not Send_OK then
                  Set_Error (Connection, To_String (Err));
                  Result := Frame_Error;
                  return;
               end if;
               if Active_Session_State (Connection) = SPARKTLS.Error_State then
                  Set_Error
                    (Connection, "TLS error: " & Active_Last_Error (Connection));
                  Result := Frame_Error;
                  return;
               end if;

            when SPARKTLS.Need_Input =>
               Feed_Wire_Chunk (Connection, Deadline, Outcome, Err);
               case Outcome is
                  when IO_OK =>
                     null;
                  when IO_Timeout =>
                     Result := Timeout;
                     return;
                  when IO_EOF =>
                     if Active_Peer_Closed_Cleanly (Connection) then
                        Set_Error (Connection, "Peer closed TLS connection");
                     else
                        Set_Error
                          (Connection,
                           "Peer closed connection without TLS close_notify");
                     end if;
                     Result := Frame_Error;
                     return;
                  when IO_Error =>
                     Set_Error (Connection, To_String (Err));
                     Result := Frame_Error;
                     return;
               end case;

            when SPARKTLS.Shutdown =>
               Set_Error (Connection, "Peer closed TLS connection");
               Result := Frame_Error;
               return;

            when SPARKTLS.Error_Alert =>
               declare
                  Msg : constant String := Active_Last_Error (Connection);
               begin
                  Drain_And_Send (Connection, Deadline, Send_OK, Err);
                  Set_Error (Connection, "TLS error: " & Msg);
                  Result := Frame_Error;
                  return;
               end;

            when SPARKTLS.OK | SPARKTLS.Handshake_Done =>
               null;
         end case;
      end loop;
   end Fill_Plain_Buffer;

   --  Ensure at least Needed plaintext bytes are buffered without consuming them
   procedure Ensure_Plain_Bytes
     (Connection : in out TLS_Connection;
      Needed     : Natural;
      Deadline   : Time;
      Result     : out Status)
   is
      function Available return Natural is
        (if Connection.Plain_Pos <= Connection.Plain_Len
         then Connection.Plain_Len - Connection.Plain_Pos + 1
         else 0);
   begin
      while Available < Needed loop
         Fill_Plain_Buffer (Connection, Deadline, Result);
         if Result /= Success then
            return;
         end if;
      end loop;
      Result := Success;
   end Ensure_Plain_Bytes;

   procedure Connect_TCP
     (Host       : String;
      Port       : Natural;
      Timeout_Ms : Natural;
      Sock       : out GNAT.Sockets.Socket_Type;
      Err        : out Unbounded_String)
   is
      Port_Num : constant GNAT.Sockets.Port_Type := GNAT.Sockets.Port_Type (Port);
      Timeout  : constant Duration := Duration (Timeout_Ms) / 1000.0;
      Lit_Addr : GNAT.Sockets.Inet_Addr_Type;
      Is_Lit   : Boolean := False;

      procedure Try_Addr (Addr : GNAT.Sockets.Sock_Addr_Type) is
         S           : GNAT.Sockets.Socket_Type;
         Conn_Status : GNAT.Sockets.Selector_Status;
      begin
         GNAT.Sockets.Create_Socket
           (Socket => S,
            Family => Addr.Family,
            Mode   => GNAT.Sockets.Socket_Stream);

         if Timeout > 0.0 then
            GNAT.Sockets.Set_Socket_Option
              (Socket => S,
               Level  => GNAT.Sockets.Socket_Level,
               Option => (Name => GNAT.Sockets.Receive_Timeout, Timeout => Timeout));
            GNAT.Sockets.Set_Socket_Option
              (Socket => S,
               Level  => GNAT.Sockets.Socket_Level,
               Option => (Name => GNAT.Sockets.Send_Timeout, Timeout => Timeout));
         end if;

         begin
            if Timeout > 0.0 then
               GNAT.Sockets.Connect_Socket
                 (Socket   => S,
                  Server   => Addr,
                  Timeout  => Timeout,
                  Selector => null,
                  Status   => Conn_Status);
               if Conn_Status /= GNAT.Sockets.Completed then
                  raise GNAT.Sockets.Socket_Error
                    with (if Conn_Status = GNAT.Sockets.Expired
                          then "Connection timed out"
                          else "Connection aborted");
               end if;
            else
               GNAT.Sockets.Connect_Socket (Socket => S, Server => Addr);
            end if;
         exception
            when others =>
               GNAT.Sockets.Close_Socket (S);
               raise;
         end;

         Sock := S;
      end Try_Addr;
   begin
      Sock := GNAT.Sockets.No_Socket;
      Err  := Null_Unbounded_String;

      begin
         Lit_Addr := GNAT.Sockets.Inet_Addr (Host);
         Is_Lit   := True;
      exception
         when GNAT.Sockets.Socket_Error =>
            Is_Lit := False;
      end;

      if Is_Lit then
         Try_Addr
           ((Family => Lit_Addr.Family,
             Addr   => Lit_Addr,
             Port   => Port_Num));
      else
         declare
            Host_Entry : constant GNAT.Sockets.Host_Entry_Type :=
              GNAT.Sockets.Get_Host_By_Name (Host);
            Count      : constant Natural :=
              GNAT.Sockets.Addresses_Length (Host_Entry);
            Last_Err   : Unbounded_String;
         begin
            for Pass in 1 .. 2 loop
               for I in 1 .. Count loop
                  declare
                     IP      : constant GNAT.Sockets.Inet_Addr_Type :=
                       GNAT.Sockets.Addresses (Host_Entry, I);
                     Use_Now : constant Boolean :=
                       (if Pass = 1 then IP.Family = GNAT.Sockets.Family_Inet
                        else IP.Family /= GNAT.Sockets.Family_Inet);
                  begin
                     if Use_Now then
                        begin
                           Try_Addr
                             ((Family => IP.Family,
                               Addr   => IP,
                               Port   => Port_Num));
                           exit;
                        exception
                           when E : others =>
                              Last_Err := To_Unbounded_String
                                (Ada.Exceptions.Exception_Message (E));
                        end;
                     end if;
                  end;
               end loop;
               exit when Sock /= GNAT.Sockets.No_Socket;
            end loop;

            if Sock = GNAT.Sockets.No_Socket then
               if Count = 0 then
                  Err := To_Unbounded_String ("No addresses resolved for " & Host);
               else
                  Err := Last_Err;
               end if;
            end if;
         end;
      end if;

   exception
      when E : others =>
         Err  := To_Unbounded_String (Ada.Exceptions.Exception_Message (E));
         Sock := GNAT.Sockets.No_Socket;
   end Connect_TCP;

   -----------
   -- State --
   -----------

   function State (Connection : TLS_Connection) return Connection_State is
   begin
      return Connection.Current_State;
   end State;

   ----------------
   -- Last_Error --
   ----------------

   function Last_Error (Connection : TLS_Connection) return String is
   begin
      return To_String (Connection.Error_Message);
   end Last_Error;

   -------------
   -- Connect --
   -------------

   procedure Connect
     (Connection : in out TLS_Connection;
      Host       : String;
      Port       : Natural := Default_TLS_Port;
      Config     : TLS_Config;
      Timeout_Ms : Natural := 5000;
      Result     : out Status)
   is
      Init_OK  : Boolean;
      Roots_OK : Boolean;
      Load_OK  : Boolean;
      Trust    : SPARKTLS.Trust_Store_Access := null;
      Local_Id : SPARKTLS.Identity_Access := SPARKTLS.No_Identity'Access;
      TCP_Err  : Unbounded_String;
      HS_Res   : Status;
   begin
      Disconnect (Connection);
      Connection.Error_Message := Null_Unbounded_String;
      Connection.Server_Mode   := False;
      Connection.Verify_Peer   := Config.Verify_Peer;

      if Port < 1 or else Port > 65535 then
         Set_Error (Connection, "TLS connect: invalid port");
         Result := Invalid_Request;
         return;
      end if;

      if Host'Length = 0 or else Host'Length > SPARKTLS.Max_Hostname_Len then
         Set_Error (Connection, "TLS connect: invalid host length");
         Result := Frame_Error;
         return;
      end if;

      Ensure_TLS_Initialized (Init_OK);
      if not Init_OK then
         Set_Error (Connection, "TLS connect: SPARKTLS initialization failed");
         Result := Frame_Error;
         return;
      end if;

      if Config.Verify_Peer then
         if Length (Config.CA_File) > 0 then
            Connection.Custom_Roots := new SPARKTLS.Trust_Store;
            Load_CA_Bundle
              (Connection.Custom_Roots.all, To_String (Config.CA_File), Load_OK);
            if not Load_OK then
               Cleanup_Resources (Connection);
               Set_Error
                 (Connection,
                  "TLS connect: failed to load CA file: " & To_String (Config.CA_File));
               Result := Frame_Error;
               return;
            end if;
            Trust := Connection.Custom_Roots.all'Access;
         else
            Ensure_System_Roots (Roots_OK);
            if not Roots_OK then
               Cleanup_Resources (Connection);
               Set_Error
                 (Connection, "TLS connect: failed to load system root certificates");
               Result := Frame_Error;
               return;
            end if;
            Trust := System_Roots_Cache'Access;
         end if;
      end if;

      if Length (Config.Certificate_File) > 0 then
         if Length (Config.Private_Key_File) = 0 then
            Cleanup_Resources (Connection);
            Set_Error
              (Connection, "TLS connect: client certificate set without private key");
            Result := Frame_Error;
            return;
         end if;

         Connection.Own_Identity := new SPARKTLS.Identity;
         SPARKTLS.Credentials.Load_Identity
           (Connection.Own_Identity.all,
            To_String (Config.Certificate_File),
            To_String (Config.Private_Key_File),
            Load_OK);
         if not Load_OK then
            Cleanup_Resources (Connection);
            Set_Error
              (Connection, "TLS connect: failed to load client certificate or key");
            Result := Frame_Error;
            return;
         end if;
         Local_Id := Connection.Own_Identity.all'Access;
      end if;

      Connect_TCP (Host, Port, Timeout_Ms, Connection.Sock, TCP_Err);
      if Connection.Sock = GNAT.Sockets.No_Socket then
         Cleanup_Resources (Connection);
         Set_Error (Connection, "TLS connect: " & To_String (TCP_Err));
         Result := Frame_Error;
         return;
      end if;

      Connection.TLS_Pool    := new SPARKTLS.Handshake_Pool (Size => 1);
      Connection.Client_Sess := new SPARKTLS.Client_Session;

      declare
         Cfg : constant SPARKTLS.Config :=
           (Server_Name          => SPARKTLS.To_Name (Host),
            Skip_Verify          => not Config.Verify_Peer,
            Skip_Hostname_Verify => not Config.Verify_Peer,
            Verify_Mode          => SPARKTLS.Mode_WebPKI,
            Algorithms           => SPARKTLS.Non_FIPS,
            Get_Time             => Current_UTC_Time'Access,
            Trust                => Trust,
            Local                => Local_Id,
            others               => <>);
      begin
         Connection.Client_Sess.all :=
           SPARKTLS.Client.Configure (Cfg, Connection.TLS_Pool.all);
      end;

      Run_Handshake_Loop (Connection, Timeout_Ms, HS_Res);
      if HS_Res /= Success then
         Cleanup_Resources (Connection);
         Result := HS_Res;
         return;
      end if;

      Connection.Current_State := Connected;
      Result := Success;

   exception
      when E : others =>
         Cleanup_Resources (Connection);
         Set_Error
           (Connection, "TLS connect: " & Ada.Exceptions.Exception_Message (E));
         Result := Frame_Error;
   end Connect;

   ----------------
   -- Disconnect --
   ----------------

   procedure Disconnect (Connection : in out TLS_Connection) is
      Send_OK : Boolean;
      Err     : Unbounded_String;
   begin
      if Connection.Current_State = Connected then
         if Connection.Client_Sess /= null
           and then SPARKTLS.State (Connection.Client_Sess.all) = SPARKTLS.Connected
         then
            begin
               SPARKTLS.Client.Close_Notify (Connection.Client_Sess.all);
               Drain_And_Send
                 (Connection, Clock + Milliseconds (1000), Send_OK, Err);  --  adalang-analyzer: ignore Dead_Store -- rationale: best-effort close_notify during disconnect
            exception
               when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort resource cleanup
            end;
         elsif Connection.Server_Sess /= null
           and then SPARKTLS.State (Connection.Server_Sess.all) = SPARKTLS.Connected
         then
            begin
               SPARKTLS.Server.Close_Notify (Connection.Server_Sess.all);
               Drain_And_Send
                 (Connection, Clock + Milliseconds (1000), Send_OK, Err);  --  adalang-analyzer: ignore Dead_Store -- rationale: best-effort close_notify during disconnect
            exception
               when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort resource cleanup
            end;
         end if;
      end if;

      Cleanup_Resources (Connection);
      Connection.Current_State := Disconnected;
   exception
      when others =>
         Cleanup_Resources (Connection);
         Connection.Current_State := Disconnected;
   end Disconnect;

   ------------
   -- Listen --
   ------------

   procedure Listen
     (Connection : in out TLS_Connection;
      Port       : Natural := Default_TLS_Port;
      Config     : TLS_Config;
      Result     : out Status)
   is
      Init_OK  : Boolean;
      Load_OK  : Boolean;
      Addr     : GNAT.Sockets.Sock_Addr_Type;
   begin
      Close_Server (Connection);
      Connection.Error_Message := Null_Unbounded_String;
      Connection.Server_Mode   := True;
      Connection.Verify_Peer   := Config.Verify_Peer;

      if Port < 1 or else Port > 65535 then
         Set_Error (Connection, "TLS listen: invalid port");
         Result := Invalid_Request;
         return;
      end if;

      if Length (Config.Certificate_File) = 0
        or else Length (Config.Private_Key_File) = 0
      then
         Set_Error
           (Connection, "TLS listen: certificate and private key files required");
         Result := Frame_Error;
         return;
      end if;

      --  Never fall back to public system root CAs for mTLS client authentication
      if Config.Verify_Peer and then Length (Config.CA_File) = 0 then
         Set_Error
           (Connection, "TLS listen: Verify_Peer requires explicit CA_File");
         Result := Frame_Error;
         return;
      end if;

      Ensure_TLS_Initialized (Init_OK);
      if not Init_OK then
         Set_Error (Connection, "TLS listen: SPARKTLS initialization failed");
         Result := Frame_Error;
         return;
      end if;

      Connection.Own_Identity := new SPARKTLS.Identity;
      SPARKTLS.Credentials.Load_Identity
        (Connection.Own_Identity.all,
         To_String (Config.Certificate_File),
         To_String (Config.Private_Key_File),
         Load_OK);
      if not Load_OK then
         Cleanup_Resources (Connection);
         Set_Error (Connection, "TLS listen: failed to load server certificate or key");
         Result := Frame_Error;
         return;
      end if;

      if Config.Verify_Peer then
         Connection.Custom_Roots := new SPARKTLS.Trust_Store;
         Load_CA_Bundle
           (Connection.Custom_Roots.all, To_String (Config.CA_File), Load_OK);
         if not Load_OK then
            Cleanup_Resources (Connection);
            Set_Error
              (Connection,
               "TLS listen: failed to load CA file: " & To_String (Config.CA_File));
            Result := Frame_Error;
            return;
         end if;
      end if;

      GNAT.Sockets.Create_Socket
        (Socket => Connection.Sock,
         Family => GNAT.Sockets.Family_Inet,
         Mode   => GNAT.Sockets.Socket_Stream);
      GNAT.Sockets.Set_Socket_Option
        (Socket => Connection.Sock,
         Level  => GNAT.Sockets.Socket_Level,
         Option => (Name => GNAT.Sockets.Reuse_Address, Enabled => True));

      Addr.Addr := GNAT.Sockets.Any_Inet_Addr;
      Addr.Port := GNAT.Sockets.Port_Type (Port);

      GNAT.Sockets.Bind_Socket (Connection.Sock, Addr);
      GNAT.Sockets.Listen_Socket (Connection.Sock, 16);

      Connection.Current_State := Listening;
      Result := Success;

   exception
      when E : GNAT.Sockets.Socket_Error =>
         Cleanup_Resources (Connection);
         Set_Error (Connection, "TLS listen: " & Ada.Exceptions.Exception_Message (E));
         Result := Frame_Error;
      when E : others =>
         Cleanup_Resources (Connection);
         Set_Error (Connection, "TLS listen: " & Ada.Exceptions.Exception_Message (E));
         Result := Frame_Error;
   end Listen;

   -----------------------
   -- Accept_Connection --
   -----------------------

   procedure Accept_Connection
     (Server     : TLS_Connection;
      Client     : in out TLS_Connection;
      Timeout_Ms : Natural := 0;
      Result     : out Status)
   is
      use type GNAT.Sockets.Error_Type;
      Peer_Addr    : GNAT.Sockets.Sock_Addr_Type;
      Trust        : SPARKTLS.Trust_Store_Access := null;
      Roots_OK     : Boolean;
      HS_Timeout   : constant Natural :=
        (if Timeout_Ms > 0 then Timeout_Ms else 5000);
      HS_Res       : Status;
      NB_Req       : GNAT.Sockets.Request_Type :=
        (Name => GNAT.Sockets.Non_Blocking_IO, Enabled => True);
      Blk_Req      : GNAT.Sockets.Request_Type :=
        (Name => GNAT.Sockets.Non_Blocking_IO, Enabled => False);
   begin
      Disconnect (Client);
      Client.Server_Mode   := True;
      Client.Verify_Peer   := Server.Verify_Peer;
      Client.Current_State := Disconnected;
      Client.Error_Message := Null_Unbounded_String;
      Client.Plain_Pos     := 1;
      Client.Plain_Len     := 0;

      if not Server.Server_Mode
        or else Server.Current_State /= Listening
        or else Server.Sock = GNAT.Sockets.No_Socket
        or else Server.Own_Identity = null
      then
         Set_Error (Client, "TLS accept: server is not listening");
         Result := Frame_Error;
         return;
      end if;

      if Timeout_Ms > 0 then
         declare
            Selector : GNAT.Sockets.Selector_Type;
            R_Set    : GNAT.Sockets.Socket_Set_Type;
            W_Set    : GNAT.Sockets.Socket_Set_Type;
            Sel_Stat : GNAT.Sockets.Selector_Status;
            Sel_Open : Boolean := False;
         begin
            GNAT.Sockets.Create_Selector (Selector);
            Sel_Open := True;
            GNAT.Sockets.Empty (R_Set);
            GNAT.Sockets.Empty (W_Set);
            GNAT.Sockets.Set (R_Set, Server.Sock);
            GNAT.Sockets.Check_Selector
              (Selector, R_Set, W_Set, Sel_Stat, Duration (Timeout_Ms) / 1000.0);
            GNAT.Sockets.Close_Selector (Selector);
            Sel_Open := False;

            if Sel_Stat = GNAT.Sockets.Expired then
               Result := Timeout;
               return;
            elsif Sel_Stat /= GNAT.Sockets.Completed
              or else not GNAT.Sockets.Is_Set (R_Set, Server.Sock)
            then
               Set_Error (Client, "TLS accept: selector error");
               Result := Frame_Error;
               return;
            end if;
         exception
            when others =>
               if Sel_Open then
                  begin
                     GNAT.Sockets.Close_Selector (Selector);
                  exception
                     when others => null;  --  adalang-analyzer: ignore Exception_Swallowed -- rationale: best-effort resource cleanup
                  end;
               end if;
               raise;
         end;

         --  Avoid TOCTOU hang between Check_Selector and Accept_Socket
         GNAT.Sockets.Control_Socket (Server.Sock, NB_Req);
         begin
            GNAT.Sockets.Accept_Socket (Server.Sock, Client.Sock, Peer_Addr);  --  adalang-analyzer: ignore Dead_Store -- rationale: peer address not needed
         exception
            when E : GNAT.Sockets.Socket_Error =>
               GNAT.Sockets.Control_Socket (Server.Sock, Blk_Req);
               if GNAT.Sockets.Resolve_Exception (E) =
                 GNAT.Sockets.Resource_Temporarily_Unavailable
               then
                  Result := Timeout;
                  return;
               end if;
               raise;
            when others =>
               GNAT.Sockets.Control_Socket (Server.Sock, Blk_Req);
               raise;
         end;
         GNAT.Sockets.Control_Socket (Server.Sock, Blk_Req);
         GNAT.Sockets.Control_Socket (Client.Sock, Blk_Req);
      else
         GNAT.Sockets.Accept_Socket (Server.Sock, Client.Sock, Peer_Addr);  --  adalang-analyzer: ignore Dead_Store -- rationale: peer address not needed
      end if;

      declare
         Sock_Timeout : constant Duration := Duration (HS_Timeout) / 1000.0;
      begin
         GNAT.Sockets.Set_Socket_Option
           (Socket => Client.Sock,
            Level  => GNAT.Sockets.Socket_Level,
            Option => (Name => GNAT.Sockets.Send_Timeout, Timeout => Sock_Timeout));
         GNAT.Sockets.Set_Socket_Option
           (Socket => Client.Sock,
            Level  => GNAT.Sockets.Socket_Level,
            Option => (Name => GNAT.Sockets.Receive_Timeout, Timeout => Sock_Timeout));
      end;

      --  Clone identity and trust store so Client remains independent of Server
      Client.Own_Identity := new SPARKTLS.Identity'(Server.Own_Identity.all);

      if Server.Verify_Peer then
         if Server.Custom_Roots /= null then
            Client.Custom_Roots := new SPARKTLS.Trust_Store'(Server.Custom_Roots.all);
            Trust := Client.Custom_Roots.all'Access;
         else
            Ensure_System_Roots (Roots_OK);
            if not Roots_OK then
               Cleanup_Resources (Client);
               Set_Error (Client, "TLS accept: system roots unavailable");
               Result := Frame_Error;
               return;
            end if;
            Trust := System_Roots_Cache'Access;
         end if;
      end if;

      Client.TLS_Pool    := new SPARKTLS.Handshake_Pool (Size => 1);
      Client.Server_Sess := new SPARKTLS.Server_Session;

      declare
         Cfg : constant SPARKTLS.Config :=
           (Local               => Client.Own_Identity.all'Access,
            Algorithms          => SPARKTLS.Non_FIPS,
            Verify_Mode         => SPARKTLS.Mode_WebPKI,
            Request_Client_Cert => Server.Verify_Peer,
            Require_Client_Cert => Server.Verify_Peer,
            Trust               => Trust,
            Get_Time            => Current_UTC_Time'Access,
            others              => <>);
      begin
         Client.Server_Sess.all :=
           SPARKTLS.Server.Configure (Cfg, Client.TLS_Pool.all);
      end;

      Run_Handshake_Loop (Client, HS_Timeout, HS_Res);
      if HS_Res /= Success then
         Cleanup_Resources (Client);
         Result := HS_Res;
         return;
      end if;

      Client.Current_State := Connected;
      Result := Success;

   exception
      when E : GNAT.Sockets.Socket_Error =>
         Cleanup_Resources (Client);
         Set_Error (Client, "TLS accept: " & Ada.Exceptions.Exception_Message (E));
         Result := Frame_Error;
      when E : others =>
         Cleanup_Resources (Client);
         Set_Error (Client, "TLS accept: " & Ada.Exceptions.Exception_Message (E));
         Result := Frame_Error;
   end Accept_Connection;

   ------------------
   -- Close_Server --
   ------------------

   procedure Close_Server (Connection : in out TLS_Connection) is
   begin
      Cleanup_Resources (Connection);
      Connection.Server_Mode   := False;
      Connection.Current_State := Disconnected;
   exception
      when others =>
         Cleanup_Resources (Connection);
         Connection.Server_Mode   := False;
         Connection.Current_State := Disconnected;
   end Close_Server;

   ----------------
   -- Send_Frame --
   ----------------

   procedure Send_Frame
     (Connection : in out TLS_Connection;
      Frame      : Byte_Array;
      Result     : out Status)
   is
      Max_Chunk     : constant := 16384;
      Send_Deadline : constant Time := Clock + Milliseconds (5000);
      Pos           : Natural := Frame'First;
      Stall_Count   : Natural := 0;
      Send_OK       : Boolean;
      Err           : Unbounded_String;
   begin
      if Connection.Current_State /= Connected then
         Result := Frame_Error;
         return;
      end if;

      if Frame'Length = 0 then
         Result := Success;
         return;
      end if;

      while Pos <= Frame'Last loop
         if Active_Session_State (Connection) /= SPARKTLS.Connected then
            Set_Error (Connection, "TLS session is not connected");
            Result := Frame_Error;
            return;
         end if;

         declare
            Chunk_Len : constant Natural :=
              Natural'Min (Max_Chunk, Frame'Last - Pos + 1);
            Plain     : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Chunk_Len) - 1);
            Written   : SPARKNaCl.N32 := 0;
         begin
            for K in 0 .. Chunk_Len - 1 loop
               Plain (SPARKNaCl.N32 (K)) := SPARKNaCl.Byte (Frame (Pos + K));
            end loop;

            if Connection.Client_Sess /= null then
               if SPARKTLS.Write_Limit_Reached (Connection.Client_Sess.all) then
                  Set_Error (Connection, "TLS record write limit reached");
                  Result := Frame_Error;
                  return;
               end if;
               SPARKTLS.Write_Plaintext (Connection.Client_Sess.all, Plain, Written);
            elsif Connection.Server_Sess /= null then
               if SPARKTLS.Write_Limit_Reached (Connection.Server_Sess.all) then
                  Set_Error (Connection, "TLS record write limit reached");
                  Result := Frame_Error;
                  return;
               end if;
               SPARKTLS.Write_Plaintext (Connection.Server_Sess.all, Plain, Written);
            else
               Set_Error (Connection, "TLS session missing");
               Result := Frame_Error;
               return;
            end if;

            Drain_And_Send (Connection, Send_Deadline, Send_OK, Err);
            if not Send_OK then
               Set_Error (Connection, To_String (Err));
               Result := Frame_Error;
               return;
            end if;

            if Written = 0 then
               Stall_Count := Stall_Count + 1;
               if Stall_Count > 4 then
                  Set_Error (Connection, "TLS Write_Plaintext stalled");
                  Result := Frame_Error;
                  return;
               end if;
            else
               Stall_Count := 0;
               Pos := Pos + Natural (Written);
            end if;
         end;
      end loop;

      Result := Success;

   exception
      when E : others =>
         Set_Error (Connection, "TLS send: " & Ada.Exceptions.Exception_Message (E));
         Result := Frame_Error;
   end Send_Frame;

   -------------------
   -- Receive_Frame --
   -------------------

   procedure Receive_Frame
     (Connection : in out TLS_Connection;
      Frame      : out Byte_Array;
      Length     : out Natural;
      Timeout_Ms : Natural := 1000;
      Result     : out Status)
   is
      Deadline : constant Time := Clock + Milliseconds (Timeout_Ms);
      MBAP_Len : Natural;
      Total    : Natural;
      IO_Res   : Status;
   begin
      Length := 0;
      Frame  := [others => 0];

      if Connection.Current_State /= Connected then
         Result := Frame_Error;
         return;
      end if;

      if Frame'Length < 8 then
         Result := Buffer_Too_Small;
         return;
      end if;

      --  Ensure full 7-byte MBAP header is buffered without consuming it
      Ensure_Plain_Bytes (Connection, 7, Deadline, IO_Res);
      if IO_Res /= Success then
         Result := IO_Res;
         return;
      end if;

      --  Validate MBAP Protocol ID (bytes 2..3 must be 0x0000)
      if Connection.Plain_Buf (Connection.Plain_Pos + 2) /= 0
        or else Connection.Plain_Buf (Connection.Plain_Pos + 3) /= 0
      then
         Set_Error (Connection, "Invalid MBAP protocol ID");
         Result := Frame_Error;
         return;
      end if;

      --  Extract length from MBAP header (bytes 4..5, big-endian)
      MBAP_Len :=
        Natural (Connection.Plain_Buf (Connection.Plain_Pos + 4)) * 256
        + Natural (Connection.Plain_Buf (Connection.Plain_Pos + 5));
      if MBAP_Len < 2 or else MBAP_Len > 254 then
         Set_Error (Connection, "Invalid MBAP length");
         Result := Frame_Error;
         return;
      end if;

      Total := 6 + MBAP_Len;
      if Frame'Length < Total then
         --  Do NOT poison state or consume bytes; caller may retry with larger buffer
         Result := Buffer_Too_Small;
         return;
      end if;

      Ensure_Plain_Bytes (Connection, Total, Deadline, IO_Res);
      if IO_Res /= Success then
         Result := IO_Res;
         return;
      end if;

      Frame (Frame'First .. Frame'First + Total - 1) :=
        Connection.Plain_Buf (Connection.Plain_Pos .. Connection.Plain_Pos + Total - 1);
      Connection.Plain_Pos := Connection.Plain_Pos + Total;
      if Connection.Plain_Pos > Connection.Plain_Len then
         Connection.Plain_Pos := 1;
         Connection.Plain_Len := 0;
      end if;

      Length := Total;
      Result := Success;

   exception
      when E : others =>
         Set_Error (Connection, "TLS receive: " & Ada.Exceptions.Exception_Message (E));
         Result := Frame_Error;
   end Receive_Frame;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Connection : in out TLS_Connection) is
   begin
      if Connection.Server_Mode and then Connection.Client_Sess = null
        and then Connection.Server_Sess = null
      then
         Close_Server (Connection);
      else
         Disconnect (Connection);
      end if;
   end Finalize;

end Ada_Modbus.Transport.TLS;
