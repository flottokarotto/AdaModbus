--  Ada_Modbus.Transport.LwIP - Implementation
--  Copyright (c) 2026 Florian Fischer
--  SPDX-License-Identifier: MIT

package body Ada_Modbus.Transport.LwIP is

   -------------
   -- Connect --
   -------------

   procedure Connect
     (Conn    : in out TCP_Connection;
      IP_Addr : Unsigned_32;
      Port    : Unsigned_16;
      Result  : out Status)
   is
      Sock : int;
      Addr : aliased Sockaddr_In;
      Ret  : int;
   begin
      if Conn.Socket /= Invalid_Socket then
         Disconnect (Conn);
      end if;

      --  Create socket
      Sock := LWIP_Socket (AF_INET, SOCK_STREAM, IPPROTO_TCP);
      if Sock < 0 then
         Conn.State := Error;
         Result := Frame_Error;
         return;
      end if;

      Conn.Socket := Socket_Handle (Sock);

      --  Setup address
      Addr.Sin_Len    := 16;
      Addr.Sin_Family := Unsigned_8 (AF_INET);
      Addr.Sin_Port   := LWIP_Htons (Port);
      Addr.Sin_Addr   := IP_Addr;  --  Already in network byte order

      --  Connect
      Ret := LWIP_Connect (Sock, Addr'Access, Sockaddr_In'Size / 8);
      if Ret < 0 then
         Disconnect (Conn);
         Result := Frame_Error;
         return;
      end if;

      Conn.State := Connected;
      Result := Success;
   end Connect;

   ----------------
   -- Disconnect --
   ----------------

   procedure Disconnect (Conn : in out TCP_Connection) is
      Ret : int;
      pragma Unreferenced (Ret);
   begin
      if Conn.Socket /= Invalid_Socket then
         Ret := LWIP_Close (int (Conn.Socket));
         Conn.Socket := Invalid_Socket;
      end if;
      Conn.State := Disconnected;
   end Disconnect;

   ------------
   -- Listen --
   ------------

   procedure Listen
     (Conn   : in out TCP_Connection;
      Port   : Unsigned_16;
      Result : out Status)
   is
      Sock  : int;
      Addr  : aliased Sockaddr_In;
      Reuse : aliased int := 1;
      Ret   : int;
   begin
      if Conn.Socket /= Invalid_Socket then
         Disconnect (Conn);
      end if;

      --  Create socket
      Sock := LWIP_Socket (AF_INET, SOCK_STREAM, IPPROTO_TCP);
      if Sock < 0 then
         Conn.State := Error;
         Result := Frame_Error;
         return;
      end if;

      Conn.Socket := Socket_Handle (Sock);

      declare
         Opt_Ret : constant int := LWIP_Setsockopt
           (Sock, SOL_SOCKET, SO_REUSEADDR, Reuse'Address, int'Size / 8);
         pragma Unreferenced (Opt_Ret);
      begin
         null;
      end;

      --  Bind to port
      Addr.Sin_Len    := 16;
      Addr.Sin_Family := Unsigned_8 (AF_INET);
      Addr.Sin_Port   := LWIP_Htons (Port);
      Addr.Sin_Addr   := 0;  --  INADDR_ANY

      Ret := LWIP_Bind (Sock, Addr'Access, Sockaddr_In'Size / 8);
      if Ret < 0 then
         Disconnect (Conn);
         Result := Frame_Error;
         return;
      end if;

      --  Start listening (backlog = 1 for embedded)
      Ret := LWIP_Listen (Sock, 1);
      if Ret < 0 then
         Disconnect (Conn);
         Result := Frame_Error;
         return;
      end if;

      Conn.State := Listening;
      Result := Success;
   end Listen;

   -----------------------
   -- Accept_Connection --
   -----------------------

   procedure Accept_Connection
     (Server : TCP_Connection;
      Client : out TCP_Connection;
      Result : out Status)
   is
      Client_Sock : int;
      Client_Addr : aliased Sockaddr_In;
      Addr_Len    : aliased int := Sockaddr_In'Size / 8;
   begin
      Client.Socket := Invalid_Socket;
      Client.State := Disconnected;

      if Server.Socket = Invalid_Socket or else Server.State /= Listening then
         Result := Frame_Error;
         return;
      end if;

      Client_Sock := LWIP_Accept
        (int (Server.Socket), Client_Addr'Access, Addr_Len'Access);

      if Client_Sock < 0 then
         Result := Frame_Error;
         return;
      end if;

      Client.Socket := Socket_Handle (Client_Sock);
      Client.State := Connected;
      Result := Success;
   end Accept_Connection;

   ----------
   -- Send --
   ----------

   function Send
     (Conn : in out TCP_Connection;
      Data : Byte_Array) return Natural
   is
      Total : Natural := 0;
      Sent  : int;
   begin
      if Conn.Socket = Invalid_Socket
        or else Conn.State /= Connected
        or else Data'Length = 0
      then
         return 0;
      end if;

      while Total < Data'Length loop
         Sent := LWIP_Send
           (int (Conn.Socket),
            Data (Data'First + Total)'Address,
            size_t (Data'Length - Total),
            0);

         if Sent <= 0 then
            Disconnect (Conn);
            return Total;
         end if;

         Total := Total + Natural (Sent);
      end loop;

      return Total;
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
      Timeout  : aliased Timeval;
      Ret      : int;
      Received : int;
      Len      : size_t;
      Flags    : int := 0;
      Err_Val  : aliased int := 0;
      Err_Len  : aliased int := int'Size / 8;
   begin
      Buffer := [others => 0];

      if Conn.Socket = Invalid_Socket
        or else Conn.State /= Connected
        or else Max_Length = 0
        or else Buffer'Length = 0
      then
         return 0;
      end if;

      if Timeout_Ms = 0 then
         Flags := MSG_DONTWAIT;
      else
         Timeout.Tv_Sec  := long (Timeout_Ms / 1000);
         Timeout.Tv_Usec := long ((Timeout_Ms mod 1000) * 1000);

         Ret := LWIP_Setsockopt
           (int (Conn.Socket),
            SOL_SOCKET,
            SO_RCVTIMEO,
            Timeout'Address,
            Timeval'Size / 8);

         if Ret < 0 then
            Disconnect (Conn);
            return 0;
         end if;
      end if;

      Len := size_t (Natural'Min (Max_Length, Buffer'Length));
      Received := LWIP_Recv
        (int (Conn.Socket),
         Buffer (Buffer'First)'Address,
         Len,
         Flags);

      if Received = 0 then
         --  Peer closed connection
         Disconnect (Conn);
         return 0;
      elsif Received < 0 then
         --  Distinguish timeout / transient error from fatal socket error
         Ret := LWIP_Getsockopt
           (int (Conn.Socket),
            SOL_SOCKET,
            SO_ERROR,
            Err_Val'Address,
            Err_Len'Access);
         if Ret = 0
           and then (Err_Val = 0
                     or else Err_Val = EAGAIN
                     or else Err_Val = EINTR
                     or else Err_Val = ETIMEDOUT)
         then
            return 0;
         end if;
         Disconnect (Conn);
         return 0;
      end if;

      return Natural (Received);
   end Receive;

   ------------------
   -- Make_IP_Addr --
   ------------------

   function Make_IP_Addr (A, B, C, D : Unsigned_8) return Unsigned_32 is
      Host_Order : constant Unsigned_32 :=
        Shift_Left (Unsigned_32 (A), 24)
        or Shift_Left (Unsigned_32 (B), 16)
        or Shift_Left (Unsigned_32 (C), 8)
        or Unsigned_32 (D);
   begin
      return LWIP_Htonl (Host_Order);
   end Make_IP_Addr;

end Ada_Modbus.Transport.LwIP;
