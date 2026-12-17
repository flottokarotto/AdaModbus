package body SPARKTLS with
   SPARK_Mode => On
is

   function Alert_Wire_Value (A : Alert_Code) return Byte is
   begin
      case A is
         when Alert_None                  => return 0;
         when Alert_Close_Notify          => return 0;
         when Alert_Unexpected_Message    => return 10;
         when Alert_Bad_Record_Mac        => return 20;
         when Alert_Record_Overflow       => return 22;
         when Alert_Handshake_Failure     => return 40;
         when Alert_Bad_Certificate       => return 42;
         when Alert_Certificate_Expired   => return 45;
         when Alert_Certificate_Unknown   => return 46;
         when Alert_Illegal_Parameter     => return 47;
         when Alert_Unknown_CA            => return 48;
         when Alert_Decode_Error          => return 50;
         when Alert_Decrypt_Error         => return 51;
         when Alert_Protocol_Version      => return 70;
         when Alert_Internal_Error        => return 80;
         when Alert_Missing_Extension     => return 109;
         when Alert_Unsupported_Extension => return 110;
         when Alert_Certificate_Required  => return 116;
      end case;
   end Alert_Wire_Value;

   function Alert_From_Wire (B : Byte) return Alert_Code is
   begin
      case B is
         when 0   => return Alert_Close_Notify;
         when 10  => return Alert_Unexpected_Message;
         when 20  => return Alert_Bad_Record_Mac;
         when 22  => return Alert_Record_Overflow;
         when 40  => return Alert_Handshake_Failure;
         when 42  => return Alert_Bad_Certificate;
         when 45  => return Alert_Certificate_Expired;
         when 46  => return Alert_Certificate_Unknown;
         when 47  => return Alert_Illegal_Parameter;
         when 48  => return Alert_Unknown_CA;
         when 50  => return Alert_Decode_Error;
         when 51  => return Alert_Decrypt_Error;
         when 70  => return Alert_Protocol_Version;
         when 80  => return Alert_Internal_Error;
         when 109 => return Alert_Missing_Extension;
         when 110 => return Alert_Unsupported_Extension;
         when 116 => return Alert_Certificate_Required;
         when others => return Alert_Handshake_Failure;
      end case;
   end Alert_From_Wire;

   procedure Set_Hostname (H : out Hostname_Type; Name : String) is
   begin
      H.Data := (others => 0);
      if Name'First <= Name'Last then
         H.Len := N32 (Name'Last - Name'First) + 1;
         for I in Name'Range loop
            H.Data (N32 (I - Name'First)) := Byte (Character'Pos (Name (I)));
         end loop;
      else
         H.Len := 0;
      end if;
   end Set_Hostname;

   procedure Set_ALPN (A : out ALPN_Type; Proto : String) is
   begin
      A.Data := (others => 0);
      A.Len  := N32 (Proto'Length);
      for I in Proto'Range loop
         A.Data (N32 (I - Proto'First)) := Byte (Character'Pos (Proto (I)));
      end loop;
   end Set_ALPN;

end SPARKTLS;
