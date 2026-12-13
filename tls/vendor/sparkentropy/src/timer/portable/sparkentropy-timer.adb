--  Portable Linux/POSIX timer implementation (e.g. x86_64, aarch64,
--  32-bit ARM / Raspberry Pi OS) using pure Ada (Ada.Real_Time.Clock).

with Ada.Real_Time; use Ada.Real_Time;

package body SPARKEntropy.Timer with
   SPARK_Mode => Off
is

   function Read_Timestamp return U64 is
      SC : Seconds_Count;
      TS : Time_Span;
   begin
      Split (Clock, SC, TS);
      return U64 (SC) * 1_000_000_000 + U64 (TS / Nanoseconds (1));
   end Read_Timestamp;

end SPARKEntropy.Timer;
