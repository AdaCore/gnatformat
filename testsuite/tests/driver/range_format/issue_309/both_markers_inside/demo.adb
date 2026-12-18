package body Demo is
   type Direction is (A, B, C, D);
   type Vec2 is array (1 .. 2) of Integer;

   function To_Vec (Dir : Direction) return Vec2 is
   begin
      --!format off
      return
         (case Dir is
            when A => (-1,  0),
            when B =>    (-1,  1),
            when C => ( 0, -1),
            when D => ( 1, -1)
         );
      --!format on
        A.Print;
          C_Print;
   end To_Vec;
end Demo;
