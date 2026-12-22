with System;

package ImpDef is
   Char_Bits : constant := 8;
   Validating_Annex_C : constant Boolean := True;
   Validating_Annex_D : constant Boolean := True;
   Validating_Annex_E : constant Boolean := True;
   Validating_Annex_F : constant Boolean := True;
   Validating_Annex_G : constant Boolean := True;
   Validating_Annex_H : constant Boolean := True;
   Minimum_Task_Switch : constant Duration := 0.010;
   Switch_To_New_Task : constant Duration := 0.010;
   Clear_Ready_Queue : constant Duration := 0.1;
   Delay_For_Time_Past : constant Duration := 0.001;
   Time_Dependent_Reset : constant Duration := 0.001;
   Directory_To_Create : constant String := "TESTDIR";
   Parent_Directory_Name : constant String := "..";
   Current_Directory_Name : constant String := ".";
   Existing_Environment_Variable_To_Read : constant String := "PATH";
   Unused_Environment_Variable_To_Modify : constant String := "ACATSVAR";
   function Equivalent_File_Names (Left, Right : String) return Boolean;
end ImpDef;
