with Ada.Text_IO; use Ada.Text_IO;
with Ada.Directories;
with Ada.Directories.Hierarchical_File_Names;

procedure Directories_Names is
   package ADH renames Ada.Directories.Hierarchical_File_Names;
   use type Ada.Directories.Name_Case_Kind;
   Full : constant String := ADH.Compose ("/tmp", "dir/file.txt");
begin
   Put_Line (Boolean'Image (ADH.Is_Simple_Name ("file.txt")));
   Put_Line (Boolean'Image (ADH.Is_Simple_Name (".")));
   Put_Line (Boolean'Image (ADH.Is_Root_Directory_Name ("/")));
   Put_Line (Boolean'Image (ADH.Is_Parent_Directory_Name ("..")));
   Put_Line (Boolean'Image (ADH.Is_Current_Directory_Name (".")));
   Put_Line (Boolean'Image (ADH.Is_Full_Name ("/tmp/file")));
   Put_Line (Boolean'Image (ADH.Is_Relative_Name ("dir/file")));
   Put_Line (Full);
   Put_Line (ADH.Simple_Name (Full));
   Put_Line (ADH.Containing_Directory (Full));
   Put_Line (ADH.Initial_Directory (Full));
   Put_Line (ADH.Relative_Name (Full));
   Put_Line (ADH.Compose (ADH.Initial_Directory (Full), ADH.Relative_Name (Full)));
   Put_Line (ADH.Compose ("..", "dir/file"));
   Put_Line (Boolean'Image (ADH.Compose ("/tmp", "dir/file") = Full));
   Put_Line (Boolean'Image
     (Ada.Directories.Full_Name ("x") =
      ADH.Compose (Ada.Directories.Current_Directory, "x")));
   Put_Line (Boolean'Image
     (Ada.Directories.Name_Case_Equivalence (Ada.Directories.Current_Directory) =
      Ada.Directories.Case_Sensitive));
end Directories_Names;
