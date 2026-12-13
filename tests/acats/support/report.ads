package Report is
   procedure Test (Name : String; Descr : String);
   procedure Failed (Descr : String);
   procedure Not_Applicable (Descr : String);
   procedure Comment (Descr : String);
   procedure Special_Action (Descr : String);
   procedure Result;
end Report;
