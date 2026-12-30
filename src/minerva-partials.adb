package body Minerva.Partials is

   type Local_Instance is new Instance with
      record
         Index : Tagatha.Local_Index;
      end record;

   overriding procedure Push
     (This : Local_Instance;
      Code : in out Tagatha.Code.Instance'Class);

   overriding procedure Pop
     (This : Local_Instance;
      Code : in out Tagatha.Code.Instance'Class);

   type Address_Instance is new Instance with
      record
         Is_Static : Boolean;
         Address   : Tagatha.Word_64;
         Index     : Tagatha.Local_Index;
      end record;

   overriding procedure Push
     (This : Address_Instance;
      Code : in out Tagatha.Code.Instance'Class);

   overriding procedure Pop
     (This : Address_Instance;
      Code : in out Tagatha.Code.Instance'Class);

   procedure Push_Address
     (This : Address_Instance'Class;
      Code : in out Tagatha.Code.Instance'Class);

   type Argument_Instance is new Instance with
      record
         Index : Tagatha.Argument_Index;
      end record;

   overriding procedure Push
     (This : Argument_Instance;
      Code : in out Tagatha.Code.Instance'Class);

   overriding procedure Pop
     (This : Argument_Instance;
      Code : in out Tagatha.Code.Instance'Class);

   type Constant_Integral_Instance is new Instance with
      record
         Value : Tagatha.Word_64;
      end record;

   overriding procedure Push
     (This : Constant_Integral_Instance;
      Code : in out Tagatha.Code.Instance'Class);

   overriding procedure Pop
     (This : Constant_Integral_Instance;
      Code : in out Tagatha.Code.Instance'Class);

   type Constant_Floating_Point_Instance is new Instance with
      record
         Value : Tagatha.Floating_Point_Constant;
      end record;

   overriding procedure Push
     (This : Constant_Floating_Point_Instance;
      Code : in out Tagatha.Code.Instance'Class);

   overriding procedure Pop
     (This : Constant_Floating_Point_Instance;
      Code : in out Tagatha.Code.Instance'Class);

   ----------------
   -- Add_Offset --
   ----------------

   function Add_Offset
     (This    : Instance;
      Words   : Natural;
      Content : Tagatha.Operand_Content)
      return Reference
   is
      This_Class : Instance'Class renames Instance'Class (This);
      Result     : Instance'Class := This_Class;
   begin
      Result.Offset := Result.Offset + Words;
      Result.Content := Content;
      return new Instance'Class'(Result);
   end Add_Offset;

   --------------
   -- Argument --
   --------------

   function Argument
     (Index : Tagatha.Argument_Index)
      return Reference
   is
   begin
      return new Argument_Instance'(Index => Index, others => <>);
   end Argument;

   --------------------
   -- Constant_Value --
   --------------------

   function Constant_Value
     (Value : Tagatha.Word_64)
      return Reference
   is
   begin
      return new Constant_Integral_Instance'(Value => Value, others => <>);
   end Constant_Value;

   --------------------
   -- Constant_Value --
   --------------------

   function Constant_Value
     (Value : Tagatha.Floating_Point_Constant)
      return Reference
   is
   begin
      return new Constant_Floating_Point_Instance'
        (Value => Value, others => <>);
   end Constant_Value;

   -----------
   -- Local --
   -----------

   function Local
     (Index : Tagatha.Local_Index)
      return Reference
   is
   begin
      return new Local_Instance'(Index => Index, others => <>);
   end Local;

   ---------
   -- Pop --
   ---------

   overriding procedure Pop
     (This : Argument_Instance;
      Code : in out Tagatha.Code.Instance'Class)
   is
      use Tagatha;
   begin
      Code.Pop_Argument
        (This.Index + Argument_Count (This.Offset), This.Content);
   end Pop;

   ---------
   -- Pop --
   ---------

   overriding procedure Pop
     (This : Constant_Integral_Instance;
      Code : in out Tagatha.Code.Instance'Class)
   is
   begin
      raise Constraint_Error with
        "cannot pop constant integers";
   end Pop;

   ---------
   -- Pop --
   ---------

   overriding procedure Pop
     (This : Constant_Floating_Point_Instance;
      Code : in out Tagatha.Code.Instance'Class)
   is
   begin
      raise Constraint_Error with
        "cannot pop constant floating points";
   end Pop;

   ---------
   -- Pop --
   ---------

   overriding procedure Pop
     (This : Local_Instance;
      Code : in out Tagatha.Code.Instance'Class)
   is
      use Tagatha;
   begin
      --  The index is that of the last word, which has the lowest address
      Code.Pop_Local
        (This.Index - Local_Count (This.Offset), This.Content);
   end Pop;

   -------------
   -- Pointer --
   -------------

   function Pointer
     (Index : Tagatha.Local_Index)
      return Reference
   is
   begin
      return new Address_Instance'
        (Is_Static => False, Address => 0, Index => Index, others => <>);
   end Pointer;

   ---------
   -- Pop --
   ---------

   overriding procedure Pop
     (This : Address_Instance;
      Code : in out Tagatha.Code.Instance'Class)
   is
   begin
      This.Push_Address (Code);
      Code.Pop_Indirect (This.Content, Tagatha.Int_32 (This.Offset));
   end Pop;

   ----------
   -- Push --
   ----------

   overriding procedure Push
     (This : Address_Instance;
      Code : in out Tagatha.Code.Instance'Class)
   is
   begin
      This.Push_Address (Code);
      Code.Dereference (This.Content, Tagatha.Int_32 (This.Offset));
   end Push;

   ----------
   -- Push --
   ----------

   overriding procedure Push
     (This : Argument_Instance;
      Code : in out Tagatha.Code.Instance'Class)
   is
      use Tagatha;
   begin
      Code.Push_Argument
        (This.Index + Argument_Count (This.Offset), This.Content);
   end Push;

   ----------
   -- Push --
   ----------

   overriding procedure Push
     (This : Constant_Integral_Instance;
      Code : in out Tagatha.Code.Instance'Class)
   is
   begin
      Code.Push_Constant (This.Value);
   end Push;

   ----------
   -- Push --
   ----------

   overriding procedure Push
     (This : Constant_Floating_Point_Instance;
      Code : in out Tagatha.Code.Instance'Class)
   is
   begin
      Code.Push_Constant (This.Value);
   end Push;

   ----------
   -- Push --
   ----------

   overriding procedure Push
     (This : Local_Instance;
      Code : in out Tagatha.Code.Instance'Class)
   is
      use Tagatha;
   begin
      Code.Push_Local
        (This.Index - Local_Count (This.Offset), This.Content);
   end Push;

   ------------------
   -- Push_Address --
   ------------------

   procedure Push_Address
     (This : Address_Instance'Class;
      Code : in out Tagatha.Code.Instance'Class)
   is
   begin
      if This.Is_Static then
         Code.Push_Constant (This.Address);
      else
         Code.Push_Local (This.Index);
      end if;
   end Push_Address;

   --------------------
   -- Static_Address --
   --------------------

   function Static_Address
     (Address : Tagatha.Word_64)
      return Reference
   is
   begin
      return new Address_Instance'
        (Is_Static => True, Address => Address, Index => 1, others => <>);
   end Static_Address;

end Minerva.Partials;
