with Template;

procedure Main with SPARK_Mode => On is
   procedure First is new Template;
   procedure Second is new Template;
begin
   goto Done;
   <<Done>>
   null;
end Main;
