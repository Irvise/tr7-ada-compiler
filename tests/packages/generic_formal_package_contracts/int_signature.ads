with Int_Provider;
with Signature;
package Int_Signature is new Signature
  (T => Integer,
   Identity => Int_Provider.Identity,
   Combine => Int_Provider.Add);
