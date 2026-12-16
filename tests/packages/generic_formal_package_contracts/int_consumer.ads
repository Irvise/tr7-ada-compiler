with Consumer;
with Int_Provider;
with Int_Signature;
package Int_Consumer is new Consumer
  (P => Int_Provider, S => Int_Signature);
