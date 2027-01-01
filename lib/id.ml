type t = {
  vendor_name: string;
  product_code: string;
  major_minor_revision: string;
  vendor_url: string option;
  product_name: string option;
  model_name: string option;
  user_application_name: string option;
  reserved: bytes;
  private_objects: bytes;
}

(* TODO test on a SoftPLC, download some dumps? *)
