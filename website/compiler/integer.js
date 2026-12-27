//Provides: caml_int_of_string
//Requires: caml_jsbytes_of_string, caml_failwith
const caml_int_of_string = (written) => {
  const text = caml_jsbytes_of_string(written);
  return /^(-?\d+|0x[\da-f]+)$/i.test(text) ? Number(text) : caml_failwith("int_of_string");
};
