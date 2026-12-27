# Use the same AnyVM runner as the OpenBSD qualification action.
{ fetchurl }:

fetchurl {
  name = "anyvm-0.7.4.py";
  url = "https://raw.githubusercontent.com/anyvm-org/anyvm/17672c1d858f4de28905b44b28e901df0133ee5e/anyvm.py";
  hash = "sha256-oUcbMjjzZ+ELkqR8tCou6GiDXZShNsD6mgLe5BW02wM=";
}
