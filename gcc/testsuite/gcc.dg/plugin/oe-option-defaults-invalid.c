/* { dg-do compile } */
/* { dg-options "-O2 -fno-ipa-ra -fplugin-arg-oe_option_defaults_plugin-invalid" } */
/* { dg-error "rejected native optimization default for .-fipa-ra." "" { target *-*-* } 0 } */

int value;
