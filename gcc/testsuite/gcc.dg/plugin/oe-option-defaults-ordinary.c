/* { dg-do compile { target { aarch64*-*-linux* x86_64-*-linux* } } } */
/* { dg-options "-O0 -fpatchable-function-entry=0 -fplugin-arg-oe_option_defaults_plugin-ipa-on" } */

int value;
