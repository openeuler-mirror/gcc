/* { dg-do compile { target { aarch64*-*-linux* x86_64-*-linux* } } } */
/* { dg-options "-O2 -fpatchable-function-entry=2 -fplugin-arg-oe_option_defaults_plugin-ipa-off" } */

int value;
