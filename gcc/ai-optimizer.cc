/* Lightweight AI Inference Framework.
   Copyright (C) 2024-2024 Free Software Foundation, Inc.
This file is part of GCC.
GCC is free software; you can redistribute it and/or modify it under
the terms of the GNU General Public License as published by the Free
Software Foundation; either version 3, or (at your option) any later
version.
GCC is distributed in the hope that it will be useful, but WITHOUT ANY
WARRANTY; without even the implied warranty of MERCHANTABILITY or
FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
for more details.

You should have received a copy of the GNU General Public License
along with GCC; see the file COPYING3.  If not see
<http://www.gnu.org/licenses/>.  */

#include <unistd.h>
#include <math.h>
#include <cstring>
#include <cstdio>
#include <cstdlib>
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <cassert>
#include "config.h"
#include "system.h"
#include "ai4c-infer.h"

#define M_OPTION_SIZE  11
#define M_MODE_SIZE  6
#define NATIVE_TUNE_SIZE  128
#define CATS_STRINGS_COL  65

/* optimizer.fdata comes in two formats.  A file that starts with
   FDATA_MAGIC is format FDATA_VERSION: a header line with the version,
   a line with the dimensions "n_hw n_slots cats_row cats1_row hidden",
   and a line with the FNV-1a 32-bit hash of the body (8 hex digits).
   The body follows the newline that ends the hash line.  A file without
   the magic is the original headerless format, whose dimensions are the
   LEGACY_* values.  The body encoding is the same in both formats.  */
#define FDATA_MAGIC "AI4CFDATA"
#define FDATA_VERSION 2
#define LEGACY_CATS_STRINGS_ROW  35
#define LEGACY_CATS_STRINGS1_ROW  10
#define LEGACY_HIDDEN  10
#define FDATA_MAX_CATS_ROW  65536
#define FDATA_MAX_HIDDEN  1024

typedef char cats_string[CATS_STRINGS_COL];

/* Parameters of the ONNX model, read from optimizer.fdata.  */
struct optimizer_model
{
  int cats_row;			/* Vocabulary of in_options[1..10].  */
  int cats1_row;		/* Vocabulary of in_options[0].  */
  int hidden;			/* Width of the hidden layer.  */
  int k;			/* Width of the input vector.  */
  cats_string *cats_strings;
  cats_string *cats_strings1;
  float offset[M_MODE_SIZE];
  float scale[M_MODE_SIZE];
  float unity;
  float *coefficient;		/* k x hidden, row-major.  */
  float *coefficient1;		/* hidden x 1.  */
  float *intercepts;		/* hidden.  */
  float intercepts1;
};

/* Return an integer that represents the comparison result of the
   two strings.  */

static int
compare_strings (const void *a, const void *b)
{
  const char *str_a = *(const char **)a;
  const char *str_b = *(const char **)b;

  int len = strlen (str_a) < strlen (str_b) ? strlen (str_a) : strlen (str_b);
  for (int i = 0; i < len; i++)
    {
      char c1 = str_a[i];
      char c2 = str_b[i];
      if (ISUPPER (c1) && !ISUPPER (c2))
	return 0;
      else if (!ISUPPER (c1) && ISUPPER (c2))
	return 1;
      else if (c1 != c2)
	return c1 < c2;
    }
  return strlen (str_a) > strlen (str_b);
}

/* Store in RESULT, a buffer of SIZE bytes, the prefix of STR up to and
   including the first underscore ('_'), or all of STR if it has none.
   The copy is truncated to SIZE - 1 bytes.  */

static void
truncate_prefix (const char *str, char *result, size_t size)
{
  const char *underscore_pos = strchr (str, '_');
  size_t len = (underscore_pos != NULL
		? (size_t) (underscore_pos - str) + 1 : strlen (str));
  if (len > size - 1)
    len = size - 1;
  memcpy (result, str, len);
  result[len] = '\0';
}


static void
preprocess (int argc1, const char **argv1, const char *mops,
	    int argc2, int64_t *argv2, char (*in_options)[1024],
	    int64_t *in_modes)
{
  strcpy (in_options[0], mops);

  const char *output_option = "-o";
  const char *marco_prefix = "-D";
  const char *needle = "--param";
  const char *flag_prefix = "-";
  const char *default_option = "-default-option";
  const int default_int_val = 0;
  int m_size = 0;
  for (int i = 0; i < argc1; i++)
    {
      if (strncmp (argv1[i], marco_prefix, 2) == 0)
	m_size ++;
    }

  char *m_options[m_size];
  /* Without -o, or with -o as the last argument, in_options[1] is the
     empty string.  */
  char output_file[1024] = "";
  int m_index = 0;

  for (int i = 0; i < argc1; i++)
    {
      if (strncmp (argv1[i], marco_prefix, 2) == 0)
	{
	  m_options[m_index] = (char *)argv1[i];
	  m_index ++;
	}
      if (strcmp (argv1[i], output_option) == 0 && i + 1 < argc1)
	truncate_prefix (argv1[i + 1], output_file, sizeof (output_file));
    }

  strcpy (in_options[1], output_file);
  int in_options_size = 2;
  qsort (m_options, m_size, sizeof (m_options[0]), compare_strings);
  for (int i = 0; i < m_size && in_options_size < M_OPTION_SIZE; i++)
    {
      strcpy (in_options[in_options_size], m_options[i]);
      in_options_size ++;
    }

  for (int i = 0; i < argc1 && in_options_size < M_OPTION_SIZE; i++)
    {
      if (strncmp (argv1[i], marco_prefix, 2) != 0
	  && strcmp (argv1[i], output_option) != 0
	  && strncmp (argv1[i], needle, 7) != 0
	  && strncmp (argv1[i], flag_prefix, 1) == 0)
	{
	  strcpy (in_options[in_options_size], argv1[i]);
	  in_options_size ++;
	}
    }

  while (in_options_size < M_OPTION_SIZE)
    {
      strcpy (in_options[in_options_size], default_option);
      in_options_size ++;
    }

  /* Use sha256 to encrypt the input.  */
  char hash[65];
  char input[64];
  for (int i = 0; i < M_OPTION_SIZE; i++)
    {
      execute_sha256 (in_options[i], hash, sizeof (hash));
      strcpy (in_options[i], hash);
    }

  for (int i = 0; i < argc2 && i < M_MODE_SIZE; i++)
    {
      if (i < argc2)
	in_modes[i] = argv2[i];
      else
	in_modes[i] = default_int_val;
    }
}

/* Read one little-endian binary32 written as 8 hex digits into *OUT.  */

static bool
read_hex_float (FILE *file, float *out)
{
  char hex_float[9];
  unsigned char bytes[4];

  if (fscanf (file, "%8s", hex_float) != 1 || strlen (hex_float) != 8)
    return false;
  for (int i = 0; i < 4; i++)
    if (sscanf (hex_float + 2 * i, "%2hhx", &bytes[i]) != 1)
      return false;
  memcpy (out, bytes, sizeof (float));
  return true;
}

static bool
read_floats (FILE *file, float *out, int n)
{
  for (int i = 0; i < n; i++)
    if (!read_hex_float (file, &out[i]))
      return false;
  return true;
}

/* Read ROWS hashed category strings, each 64 bytes written as hex pairs.  */

static bool
read_cats (FILE *file, cats_string *cats, int rows)
{
  char hex_string[3];

  for (int i = 0; i < rows; i++)
    {
      for (int j = 0; j < CATS_STRINGS_COL - 1; j++)
	{
	  if (fscanf (file, "%2s", hex_string) != 1
	      || strlen (hex_string) != 2)
	    return false;
	  cats[i][j] = (char) strtol (hex_string, NULL, 16);
	}
      cats[i][CATS_STRINGS_COL - 1] = '\0';
    }
  return true;
}

/* Return the FNV-1a 32-bit hash of the non-whitespace bytes from the
   current position of FILE to its end.  Whitespace is skipped so that
   line-ending conversion does not change the hash.  */

static unsigned int
fnv1a32_rest (FILE *file)
{
  unsigned int h = 0x811c9dc5u;
  int c;

  while ((c = fgetc (file)) != EOF)
    {
      if (ISSPACE (c))
	continue;
      h ^= (unsigned char) c;
      h *= 0x01000193u;
    }
  return h;
}

/* Set the dimensions of M from the header of FILE and leave FILE at the
   start of the body.  Return false if the header is malformed, the
   dimensions are not supported or the body hash does not match.  */

static bool
read_header (FILE *file, struct optimizer_model *m)
{
  char magic[16];

  if (fscanf (file, "%15s", magic) == 1 && strcmp (magic, FDATA_MAGIC) == 0)
    {
      int version, n_hw, n_slots, c;
      unsigned int hash;

      if (fscanf (file, "%d %d %d %d %d %d %x", &version, &n_hw, &n_slots,
		  &m->cats_row, &m->cats1_row, &m->hidden, &hash) != 7)
	return false;
      if (version != FDATA_VERSION
	  || n_hw != M_MODE_SIZE
	  || n_slots != M_OPTION_SIZE - 1
	  || m->cats_row < 1 || m->cats_row > FDATA_MAX_CATS_ROW
	  || m->cats1_row < 1 || m->cats1_row > FDATA_MAX_CATS_ROW
	  || m->hidden < 1 || m->hidden > FDATA_MAX_HIDDEN)
	return false;
      while ((c = fgetc (file)) != EOF && c != '\n')
	;
      if (c == EOF)
	return false;
      long body = ftell (file);
      if (body < 0 || fnv1a32_rest (file) != hash
	  || fseek (file, body, SEEK_SET) != 0)
	return false;
    }
  else
    {
      rewind (file);
      m->cats_row = LEGACY_CATS_STRINGS_ROW;
      m->cats1_row = LEGACY_CATS_STRINGS1_ROW;
      m->hidden = LEGACY_HIDDEN;
    }
  m->k = M_MODE_SIZE + (M_OPTION_SIZE - 1) * m->cats_row + m->cats1_row;
  return true;
}

static void
free_model (struct optimizer_model *m)
{
  XDELETEVEC (m->cats_strings);
  XDELETEVEC (m->cats_strings1);
  XDELETEVEC (m->coefficient);
  XDELETEVEC (m->coefficient1);
  XDELETEVEC (m->intercepts);
  memset (m, 0, sizeof (*m));
}

/* Read the model in FILE_NAME into M.  Return false, with M empty, if the
   file cannot be opened or does not hold exactly one complete model.  */

static bool
fill_node (const char *file_name, struct optimizer_model *m)
{
  memset (m, 0, sizeof (*m));
  FILE *file = fopen (file_name, "rb");
  if (!file)
    return false;

  bool ok = read_header (file, m);
  if (ok)
    {
      m->cats_strings = XNEWVEC (cats_string, m->cats_row);
      m->cats_strings1 = XNEWVEC (cats_string, m->cats1_row);
      m->coefficient = XNEWVEC (float, (size_t) m->k * m->hidden);
      m->coefficient1 = XNEWVEC (float, m->hidden);
      m->intercepts = XNEWVEC (float, m->hidden);
      ok = (read_cats (file, m->cats_strings, m->cats_row)
	    && read_cats (file, m->cats_strings1, m->cats1_row)
	    && read_floats (file, m->offset, M_MODE_SIZE)
	    && read_floats (file, m->scale, M_MODE_SIZE)
	    && read_floats (file, &m->unity, 1)
	    && read_floats (file, m->coefficient, m->k * m->hidden)
	    && read_floats (file, m->coefficient1, m->hidden)
	    && read_floats (file, m->intercepts, m->hidden)
	    && read_floats (file, &m->intercepts1, 1));
      char extra[2];
      if (ok && fscanf (file, "%1s", extra) == 1)
	ok = false;
    }
  fclose (file);
  if (!ok)
    free_model (m);
  return ok;
}

/* Run the model in FILE_NAME on the command line.  Return 1 to enable the
   optimization and 0 otherwise, including when the model cannot be
   read.  */

static int
infer_from_file (const char *file_name, int argc1, const char **argv1,
		 const char *mops, int argc2, int64_t *argv2)
{
  struct optimizer_model m;
  if (!fill_node (file_name, &m))
    return 0;

  static int64_t in_modes[M_MODE_SIZE];
  static char in_options[M_OPTION_SIZE][1024];

  preprocess (argc1, argv1, mops, argc2, argv2, in_options, in_modes);

  /* Input vector: scaled hardware parameters, one-hot in_options[1..10]
     over cats_strings, one-hot in_options[0] over cats_strings1.  */
  float *transformed = XNEWVEC (float, m.k);
  float variable[M_MODE_SIZE];
  imputer (in_modes, M_MODE_SIZE, variable);
  scaler (variable, m.offset, m.scale, M_MODE_SIZE, transformed);
  int pos = M_MODE_SIZE;
  for (int i = 1; i < M_OPTION_SIZE; i++)
    {
      one_hot_encoder (in_options[i],
		       (const char (*)[CATS_STRINGS_COL]) m.cats_strings,
		       transformed + pos, m.cats_row);
      pos += m.cats_row;
    }
  one_hot_encoder (in_options[0],
		   (const char (*)[CATS_STRINGS_COL]) m.cats_strings1,
		   transformed + pos, m.cats1_row);

  /* (1 x k) * (k x hidden) + intercepts, ReLU.  */
  float *activations = XNEWVEC (float, m.hidden);
  matmul (transformed, m.coefficient, 1, m.k, m.hidden, activations);
  add (activations, m.intercepts, m.hidden, activations);
  relu (activations, m.hidden, activations);

  /* (1 x hidden) * (hidden x 1) + intercepts1, sigmoid.  */
  float logit;
  matmul (activations, m.coefficient1, 1, m.hidden, 1, &logit);
  add (&logit, &m.intercepts1, 1, &logit);
  float proba;
  sigmoid (&logit, 1, &proba);

  float probabilities[2];
  sub (&m.unity, &proba, 1, &probabilities[0]);
  probabilities[1] = proba;
  int result = argmax (probabilities, 2);

  XDELETEVEC (activations);
  XDELETEVEC (transformed);
  free_model (&m);
  return result;
}

/* Locate optimizer.fdata next to the running executable and run the model
   in it.  */

static int
graph_infer (int argc1, const char **argv1, const char *mops,
             int argc2, int64_t *argv2)
{
  const int prefix_buff_len = 512;
  char gcc_exec_prefix[prefix_buff_len] = {0};
  ssize_t len = readlink ("/proc/self/exe", gcc_exec_prefix,
  			  sizeof (gcc_exec_prefix) - 1);
  if (len == -1)
    return 0;

  char native_file[prefix_buff_len] = {0};
  strncpy (native_file, gcc_exec_prefix, len);
  const char *target = "bin/gcc";
  const char *target_cc1 = "cc1";
  const char *target_gpp = "bin/g++";
  const char *target_cc1plus = "cc1plus";
  const char *target_gfortran = "bin/gfortran";
  const char *target_f951 = "f951";
  const char *replacement = "../libexec/gcc/optimizer.fdata";
  const char *replacement_front_end = "../../optimizer.fdata";

  /* Replace the part of the current executable file path after the last slash
     to locate the model file.  */
  if (strstr (native_file, target) != NULL ||
      strstr (native_file, target_gpp) != NULL ||
      strstr (native_file, target_gfortran) != NULL)
    {
      char *last_slash = strrchr (native_file, '/');
      if (last_slash != NULL)
	{
	  size_t prefix_len = last_slash - native_file + 1;
	  native_file[prefix_len] = '\0';
	  strncat (native_file, replacement, sizeof (native_file) -
		   strlen (native_file) - 1);
	}
    }
  else if (strstr (native_file, target_cc1) != NULL ||
	   strstr (native_file, target_cc1plus) != NULL ||
	   strstr (native_file, target_f951) != NULL)
    {
      char *last_slash = strrchr (native_file, '/');
      if (last_slash != NULL)
	{
	  size_t prefix_len = last_slash - native_file + 1;
	  native_file[prefix_len] = '\0';
	  strncat (native_file, replacement_front_end, sizeof (native_file) -
		   strlen (native_file) - 1);
	}
    }
  else
	return 0;

  return infer_from_file (native_file, argc1, argv1, mops, argc2, argv2);
}

void
get_optimize_decision_from_optimizer (int argc, const char **argv,
				      const char *mops, int argc2,
				      int64_t *argv2)
{
  int model_pred = graph_infer (argc, argv, mops, argc2, argv2);
  if (model_pred == 1)
    {
      putenv ("AI_INFER_LEVEL=1");
    }
}
