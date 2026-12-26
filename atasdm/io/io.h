/*!
 * \file io.h
 * \brief Routines needed throughout for IO
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Feb-23 Initial revision
 */

#ifndef ASDMLIB_IO_H
#define ASDMLIB_IO_H

#include <stdbool.h>
#include "include/binarydataset.h"
#include "include/dataset.h"
#include "include/errors.h"

// Routine definitions.
void make_all_dirs(char *dir);
void remove_trailing_slashes(char *dirname);
bool checkdir(char *base, char *dirname);
void dataset_full_path(char *datadir, DataSet *dataset, asdmlib_err *error);
void table_full_path(char *tabledir, DataSet *dataset,
		     const char *tablename, asdmlib_err *error);
BinaryMime *asdmlib_mime_blob_open(const char *filename, asdm_dataset_mode mode,
                                   char *description, char *location,
                                   asdmlib_err *error);
off_t asdmlib_mime_blob_close(BinaryMime *blob, asdmlib_err *error);
void asdmlib_mime_blob_add_part(BinaryMime *blob, asdmlib_err *error);
void asdmlib_mime_blob_write_xml(BinaryMime *blob, xmlDocPtr xmlptr,
                                 xmlNodePtr rootptr, asdmlib_err *error);
void asdmlib_mime_blob_add_subset_info(BinaryMime *blob, const char *type,
                                       const char *location,
                                       asdmlib_err *error);
void asdmlib_mime_blob_add_sdm_data_header(BinaryMime *blob, xmlDocPtr xmlptr,
                                           xmlNodePtr rootptr,
                                           asdmlib_err *error);
BinaryMime *asdmlib_mime_blob_open_related(BinaryMime *blob, char *description,
                                           asdmlib_err *error);
ssize_t asdmlib_mime_blob_write_binarydata(BinaryMime *blob, const char *buf,
                                           size_t btowrite, asdmlib_err *error);
void asdmlib_mime_blob_write_crossdata(BinaryMime *blob, BinaryComponents *comp,
                                       asdmlib_err *error);
void asdmlib_mime_blob_write_autodata(BinaryMime *blob, BinaryComponents *comp,
				      asdmlib_err *error);
void asdmlib_mime_blob_write_zerolags(BinaryMime *blob, BinaryComponents *comp,
                                      asdmlib_err *error);
void asdmlib_mime_blob_write_flags(BinaryMime *blob, BinaryComponents *comp,
                                   asdmlib_err *error);
void asdmlib_mime_blob_write_actualtimes(BinaryMime *blob,
                                         BinaryComponents *comp,
                                         asdmlib_err *error);
void asdmlib_mime_blob_write_actualdurations(BinaryMime *blob,
					     BinaryComponents *comp,
					     asdmlib_err *error);

#endif
