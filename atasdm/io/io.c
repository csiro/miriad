/*!
 * \file io.c
 * \brief Routines that may be needed throughout for IO purposes
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Feb-23 Initial revision
 */

#include <dirent.h>
#include <errno.h>
#include <stdbool.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>
#include "include/binarydataset.h"
#include "include/dataset.h"
#include "include/errors.h"
#include "include/memory.h"

/*!
 * \brief Make a recursive set of directories
 * \param dir the full path of the directory to make
 */
void make_all_dirs(char *dir) {
  char *tmp = NULL, *p = NULL;
  size_t len;

  len = strlen(dir);
  CALLOC(tmp, len + 1);
  strncpy(tmp, dir, len);
  if (tmp[len - 1] == '/') {
    tmp[len - 1] = '\0';
  }
  for (p = tmp + 1; *p; p++) {
    if (*p == '/') {
      *p = 0;
      mkdir(tmp, 0755);
      *p = '/';
    }
  }
  mkdir(tmp, 0755);
  FREE(tmp);
}

/*!
 * \brief Remove any trailing slashes from a string
 * \param dirname the name of the directory to check for, and
 *                remove trailing slashes from
 */
void remove_trailing_slashes(char *dirname) {
  // Very simple algorithm.
  while (dirname[strlen(dirname) - 1] == '/') {
    dirname[strlen(dirname) - 1] = '\0';
  }
}

/*!
 * \brief Check if a directory exists and can be opened
 * \param base the base of the directory
 * \param dirname the name of the directory to test, relative to
 *                \a base
 * \return true if the directory can be accessed, false otherwise
 */
bool checkdir(char *base, char *dirname) {
  bool rv = false;
  char *fullname = NULL;
  size_t rlength = 0;

  if ((base == NULL) && (dirname == NULL)) {
    return false;
  }

  if (base != NULL) {
    rlength += strlen(base);
  }
  if (dirname != NULL) {
    rlength += strlen(dirname);
  }
  if (rlength == 0) {
    return false;
  }

  if ((base != NULL) && (dirname != NULL)) {
    rlength += 1;
  }
  rlength += 1;
  CALLOC(fullname, rlength);
  if ((base != NULL) && (dirname != NULL)) {
    snprintf(fullname, rlength, "%s/%s", base, dirname);
  } else if (base != NULL) {
    snprintf(fullname, rlength, "%s", base);
  } else if (dirname != NULL) {
    snprintf(fullname, rlength, "%s", dirname);
  }
  DIR *dir = opendir(fullname);
  if (dir == NULL) {
    rv = false;
  } else {
    rv = true;
    closedir(dir);
  }
  
  FREE(fullname);
  return rv;
}

/*!
 * \brief Construct the full path to a dataset
 * \param datadir this will be filled with the full path to the
 *                dataset; this must be a string of at least length
 *                3 * ASDMLIB_DATASET_DIRECTORY_LENGTH
 * \param dataset the properly initialised dataset structure
 * \param error the error structure for this library
 */
void dataset_full_path(char *datadir, DataSet *dataset, asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);
  
  if (dataset == NULL) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_NULL_DATASET_PROVIDED);
    return;
  }
  
  snprintf(datadir, 3 * ASDMLIB_DATASET_DIRECTORY_LENGTH, "%s/%s/%s",
	   dataset->directory_base_name, dataset->directory_output_name,
	   ASDMLIB_DATASET_RAW_DIRECTORY_NAME);

  return;
}

/*!
 * \brief Construct the full path to a table
 * \param tabledir this will be filled with the full path to the
 *                 table; this must be a string of at least length
 *                 3 * ASDMLIB_DATASET_DIRECTORY_LENGTH
 * \param dataset the properly initialised dataset structure
 * \param tablename the name of the table's XML file
 * \param error the error structure for this library
 */
void table_full_path(char *tabledir, DataSet *dataset,
		     const char *tablename, asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if (dataset == NULL) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_NULL_DATASET_PROVIDED);
    return;
  }

  snprintf(tabledir, 3 * ASDMLIB_DATASET_DIRECTORY_LENGTH, "%s/%s/%s/%s",
	   dataset->directory_base_name, dataset->directory_output_name,
	   ASDMLIB_DATASET_RAW_DIRECTORY_NAME, tablename);

  return;
}

/*!
 * \brief Open a MIME binary file
 * \param filename the full path to the file
 * \param mode whether to open the file read/write or read-only
 * \param description the content description for this file
 * \param location the content location UID for this file
 * \param error the error structure for this library
 * \returns the MIME file object
 *
 * If the file already exists, or the file is opened read-only,
 * then \a description and \a location will be filled with the
 * values already in the file header.
 */
BinaryMime *asdmlib_mime_blob_open(const char *filename,
				   asdm_dataset_mode mode,
				   char *description,
				   char *location,
				   asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error) NULL;

  BinaryMime *blobfile = NULL;
  CALLOC(blobfile, 1);

  // Check if the file already exists.
  bool file_exists = (access(filename, F_OK) == 0);
  char dataset_buf[ASDMLIB_BINARYDATASET_BUFSIZE];
  
  int oflags = 0;
  if (mode & ASDM_DATASET_MODE_READ_WRITE) {
    oflags = O_CREAT | O_RDWR;
  } else if (mode & ASDM_DATASET_MODE_READ_ONLY) {
    oflags = O_RDONLY;
  }
  blobfile->access_mode = mode;
  blobfile->fd = open(filename, oflags, 0644);
  if (blobfile->fd < 0) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_COULD_NOT_BE_OPENED);
    FREE(blobfile);
    return NULL;
  }

  ssize_t bwritten = 0;
  
  if (file_exists == true) {
    // We have to read in the information already in the file.
  } else {
    // We begin by creating the MIME header.
    snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE, "MIME-Version: 1.0\n");
    bwritten = write(blobfile->fd, (const void *)dataset_buf, strlen(dataset_buf));
    if (bwritten != strlen(dataset_buf)) {
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
      return (blobfile);
    }
    snprintf(blobfile->part_boundary_string, ASDMLIB_BINARYDATASET_BOUNDARYSIZE,
	     "MIME_boundary-1");
    
    snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	     "Content-Type: multipart/mixed; boundary=\"%s\"; type=\"text/xml\";\n",
	     blobfile->part_boundary_string);
    bwritten = write(blobfile->fd, (const void *)dataset_buf, strlen(dataset_buf));
    if (bwritten != strlen(dataset_buf)) {
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
      return (blobfile);
    }
    snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	     "Content-Description: %s\n", description);
    bwritten = write(blobfile->fd, (const void *)dataset_buf, strlen(dataset_buf));
    if (bwritten != strlen(dataset_buf)) {
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
      return (blobfile);
    }
    snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	     "Content-Location: %s\n\n", location);
    bwritten = write(blobfile->fd, (const void *)dataset_buf, strlen(dataset_buf));
    if (bwritten != strlen(dataset_buf)) {
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
      return (blobfile);
    }
    
  }
  
  return (blobfile);
}

/*!
 * \brief Close a MIME binary file
 * \param blob the MIME file structure
 * \param error the error structure for this library
 * \returns the size in bytes of the file that was just closed,
 *          or 0 if nothing was closed, or -99 if there was an error
 */
off_t asdmlib_mime_blob_close(BinaryMime *blob, asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error) -99;

  if (blob == NULL) {
    return -99;
  }

  // Write out a final boundary string.
  char partbuf[ASDMLIB_BINARYDATASET_BUFSIZE];
  off_t fsize = 0;
  ssize_t bwritten;
  snprintf(partbuf, ASDMLIB_BINARYDATASET_BUFSIZE, "--%s--\n",
	   blob->part_boundary_string);
  bwritten = write(blob->fd, (const void *)partbuf, strlen(partbuf));
  if (bwritten != strlen(partbuf)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
  }

  // Only close the file if we don't have a parent.
  if (blob->parent == NULL) {
    struct stat st;
    if (fstat(blob->fd, &st) == 0) {
      fsize = st.st_size;
    }
    close(blob->fd);
    blob->fd = -1;
  }

  // Free the memory.
  FREE(blob->part_locations);
  blob->part_locations = 0;
  FREE(blob);

  return fsize;
}

/*!
 * \brief Add a part to a MIME binary file
 * \param blob the MIME file structure
 * \param error the error structure for this library
 */
void asdmlib_mime_blob_add_part(BinaryMime *blob, asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if (blob == NULL) {
    return;
  }

  // Write the boundary string.
  char partbuf[ASDMLIB_BINARYDATASET_BUFSIZE];
  ssize_t bwritten;
  snprintf(partbuf, ASDMLIB_BINARYDATASET_BUFSIZE, "--%s\n",
	   blob->part_boundary_string);
  bwritten = write(blob->fd, (const void *)partbuf, strlen(partbuf));
  if (bwritten != strlen(partbuf)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
  }

  // What location are we in the file?
  off_t fpos = lseek(blob->fd, 0, SEEK_CUR);
  blob->num_parts += 1;
  REALLOC(blob->part_locations, blob->num_parts);
  blob->part_locations[blob->num_parts - 1] = fpos;
  
}

/*!
 * \brief Write an XML block into the MIME binary file
 * \param blob the MIME file structure
 * \param xmlptr pointer to the XML document representing the SDM data
 *               header
 * \param rootptr pointer to the XML document root node
 * \param error the error structure for this library
 */
void asdmlib_mime_blob_write_xml(BinaryMime *blob, xmlDocPtr xmlptr,
				 xmlNodePtr rootptr, asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if (blob == NULL) {
    return;
  }
  
  xmlBufferPtr buffer = xmlBufferCreate();
  int bsize = xmlNodeDump(buffer, xmlptr, rootptr, 0, 0);
  ssize_t bwritten = write(blob->fd, buffer->content, bsize);
  if (bwritten != bsize) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
    return;
  }
  write(blob->fd, "\n", 1);
  xmlBufferFree(buffer);

}

/*!
 * \brief Add content-type and content-location information for the
 *        data subsets
 * \param blob the MIME file structure
 * \param type the type string
 * \param location the location string
 * \param error the error structure for this library
 */
void asdmlib_mime_blob_add_subset_info(BinaryMime *blob,
				       const char *type, const char *location,
				       asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if (blob == NULL) {
    return;
  }

  char dataset_buf[ASDMLIB_BINARYDATASET_BUFSIZE];
  ssize_t bwritten;

  if ((type != NULL) && strlen(type) > 0) {
    snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	     "Content-Type: %s\n", type);
    bwritten = write(blob->fd, (const void *)dataset_buf, strlen(dataset_buf));
    if (bwritten != strlen(dataset_buf)) {
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
      return;
    }
  }

  if ((location != NULL) && (strlen(location) > 0)) {
    snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	     "Content-Location: %s\n\n", location);
    bwritten = write(blob->fd, (const void *)dataset_buf, strlen(dataset_buf));
    if (bwritten != strlen(dataset_buf)) {
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
      return;
    }
  }

}


/*!
 * \brief Add the main SDM data header to the MIME binary file
 * \param blob the MIME file structure
 * \param xmlptr pointer to the XML document representing the SDM data
 *               header
 * \param rootptr pointer to the XML document root node
 * \param error the error structure for this library
 */
void asdmlib_mime_blob_add_sdm_data_header(BinaryMime *blob, xmlDocPtr xmlptr,
					   xmlNodePtr rootptr, asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if (blob == NULL) {
    return;
  }

  if (blob->sdm_header_present == true) {
    // Already written.
    return;
  }

  char dataset_buf[ASDMLIB_BINARYDATASET_BUFSIZE];
  ssize_t bwritten;

  snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	   "Content-Type: text/xml; charset=\"UTF-8\"\n");
  bwritten = write(blob->fd, (const void *)dataset_buf, strlen(dataset_buf));
  if (bwritten != strlen(dataset_buf)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
    return;
  }
  snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	   "Content-Transfer-Encoding: 8bit\n");
  bwritten = write(blob->fd, (const void *)dataset_buf, strlen(dataset_buf));
  if (bwritten != strlen(dataset_buf)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
    return;
  }
  snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	   "Content-Location: sdmDataHeader.xml\n\n");
  bwritten = write(blob->fd, (const void *)dataset_buf, strlen(dataset_buf));
  if (bwritten != strlen(dataset_buf)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
    return;
  }
  snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	   "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n");
  bwritten = write(blob->fd, (const void *)dataset_buf, strlen(dataset_buf));
  if (bwritten != strlen(dataset_buf)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
    return;
  }

  asdmlib_mime_blob_write_xml(blob, xmlptr, rootptr, error);
}

/*!
 * \brief Open a multipart/related part in a MIME binary file
 * \param blob the parent blob to attach this part to
 * \param description the description of this part
 * \param error the error structure for this library
 * \returns the MIME part
 */
BinaryMime *asdmlib_mime_blob_open_related(BinaryMime *blob,
					   char *description,
					   asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error) NULL;

  if (blob == NULL) {
    return NULL;
  }
  
  BinaryMime *subblob = NULL;
  CALLOC(subblob, 1);

  // We use the same file pointer as the parent.
  subblob->access_mode = blob->access_mode;
  subblob->fd = blob->fd;
  snprintf(subblob->part_boundary_string, ASDMLIB_BINARYDATASET_BOUNDARYSIZE,
	   "MIME_boundary-2");
  subblob->parent = blob;

  // Add a new part to the parent.
  asdmlib_mime_blob_add_part(blob, error);
  
  // Create the MIME header.
  char dataset_buf[ASDMLIB_BINARYDATASET_BUFSIZE];
  ssize_t bwritten = 0;

  snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	   "Content-Type: multipart/related; boundary=\"%s\";type=\"text/xml\";\n",
	   subblob->part_boundary_string);
  bwritten = write(subblob->fd, (const void *)dataset_buf, strlen(dataset_buf));
  if (bwritten != strlen(dataset_buf)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
    return (subblob);
  }
  snprintf(dataset_buf, ASDMLIB_BINARYDATASET_BUFSIZE,
	   "Content-Description: %s\n", description);
  bwritten = write(subblob->fd, (const void *)dataset_buf, strlen(dataset_buf));
  if (bwritten != strlen(dataset_buf)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
    return (subblob);
  }

  return (subblob);
}

/*!
 * \brief Write pre-buffered binary data to the MIME binary file
 * \param blob the blob to write to
 * \param buf the pre-buffered binary data
 * \param btowrite the number of bytes to write
 * \param error the error structure for this library
 * \returns the number of bytes actually written to the file, or -1
 *          on error
 *
 * The number of bytes written should normally be 1 greater than the number
 * of bytes supplied as \a btowrite, since this routine automatically appends
 * a newline to the end of the binary data, as is expected in the (A)SDM blob
 * format.
 */
ssize_t asdmlib_mime_blob_write_binarydata(BinaryMime *blob,
					   const char *buf,
					   size_t btowrite, asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error) -1;

  if ((blob == NULL) || (buf == NULL) || (btowrite <= 0)) {
    return -1;
  }

  ssize_t bwritten = 0, bwritetotal = 0;
  /* fprintf(stderr, "  attempting to write %ld cross data bytes\n", btowrite); */
  while (bwritetotal < btowrite) {
    bwritten = write(blob->fd,
		     (const void *)(buf + bwritetotal),
		     btowrite - bwritetotal);
    /* fprintf(stderr, "     actually wrote %ld cross data bytes\n", bwritten); */
    if (bwritten < 0) {
      fprintf(stderr, "  error occurred while writing: %d\n", errno);
      break;
    }
    bwritetotal += bwritten;
  }
  if (bwritetotal != btowrite) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_WRITE_FAIL);
  }
  bwritten = write(blob->fd, "\n", 1);
  bwritetotal += bwritten;
  
  fsync(blob->fd);

  return bwritetotal;
}

/*!
 * \brief Write binary cross-correlation data to the MIME binary file
 * \param blob the blob to write to
 * \param comp the binary component with the data to write
 * \param error the error structure for this library
 */
void asdmlib_mime_blob_write_crossdata(BinaryMime *blob, BinaryComponents *comp,
				       asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if ((blob == NULL) || (comp == NULL)) {
    return;
  }

  char *buf = NULL;
  size_t btowrite = 0, i;

  // Work out what to write.
  if (comp->descriptions->cross_data_type == CROSSDATATYPES_FLOAT) {
    btowrite = comp->descriptions->cross_data_size * sizeof(float);
    CALLOC(buf, btowrite);
    for (i = 0; i < comp->descriptions->cross_data_size; i++) {
      memcpy(buf + (i * sizeof(float)), &(comp->cross_data_float[i]), sizeof(float));
    }
  } else if (comp->descriptions->cross_data_type == CROSSDATATYPES_SCALED_SHORT) {
    btowrite = comp->descriptions->cross_data_size * sizeof(short);
    CALLOC(buf, btowrite);
    for (i = 0; i < comp->descriptions->cross_data_size; i++) {
      memcpy(buf + (i * sizeof(short)), &(comp->cross_data_short[i]), sizeof(short));
    }
  } else if (comp->descriptions->cross_data_type == CROSSDATATYPES_SCALED_LONG) {
    btowrite = comp->descriptions->cross_data_size * sizeof(int); 
    CALLOC(buf, btowrite);
    for (i = 0; i < comp->descriptions->cross_data_size; i++) {
      memcpy(buf + (i * sizeof(int)), &(comp->cross_data_long[i]), sizeof(int));
    }
  }

  asdmlib_mime_blob_write_binarydata(blob, buf, btowrite, error);
  
  FREE(buf);

}

/*!
 * \brief Write binary auto-correlation data to the MIME binary file
 * \param blob the blob to write to
 * \param comp the binary component with the data to write
 * \param error the error structure for this library
 */
void asdmlib_mime_blob_write_autodata(BinaryMime *blob, BinaryComponents *comp,
				      asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if ((blob == NULL) || (comp == NULL)) {
    return;
  }

  char *buf = NULL;
  size_t btowrite = 0, i;

  // Work out what to write.
  btowrite = comp->descriptions->auto_data_size * sizeof(float);
  CALLOC(buf, btowrite);
  for (i = 0; i < comp->descriptions->auto_data_size; i++) {
    memcpy(buf + (i * sizeof(float)), &(comp->auto_data[i]), sizeof(float));
  }

  asdmlib_mime_blob_write_binarydata(blob, buf, btowrite, error);
  
  FREE(buf);
  
}

/*!
 * \brief Write binary zero-lags data to the MIME binary file
 * \param blob the blob to write to
 * \param comp the binary component with the data to write
 * \param error the error structure for this library
 */
void asdmlib_mime_blob_write_zerolags(BinaryMime *blob, BinaryComponents *comp,
				      asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if ((blob == NULL) || (comp == NULL)) {
    return;
  }

  char *buf = NULL;
  size_t btowrite = 0, i;

  // Work out what to write.
  btowrite = comp->descriptions->zero_lags_size * sizeof(float);
  CALLOC(buf, btowrite);
  for (i = 0; i < comp->descriptions->zero_lags_size; i++) {
    memcpy(buf + (i * sizeof(float)), &(comp->zero_lags[i]), sizeof(float));
  }

  asdmlib_mime_blob_write_binarydata(blob, buf, btowrite, error);
  
  FREE(buf);
  
}

/*!
 * \brief Write binary flags data to the MIME binary file
 * \param blob the blob to write to
 * \param comp the binary component with the data to write
 * \param error the error structure for this library
 */
void asdmlib_mime_blob_write_flags(BinaryMime *blob, BinaryComponents *comp,
				   asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if ((blob == NULL) || (comp == NULL)) {
    return;
  }

  char *buf = NULL;
  size_t btowrite = 0, i;

  // Work out what to write.
  btowrite = comp->descriptions->flags_size * sizeof(int32_t);
  CALLOC(buf, btowrite);
  for (i = 0; i < comp->descriptions->flags_size; i++) {
    memcpy(buf + (i * sizeof(int32_t)), &(comp->flags[i]), sizeof(int32_t));
  }

  asdmlib_mime_blob_write_binarydata(blob, buf, btowrite, error);
  
  FREE(buf);
  
}

/*!
 * \brief Write binary actual times data to the MIME binary file
 * \param blob the blob to write to
 * \param comp the binary component with the data to write
 * \param error the error structure for this library
 */
void asdmlib_mime_blob_write_actualtimes(BinaryMime *blob, BinaryComponents *comp,
					 asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if ((blob == NULL) || (comp == NULL)) {
    return;
  }

  char *buf = NULL;
  size_t btowrite = 0, i;

  // Work out what to write.
  btowrite = comp->descriptions->actual_times_size * sizeof(ArrayTime);
  CALLOC(buf, btowrite);
  for (i = 0; i < comp->descriptions->actual_times_size; i++) {
    memcpy(buf + (i * sizeof(ArrayTime)), &(comp->actual_times[i]), sizeof(ArrayTime));
  }

  asdmlib_mime_blob_write_binarydata(blob, buf, btowrite, error);
  
  FREE(buf);
  
}

/*!
 * \brief Write binary actual durations data to the MIME binary file
 * \param blob the blob to write to
 * \param comp the binary component with the data to write
 * \param error the error structure for this library
 */
void asdmlib_mime_blob_write_actualdurations(BinaryMime *blob, BinaryComponents *comp,
					     asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if ((blob == NULL) || (comp == NULL)) {
    return;
  }

  char *buf = NULL;
  size_t btowrite = 0, i;

  // Work out what to write.
  btowrite = comp->descriptions->actual_durations_size * sizeof(ArrayTime);
  CALLOC(buf, btowrite);
  for (i = 0; i < comp->descriptions->actual_durations_size; i++) {
    memcpy(buf + (i * sizeof(ArrayTime)), &(comp->actual_durations[i]), sizeof(ArrayTime));
  }

  asdmlib_mime_blob_write_binarydata(blob, buf, btowrite, error);
  
  FREE(buf);
  
}

