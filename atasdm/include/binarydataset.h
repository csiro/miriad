/*!
 * \file binarydataset.h
 * \brief Structure that is used to deal with binary data objects
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jul-5 Initial revision
 */

#ifndef ASDMLIB_BINARYDATASET_H
#define ASDMLIB_BINARYDATASET_H

#define ASDMLIB_BINARYDATASET_BOUNDARYSIZE 100
#define ASDMLIB_BINARYDATASET_BUFSIZE 100000

#include "asdm/asdm.h"

typedef struct binary_mime_s BinaryMime;

/*!
 * \brief The object used to work with the binary MIME files
 */
struct binary_mime_s {
  /*!
   * \brief The access mode for this file
   */
  asdm_dataset_mode access_mode;
  /*!
   * \brief The file descriptor for this file
   */
  int fd;
  /*!
   * \brief Indicator of whether the main SDM header has been read or
   *        written
   */
  bool sdm_header_present;
  /*!
   * \brief The part boundary string
   */
  char part_boundary_string[ASDMLIB_BINARYDATASET_BOUNDARYSIZE];
  /*!
   * \brief The number of parts in this file
   */
  int num_parts;
  /*!
   * \brief The location in bytes where each of these parts start,
   *        ie. after each MIME boundary string
   *
   * This is an array of length num_parts. This does not count the
   * first part of the file, where the SDM header is stored.
   */
  off_t *part_locations;
  /*!
   * \brief The parent MIME object, if any
   */
  BinaryMime *parent;
  
};


#endif
