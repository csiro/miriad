/*!
 * \file dataset.h
 * \brief Structure that contains all the information required for a program
 *        to use the (A)SDM library properly
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jan-30 Initial revision
 */

#ifndef ASDMLIB_DATASET_H
#define ASDMLIB_DATASET_H

#include <sys/types.h>
#include <sys/stat.h>
#include <fcntl.h>
#include <stdbool.h>
#include <time.h>
#include "include/types.h"
#include "asdm/asdm.h"
#include "tables/asdm.h"

/*!
 * \brief A complete definition of the dataset that will be made by the
 *        (A)SDM library
 */
typedef struct dataset_s {
  /*!
   * \brief The access mode of this dataset
   */
  asdm_dataset_mode access_mode;
  /*!
   * \brief The telescope name
   */
  char telescope_name[ASDMLIB_DATASET_STRING_LENGTH];
  /*!
   * \brief The instrument name
   */
  char instrument_name[ASDMLIB_DATASET_STRING_LENGTH];
  /*!
   * \brief The project code
   */
  char project_code[ASDMLIB_DATASET_STRING_LENGTH];
  /*!
   * \brief The semester name
   */
  char semester_name[ASDMLIB_DATASET_STRING_LENGTH];
  /*!
   * \brief The time that the dataset was formed
   */
  time_t dataset_start_time;
  /*!
   * \brief The base directory to store data in
   */
  char directory_base_name[ASDMLIB_DATASET_DIRECTORY_LENGTH];
  /*!
   * \brief The output directory name, relative to the base directory
   */
  char directory_output_name[ASDMLIB_DATASET_DIRECTORY_LENGTH];
  /*!
   * \brief The base of the last element of the entity UIDs
   */
  char entity_uid_base[ASDMLIB_UID_ELEMENT_LENGTH];
  /*!
   * \brief The combined size of all the binary data products written
   *        to this dataset, in bytes
   *
   * There is overhead in each dataset, so this is not the actual size of
   * the dataset on disk, but since the binary components will normally far
   * exceed the overhead, it's a decent enough guide to how big the dataset
   * is, and this is the easiest way to track the amount of data going into
   * the dataset.
   */
  size_t total_binary_components_size_bytes;
  /*!
   * \brief The last time that the dataset was written to (ie. the last
   *        call to write_dataset)
   */
  struct timespec latest_write_time;
  /*!
   * \brief A link to the ASDM table
   */
  ASDM asdm;
} DataSet;


#endif
