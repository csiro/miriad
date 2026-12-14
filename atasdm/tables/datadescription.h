/*!
 * \file datadescription.h
 * \brief Structure that describes how spectral windows and polarizations
 *        go together
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-22 Initial revision
 */

#ifndef ASDMLIB_TABLE_DATADESCRIPTION_H
#define ASDMLIB_TABLE_DATADESCRIPTION_H

#include "include/types.h"

/*!
 * \brief An enumeration which allows the user to associate either a
 *        polarization or holography configuration to the spectral window
 */
typedef enum {
  /*!
   * \brief The association is with a polarization entry
   */
  DATADESCRIPTION_TYPE_POLARIZATION = 0,
  /*!
   * \brief The association is with a holography entry
   */
  DATADESCRIPTION_TYPE_HOLOGRAPHY,
  /*!
   * \brief The association is with an auto-correlation polarization entry
   */
  DATADESCRIPTION_TYPE_AUTOPOLARIZATION

} DataDescriptionType;

/*!
 * \brief Our type definition for the DataDescription structure
 */
typedef struct datadescription_table_s DataDescriptionTable;

/*!
 * \brief Structure for the (A)SDM data description table
 */
struct datadescription_table_s {
  /*!
   * \brief The ID tag for this data description entry
   */
  DataDescriptionTag dataDescriptionId;
  /*!
   * \brief Whether the association is with a polarization or holography
   *        entry
   */
  DataDescriptionType dataDescriptionType;
  /*!
   * \brief The polarization entry associated with this data description
   */
  PolarizationTag polarizationId;
  /*!
   * \brief The holgraphy entry associated with this data description
   */
  HolographyTag holographyId;
  /*!
   * \brief The spectral window linked to the specified polarization entry
   */
  SpectralWindowTag spectralWindowId;
  /*!
   * \brief This is a linked list
   */
  DataDescriptionTable *next;
};

// Routines we have to deal with this table, in datadescription.c.
DataDescriptionTable *
new_DataDescriptionTable_row(DataDescriptionTable **head,
                             DataDescriptionType type, Tag id,
                             SpectralWindowTag spectral_window_id);
DataDescriptionTable *find_DataDescriptionTable_row(DataDescriptionTable **head,
                                                    DataDescriptionTag id);
void free_DataDescriptionTable_row(DataDescriptionTable *row);
void free_DataDescriptionTable(DataDescriptionTable **head);

#endif
