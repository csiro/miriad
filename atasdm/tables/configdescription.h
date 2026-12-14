/*!
 * \file configdescription.h
 * \brief Structure that describes the hardware configuration
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-24 Initial revision
 */

#ifndef ASDMLIB_TABLE_CONFIGDESCRIPTION_H
#define ASDMLIB_TABLE_CONFIGDESCRIPTION_H

#include "include/types.h"
#include "datadescription.h"

/*!
 * \brief Our type definition for the ConfigDescriptionTable structure
 */
typedef struct configdescription_table_s ConfigDescriptionTable;

/*!
 * \brief Structure for the (A)SDM ConfigDescription table
 */
struct configdescription_table_s {
  /*!
   * \brief The ID tag for this configuration description
   */
  ConfigDescriptionTag configDescriptionId;
  /*!
   * \brief The number of antennas
   */
  int numAntenna;
  /*!
   * \brief The number of data descriptions
   */
  int numDataDescription;
  /*!
   * \brief The number of feeds
   */
  int numFeed;
  /*!
   * \brief The correlation mode
   */
  CorrelationMode correlationMode;
  /*!
   * \brief The number of descriptions of the atmospheric phase correction
   */
  int numAtmPhaseCorrection;
  /*!
   * \brief How each atmospheric phase corrections have been applied
   *
   * This 1D array has length numAtmPhaseCorrection.
   */
  AtmPhaseCorrection *atmPhaseCorrection;
  /*!
   * \brief The generic processor type
   */
  ProcessorType processorType;
  /*!
   * \brief The spectral type of the data
   */
  SpectralResolutionType spectralType;
  /*!
   * \brief The antennas being used
   *
   * This 1D array has length numAntenna.
   */
  AntennaTag *antennaId;
  /*!
   * \brief All the feed IDs associated with this configuration
   *
   * This 1D array has length numAntenna * numFeed
   */
  int *feedId;
  /*!
   * \brief The associated switch cycle ID for each data description
   *
   * This 1D array has length numDataDescription.
   */
  SwitchCycleTag *switchCycleId;
  /*!
   * \brief The data description IDs for this configuration
   *
   * This 1D array has length numDataDescription.
   */
  DataDescriptionTag *dataDescriptionId;
  /*!
   * \brief The type of each data description
   *
   * This 1D array has length numDataDescription.
   * This is only used to determine which IDs to write out.
   */
  DataDescriptionType *dataDescriptionType;
  /*!
   * \brief The processor used for this configuration
   */
  ProcessorTag processorId;
  /*!
   * \brief This is a linked list
   */
  ConfigDescriptionTable *next;
};

// Routines we have to deal with this table, in configdescription.c.
ConfigDescriptionTable *new_ConfigDescriptionTable_row(
    ConfigDescriptionTable **head, int num_antenna, int num_data_description,
    int num_feed, CorrelationMode correlation_mode,
    int num_atm_phase_correction, AtmPhaseCorrection *atm_phase_correction,
    ProcessorType processor_type, SpectralResolutionType spectral_type,
    AntennaTag *antenna_id, int *feed_id, SwitchCycleTag *switch_cycle_id,
    DataDescriptionTag *data_description_id, DataDescriptionType *data_description_types,
    ProcessorTag processor_id);
ConfigDescriptionTable *
find_ConfigDescriptionTable_row(ConfigDescriptionTable **head,
                                ConfigDescriptionTag id);
void free_ConfigDescriptionTable_row(ConfigDescriptionTable *row);
void free_ConfigDescriptionTable(ConfigDescriptionTable **head);

#endif
