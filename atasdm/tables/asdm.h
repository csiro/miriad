/*!
 * \file asdm.h
 * \brief Structure that contains links to all the other tables
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jan-30 Initial revision
 */

#ifndef ASDMLIB_TABLE_ASDM_H
#define ASDMLIB_TABLE_ASDM_H

#include "include/types.h"
#include "tables/antenna.h"
#include "tables/configdescription.h"
#include "tables/correlatormode.h"
#include "tables/datadescription.h"
#include "tables/execblock.h"
#include "tables/feed.h"
#include "tables/field.h"
#include "tables/flag.h"
#include "tables/main.h"
#include "tables/polarization.h"
#include "tables/processor.h"
#include "tables/receiver.h"
#include "tables/sbsummary.h"
#include "tables/scan.h"
#include "tables/source.h"
#include "tables/spectralwindow.h"
#include "tables/state.h"
#include "tables/station.h"
#include "tables/subscan.h"
#include "tables/switchcycle.h"
#include "tables/syscal.h"
#include "tables/syspower.h"
#include "tables/weather.h"

/*!
 * \brief Structure containing links to all the other tables
 */
typedef struct asdm_s {
  /*!
   * \brief The last element of the UID for all the tables
   */
  char entity_uids[ASDM_TABLE_TYPE_COUNT][ASDMLIB_UID_ELEMENT_LENGTH];

  /*!
   * \brief The head of the main table linked list
   */
  MainTable *main_table_head;

  /*!
   * \brief The head of the antenna table linked list
   */
  AntennaTable *antenna_table_head;

  /*!
   * \brief The head of the config description table linked list
   */
  ConfigDescriptionTable *configdescription_table_head;
  
  /*!
   * \brief The head of the correlator mode table linked list
   */
  CorrelatorModeTable *correlatormode_table_head;
  
  /*!
   * \brief The head of the data description table linked list
   */
  DataDescriptionTable *datadescription_table_head;
  
  /*!
   * \brief The head of the ExecBlock table linked list
   */
  ExecBlockTable *execblock_table_head;

  /*!
   * \brief The head of the Feed table linked list
   */
  FeedTable *feed_table_head;

  /*!
   * \brief The head of the Field table linked list
   */
  FieldTable *field_table_head;

  /*!
   * \brief The head of the Flag table linked list
   */
  FlagTable *flag_table_head;
  
  /*!
   * \brief The head of the Polarization table linked list
   */
  PolarizationTable *polarization_table_head;

  /*!
   * \brief The had of the Processor table linked list
   */
  ProcessorTable *processor_table_head;
  
  /*!
   * \brief The head of the Receiver table linked list
   */
  ReceiverTable *receiver_table_head;
  
  /*!
   * \brief The head of the scheduling block summary table linked list
   */
  SBSummaryTable *sbsummary_table_head;

  /*!
   * \brief The head of the scan table linked list
   */
  ScanTable *scan_table_head;
  
  /*!
   * \brief The head of the source table linked list
   */
  SourceTable *source_table_head;
  
  /*!
   * \brief The head of the spectral window table linked list
   */
  SpectralWindowTable *spectralwindow_table_head;

  /*!
   * \brief The head of the state table linked list
   */
  StateTable *state_table_head;
  
  /*!
   * \brief The head of the station table linked list
   */
  StationTable *station_table_head;

  /*!
   * \brief The head of the subscan table linked list
   */
  SubscanTable *subscan_table_head;
  
  /*!
   * \brief The head of the switchcycle table linked list
   */
  SwitchCycleTable *switchcycle_table_head;

  /*!
   * \brief The head of the syscal table linked list
   */
  SysCal *syscal_table_head;

  /*!
   * \brief The last syscal row written to SysCal.xml
   */
  SysCal *syscal_last_written;
  
  /*!
   * \brief The head of the syspower table linked list
   */
  SysPower *syspower_table_head;
  
  /*!
   * \brief The head of the station table linked list
   */
  WeatherTable *weather_table_head;
  
} ASDM;

#endif
