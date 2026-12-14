/*!
 * \file types.h
 * \brief Definitions of data types used throughout
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jan-25 Initial revision
 */

#ifndef ASDMLIB_TYPES_H
#define ASDMLIB_TYPES_H

#include <string.h>

// We sort all the required types and tags into files in the types directory.
#include "include/types/accummode.h"
#include "include/types/antennamake.h"
#include "include/types/antennamotionpattern.h"
#include "include/types/antennatype.h"
#include "include/types/asdm_array_output_type.h"
#include "include/types/asdm_table_types.h"
#include "include/types/atmphasecorrection.h"
#include "include/types/axisname.h"
#include "include/types/basebandname.h"
#include "include/types/binarydata.h"
#include "include/types/binarydataflags.h"
#include "include/types/caldataorigin.h"
#include "include/types/calibrationdevice.h"
#include "include/types/calibrationfunction.h"
#include "include/types/calibrationset.h"
#include "include/types/componentsizes.h"
#include "include/types/correlationbit.h"
#include "include/types/correlationmode.h"
#include "include/types/correlatorcalibration.h"
#include "include/types/correlatorname.h"
#include "include/types/correlatortype.h"
#include "include/types/datatypes.h"
#include "include/types/directionreferencecode.h"
#include "include/types/entityref.h"
#include "include/types/filtermode.h"
#include "include/types/frequencyreferencecode.h"
#include "include/types/integration.h"
#include "include/types/netsideband.h"
#include "include/types/polarizationtype.h"
#include "include/types/processorsubtype.h"
#include "include/types/processortype.h"
#include "include/types/receiverband.h"
#include "include/types/receiversideband.h"
#include "include/types/sbtype.h"
#include "include/types/scanintent.h"
#include "include/types/sidebandprocessingmode.h"
#include "include/types/spectralresolutiontype.h"
#include "include/types/stationtype.h"
#include "include/types/stokesparameter.h"
#include "include/types/subscanintent.h"
#include "include/types/switchingmode.h"
#include "include/types/tag.h"
#include "include/types/times.h"
#include "include/types/timesampling.h"
#include "include/types/windowfunction.h"
#include "include/types/xml_output_type.h"


// Routine definitions for our helper functions, in types.c
void entityref_copy(EntityRef *dest, EntityRef *src);

#endif
