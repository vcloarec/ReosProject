#ifndef REOS_H
#define REOS_H

#include "reoscore.h"

class REOSCORE_EXPORT Reos
{
  public:
    enum TopographyType
    {
      Raster = 1 << 0,
      Mesh = 1 << 1,
    };
};

#endif // REOS_H
