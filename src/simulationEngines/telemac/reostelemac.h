#ifndef REOSTELEMAC_H
#define REOSTELEMAC_H

class ReosTelemac
{
  public:
    enum class Equation
    {
      FiniteVolume,
      FiniteElement,
      SteeringFileDefined
    };

    enum class VolumeFiniteScheme
    {
      Roe,
      Kinetic,
      Zokagoa,
      Tchamen,
      HLLC,
      WAF
    };
};

#endif // REOSTELEMAC_H
