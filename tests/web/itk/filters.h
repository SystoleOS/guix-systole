// Read an image, filter it in some ways and describe the results in numbers.
// Compiled for WebAssembly and for this computer, to compare the numbers.
#include <itkConnectedComponentImageFilter.h>
#include <itkImageFileReader.h>
#include <itkMedianImageFilter.h>
#include <itkOtsuThresholdImageFilter.h>
#include <itkRelabelComponentImageFilter.h>
#include <itkSignedMaurerDistanceMapImageFilter.h>
#include <itkSmoothingRecursiveGaussianImageFilter.h>
#include <itkStatisticsImageFilter.h>

#include <cstdio>
#include <string>

using Image = itk::Image<float, 3>;
using Labels = itk::Image<unsigned short, 3>;

template <typename... Values>
void add(std::string & text, const char * format, Values... values)
{
  char line[200];
  std::snprintf(line, sizeof line, format, values...);
  text += line;
}

template <typename TImage>
void describe(std::string & text, const char * name, TImage * image)
{
  auto statistics = itk::StatisticsImageFilter<TImage>::New();
  statistics->SetInput(image);
  statistics->Update();
  add(text, "%s %.9g %.9g %.9g %.9g\n", name, double(statistics->GetMinimum()),
      double(statistics->GetMaximum()), double(statistics->GetMean()),
      double(statistics->GetSigma()));
}

// Return the smoothed image, and the numbers in TEXT.
inline Image::Pointer filterImage(const std::string & path, std::string & text)
{
  auto reader = itk::ImageFileReader<Image>::New();
  reader->SetFileName(path);
  reader->Update();
  const auto size = reader->GetOutput()->GetLargestPossibleRegion().GetSize();
  const auto spacing = reader->GetOutput()->GetSpacing();
  add(text, "size %d %d %d\n", int(size[0]), int(size[1]), int(size[2]));
  add(text, "spacing %.9g %.9g %.9g\n", spacing[0], spacing[1], spacing[2]);
  describe(text, "image", reader->GetOutput());

  auto median = itk::MedianImageFilter<Image, Image>::New();
  median->SetInput(reader->GetOutput());
  median->SetRadius(1);
  median->Update();
  describe(text, "median", median->GetOutput());

  auto smooth = itk::SmoothingRecursiveGaussianImageFilter<Image, Image>::New();
  smooth->SetInput(median->GetOutput());
  smooth->SetSigma(1.0);
  smooth->Update();
  describe(text, "gaussian", smooth->GetOutput());

  auto otsu = itk::OtsuThresholdImageFilter<Image, Labels>::New();
  otsu->SetInput(smooth->GetOutput());
  otsu->SetInsideValue(0);
  otsu->SetOutsideValue(1);
  otsu->Update();
  add(text, "otsu %.9g\n", double(otsu->GetThreshold()));

  auto components = itk::ConnectedComponentImageFilter<Labels, Labels>::New();
  components->SetInput(otsu->GetOutput());
  auto relabel = itk::RelabelComponentImageFilter<Labels, Labels>::New();
  relabel->SetInput(components->GetOutput());
  relabel->Update();
  text += "objects";
  for (const auto voxels : relabel->GetSizeOfObjectsInPixels())
    add(text, " %d", int(voxels));
  text += "\n";

  auto distance = itk::SignedMaurerDistanceMapImageFilter<Labels, Image>::New();
  distance->SetInput(otsu->GetOutput());
  distance->SetUseImageSpacing(true);
  distance->SquaredDistanceOff();
  distance->Update();
  describe(text, "distance", distance->GetOutput());

  return smooth->GetOutput();
}
