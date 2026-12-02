using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Windows.Foundation;

namespace MatrixStudio.Gui;

internal sealed class ControlRow : Panel
{
    private const double Gap = 8;

    protected override Size MeasureOverride(Size availableSize)
    {
        foreach (UIElement child in Children)
            child.Measure(new Size(availableSize.Width, double.PositiveInfinity));
        return LayoutRows(availableSize.Width, arrange: false);
    }

    protected override Size ArrangeOverride(Size finalSize)
    {
        LayoutRows(finalSize.Width, arrange: true);
        return finalSize;
    }

    private Size LayoutRows(double availableWidth, bool arrange)
    {
        double widest = 0;
        double top = 0;
        for (int start = 0; start < Children.Count;)
        {
            int end = start;
            double width = 0;
            double height = 0;
            while (end < Children.Count)
            {
                var size = Children[end].DesiredSize;
                double nextWidth = width + (end == start ? 0 : Gap) + Math.Min(size.Width, availableWidth);
                if (end > start && nextWidth > availableWidth) break;
                width = nextWidth;
                height = Math.Max(height, size.Height);
                end++;
            }

            if (arrange)
            {
                double left = 0;
                for (int index = start; index < end; index++)
                {
                    var child = Children[index];
                    double childWidth = Math.Min(child.DesiredSize.Width, availableWidth);
                    child.Arrange(new Rect(left, top, childWidth, height));
                    left += childWidth + Gap;
                }
            }

            widest = Math.Max(widest, width);
            top += height;
            start = end;
            if (start < Children.Count) top += Gap;
        }
        return new Size(widest, top);
    }
}
