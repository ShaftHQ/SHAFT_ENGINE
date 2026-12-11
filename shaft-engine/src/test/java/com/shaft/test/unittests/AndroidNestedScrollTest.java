package com.shaft.test.unittests;

import com.shaft.gui.element.internal.AndroidNestedScroll;

import org.openqa.selenium.Rectangle;
import org.openqa.selenium.WebElement;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.util.List;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

public class AndroidNestedScrollTest {

    @Test
    public void inspectFlagsInvertedBoundsAsClipped() {
        WebElement element = mock(WebElement.class);
        when(element.isDisplayed()).thenReturn(false);
        // Selenium Rectangle(x, y, height, width): negative height => inverted clip.
        when(element.getRect()).thenReturn(new Rectangle(40, 2200, -80, 200));

        AndroidNestedScroll.TargetPresence presence = AndroidNestedScroll.inspect(element);

        Assert.assertTrue(presence.invertedOrEmpty());
        Assert.assertTrue(presence.clippedOutOfView());
        Assert.assertTrue(presence.diagnosis().contains("inverted / non-displayed bounds"));
        Assert.assertTrue(presence.diagnosis().contains("displayed=false"));
    }

    @Test
    public void pickScrollablePrefersNestedScrollResourceId() {
        WebElement large = scrollable("com.app:id/otherScroll", 10, 100, 900, 800, true);
        WebElement nested = scrollable("com.app:id/nestedScrollView", 20, 200, 400, 300, true);

        WebElement picked = AndroidNestedScroll.pickScrollable(List.of(large, nested), 1080, 2400);

        Assert.assertSame(picked, nested);
    }

    @Test
    public void pickScrollableFallsBackToLargestDisplayedArea() {
        WebElement small = scrollable("com.app:id/a", 10, 100, 100, 100, true);
        WebElement large = scrollable("com.app:id/b", 10, 100, 900, 800, true);
        WebElement hidden = scrollable("com.app:id/nestedScrollView", 10, 100, 900, 800, false);

        WebElement picked = AndroidNestedScroll.pickScrollable(List.of(small, large, hidden), 1080, 2400);

        Assert.assertSame(picked, large);
    }

    @Test
    public void pickScrollableReturnsNullWhenNothingUsable() {
        WebElement inverted = mock(WebElement.class);
        when(inverted.isDisplayed()).thenReturn(true);
        when(inverted.getRect()).thenReturn(new Rectangle(10, 10, -5, 20));
        when(inverted.getDomAttribute("resource-id")).thenReturn("com.app:id/nestedScrollView");

        Assert.assertNull(AndroidNestedScroll.pickScrollable(List.of(inverted), 1080, 2400));
        Assert.assertNull(AndroidNestedScroll.pickScrollable(List.of(), 1080, 2400));
        Assert.assertNull(AndroidNestedScroll.pickScrollable(null, 1080, 2400));
    }

    @Test
    public void looksLikeNestedScrollMatchesResourceIdFragment() {
        Assert.assertTrue(AndroidNestedScroll.looksLikeNestedScroll("pkg:id/nestedScrollView"));
        Assert.assertTrue(AndroidNestedScroll.looksLikeNestedScroll("NESTEDSCROLL_HOST"));
        Assert.assertFalse(AndroidNestedScroll.looksLikeNestedScroll("pkg:id/recyclerView"));
        Assert.assertFalse(AndroidNestedScroll.looksLikeNestedScroll(""));
        Assert.assertFalse(AndroidNestedScroll.looksLikeNestedScroll(null));
    }


    @Test
    public void diagnosisIsNullWhenTargetLooksFine() {
        AndroidNestedScroll.TargetPresence presence =
                new AndroidNestedScroll.TargetPresence(true, 10, 20, 100, 50);
        Assert.assertFalse(presence.clippedOutOfView());
        Assert.assertNull(presence.diagnosis());
    }

    @Test
    public void inspectTreatsDisplayAndRectFailuresAsClipped() {
        WebElement displayFails = mock(WebElement.class);
        when(displayFails.isDisplayed()).thenThrow(new RuntimeException("stale"));
        when(displayFails.getRect()).thenReturn(new Rectangle(1, 2, 3, 4));
        AndroidNestedScroll.TargetPresence fromDisplay = AndroidNestedScroll.inspect(displayFails);
        Assert.assertFalse(fromDisplay.displayed());
        Assert.assertEquals(fromDisplay.width(), 4);

        WebElement rectFails = mock(WebElement.class);
        when(rectFails.isDisplayed()).thenReturn(true);
        when(rectFails.getRect()).thenThrow(new RuntimeException("gone"));
        AndroidNestedScroll.TargetPresence fromRect = AndroidNestedScroll.inspect(rectFails);
        Assert.assertTrue(fromRect.invertedOrEmpty());
        Assert.assertTrue(fromRect.diagnosis().contains("inverted / non-displayed"));
    }

    @Test
    public void resourceIdFallsBackWhenDomAttributeBlankOrThrows() {
        WebElement blankDom = mock(WebElement.class);
        when(blankDom.getDomAttribute("resource-id")).thenReturn("  ");
        when(blankDom.getAttribute("resource-id")).thenReturn("app:id/fromAttribute");
        Assert.assertEquals(AndroidNestedScroll.resourceId(blankDom), "app:id/fromAttribute");

        WebElement nullAttr = mock(WebElement.class);
        when(nullAttr.getDomAttribute("resource-id")).thenThrow(new RuntimeException("dom"));
        when(nullAttr.getAttribute("resource-id")).thenReturn(null);
        Assert.assertEquals(AndroidNestedScroll.resourceId(nullAttr), "");

        WebElement bothFail = mock(WebElement.class);
        when(bothFail.getDomAttribute("resource-id")).thenThrow(new RuntimeException("dom"));
        when(bothFail.getAttribute("resource-id")).thenThrow(new RuntimeException("attr"));
        Assert.assertEquals(AndroidNestedScroll.resourceId(bothFail), "");
    }

    @Test
    public void pickScrollableSkipsCandidatesFullyOutsideScreen() {
        WebElement outside = scrollable("app:id/nestedScrollView", 2000, 3000, 100, 100, true);
        Assert.assertNull(AndroidNestedScroll.pickScrollable(List.of(outside), 1080, 2400));
    }

    @Test
    public void hasViewportMovedDetectsLowerRowProgressWhenStickyRowZeroStaysClamped() {
        String before = "<hierarchy>"
                + "<node text=\"Sticky Header\" bounds=\"[0,955][1080,1055]\"/>"
                + "<node resource-id=\"row_1\" bounds=\"[0,1230][1080,1380]\"/>"
                + "</hierarchy>";
        String after = "<hierarchy>"
                + "<node text=\"Sticky Header\" bounds=\"[0,955][1080,1055]\"/>"
                + "<node resource-id=\"row_1\" bounds=\"[0,1042][1080,1192]\"/>"
                + "</hierarchy>";
        Assert.assertTrue(AndroidNestedScroll.hasViewportMoved(before, after, 80));
        Assert.assertFalse(AndroidNestedScroll.hasViewportMoved(before, before, 80));
    }

    @Test
    public void hasViewportMovedTracksRepeatedRowResourceIdsWithoutCollapsingOntoStickyRowZero() {
        String before = "<hierarchy>"
                + "<node resource-id=\"service_row\" bounds=\"[0,955][1080,1055]\"/>"
                + "<node resource-id=\"service_row\" bounds=\"[0,1230][1080,1380]\"/>"
                + "</hierarchy>";
        String after = "<hierarchy>"
                + "<node resource-id=\"service_row\" bounds=\"[0,955][1080,1055]\"/>"
                + "<node resource-id=\"service_row\" bounds=\"[0,1042][1080,1192]\"/>"
                + "</hierarchy>";
        Assert.assertTrue(AndroidNestedScroll.hasViewportMoved(before, after, 80));
    }

    @Test
    public void resolveResourceIdRecoversBareComposeTagFromPageSourceBounds() {
        WebElement composeNode = mock(WebElement.class);
        when(composeNode.getDomAttribute("resource-id")).thenReturn(null);
        when(composeNode.getAttribute("resource-id")).thenReturn(null);
        when(composeNode.getRect()).thenReturn(new Rectangle(40, 600, 120, 1000));
        String xml = "<hierarchy><android.view.View resource-id=\"dashboard_main_serviceRow\" bounds=\"[40,600][1040,720]\"/></hierarchy>";
        Assert.assertEquals(AndroidNestedScroll.resolveResourceId(composeNode, xml), "dashboard_main_serviceRow");
        Assert.assertEquals(AndroidNestedScroll.resolveResourceId(null, xml), "");
        Assert.assertTrue(AndroidNestedScroll.hasViewportMoved(null, xml, 80));
        Assert.assertTrue(AndroidNestedScroll.hasViewportMoved("<hierarchy><node a=\"1\"/></hierarchy>", xml, 80));

        WebElement noMatchBounds = mock(WebElement.class);
        when(noMatchBounds.getRect()).thenReturn(new Rectangle(500, 900, 120, 100));
        Assert.assertEquals(AndroidNestedScroll.resolveResourceId(noMatchBounds, xml), "");

        WebElement zeroRect = mock(WebElement.class);
        when(zeroRect.getRect()).thenReturn(new Rectangle(40, 600, 0, 0));
        Assert.assertEquals(AndroidNestedScroll.resolveResourceId(zeroRect, xml), "");

        String smallBefore = "<hierarchy><node content-desc=\"Item A\" bounds=\"[0,400][1080,500]\"/></hierarchy>";
        String smallAfter = "<hierarchy><node content-desc=\"Item A\" bounds=\"[0,420][1080,520]\"/></hierarchy>";
        Assert.assertFalse(AndroidNestedScroll.hasViewportMoved(smallBefore, smallAfter, 80));

        String badBounds = "<hierarchy><node text=\"Huge\" bounds=\"[0,0][999999999999,50]\"/>"
                + "<node text=\"ZeroHeight\" bounds=\"[0,50][100,50]\"/></hierarchy>";
        Assert.assertTrue(AndroidNestedScroll.extractVisibleRowTops(badBounds).isEmpty());
    }

    @Test
    public void hasViewportMovedDetectsRowTextChangeWithSharedResourceIdAndHorizontalShift() {
        String sharedBefore = "<hierarchy>"
                + "<node resource-id=\"android:id/text1\" text=\"Abbaye de Belloc\" bounds=\"[0,290][540,434]\"/>"
                + "<node resource-id=\"android:id/text1\" text=\"Abertam\" bounds=\"[0,434][540,578]\"/>"
                + "</hierarchy>";
        String sharedAfter = "<hierarchy>"
                + "<node resource-id=\"android:id/text1\" text=\"Blue\" bounds=\"[0,290][540,434]\"/>"
                + "<node resource-id=\"android:id/text1\" text=\"Brick\" bounds=\"[0,434][540,578]\"/>"
                + "</hierarchy>";
        Assert.assertTrue(AndroidNestedScroll.hasViewportMoved(sharedBefore, sharedAfter, 80));

        String horizBefore = "<hierarchy><node text=\"TAB 1\" bounds=\"[0,278][220,425]\"/></hierarchy>";
        String horizAfter = "<hierarchy><node text=\"TAB 1\" bounds=\"[-320,278][-100,425]\"/></hierarchy>";
        Assert.assertTrue(AndroidNestedScroll.hasViewportMoved(horizBefore, horizAfter, 80));

        String horizSmallShift = "<hierarchy><node text=\"TAB 1\" bounds=\"[-20,278][200,425]\"/></hierarchy>";
        Assert.assertFalse(AndroidNestedScroll.hasViewportMoved(horizBefore, horizSmallShift, 80));

        String descBefore = "<hierarchy>"
                + "<node resource-id=\"id/icon\" content-desc=\"Settings\" bounds=\"[0,100][100,200]\"/>"
                + "<node resource-id=\"id/divider\" bounds=\"[0,200][1080,202]\"/>"
                + "</hierarchy>";
        String descAfter = "<hierarchy>"
                + "<node resource-id=\"id/icon\" content-desc=\"Profile\" bounds=\"[0,100][100,200]\"/>"
                + "<node resource-id=\"id/divider\" bounds=\"[0,200][1080,202]\"/>"
                + "</hierarchy>";
        Assert.assertTrue(AndroidNestedScroll.hasViewportMoved(descBefore, descAfter, 80));
        Assert.assertEquals(AndroidNestedScroll.extractVisibleRowTops(descBefore).get("id/icon|Settings"), Integer.valueOf(100));
    }

    private static WebElement scrollable(String resourceId, int x, int y, int width, int height, boolean displayed) {
        WebElement element = mock(WebElement.class);
        when(element.isDisplayed()).thenReturn(displayed);
        when(element.getRect()).thenReturn(new Rectangle(x, y, height, width));
        when(element.getDomAttribute("resource-id")).thenReturn(resourceId);
        when(element.getAttribute("resource-id")).thenReturn(resourceId);
        return element;
    }
}
