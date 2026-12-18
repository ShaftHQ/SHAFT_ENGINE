package com.shaft.gui.element;

import com.shaft.gui.ocr.OcrTarget;
import com.shaft.sikulix.SikuliDriver;
import org.mockito.MockedConstruction;
import org.mockito.Mockito;
import org.sikuli.script.App;
import org.testng.Assert;
import org.testng.annotations.Test;

public class SikuliOcrActionsContractTest {
    @Test
    public void desktopActionsExposeOcrClickDoubleClickAndHover() throws Exception {
        Assert.assertNotNull(SikuliActions.class.getMethod("click", OcrTarget.class));
        Assert.assertNotNull(SikuliActions.class.getMethod("doubleClick", OcrTarget.class));
        Assert.assertNotNull(SikuliActions.class.getMethod("hover", OcrTarget.class));
    }

    @Test
    public void sikuliDriverWrapsAndClosesConstructedDesktopApp() {
        try (MockedConstruction<App> apps = Mockito.mockConstruction(App.class, (mockApp, context) ->
                Mockito.when(mockApp.getName()).thenReturn("Calculator"));
             MockedConstruction<SikuliActions> actions = Mockito.mockConstruction(SikuliActions.class)) {
            SikuliDriver direct = new SikuliDriver("Calculator");
            Assert.assertSame(direct.getDriver(), apps.constructed().getFirst());
            Assert.assertSame(direct.element(), actions.constructed().getFirst());
            direct.quit();

            SikuliDriver factory = SikuliDriver.getInstance("Calculator");
            Assert.assertNotNull(factory.getDriver());
            factory.quit();

            Mockito.verify(apps.constructed().getFirst()).focus();
            Mockito.verify(apps.constructed().getFirst()).close();
        }
    }
}
