package com.zergatul.freecam.neoforge;

import com.zergatul.freecam.*;
import com.zergatul.freecam.ui.FreeCamSettingsScreen;
import net.minecraft.client.core.registries.BuiltInClientRegistries;
import net.minecraft.client.core.registries.ClientRegistries;
import net.minecraft.core.Registry;
import net.neoforged.bus.api.SubscribeEvent;
import net.neoforged.neoforge.client.event.ClientTickEvent;
import net.neoforged.neoforge.client.event.RegisterKeyMappingsEvent;
import net.neoforged.bus.api.IEventBus;
import net.neoforged.fml.ModContainer;
import net.neoforged.fml.common.Mod;
import net.neoforged.neoforge.client.gui.IConfigScreenFactory;
import net.neoforged.neoforge.common.NeoForge;
import net.neoforged.neoforge.registries.RegisterEvent;

@SuppressWarnings("unused")
@Mod("zergatulfreecam")
public class ModMain {

    public ModMain(IEventBus bus, ModContainer container) {
        bus.addListener(this::onRegister);
        bus.addListener(this::onRegisterKeybindings);

        NeoForge.EVENT_BUS.register(new Events());

        container.registerExtensionPoint(
                IConfigScreenFactory.class,
                (cont, screen) -> new FreeCamSettingsScreen(screen));
    }

    private void onRegister(RegisterEvent event) {
        event.register(
                ClientRegistries.DEBUG_SCREEN_ENTRY,
                helper -> DebugScreenExtensions.register(helper::register));
    }

    private void onRegisterKeybindings(final RegisterKeyMappingsEvent event) {
        event.register(KeyBindings.toggleFreeCam);
        event.register(KeyBindings.toggleCameraLock);
        event.register(KeyBindings.toggleEyeLock);
        event.register(KeyBindings.toggleFollowCam);
    }

    private static class Events {

        @SubscribeEvent
        public void onPreClientTick(ClientTickEvent.Pre event) {
            FreeCam.INSTANCE.onClientTickStart();
        }
    }
}