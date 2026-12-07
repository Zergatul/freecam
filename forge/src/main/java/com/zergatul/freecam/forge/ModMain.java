package com.zergatul.freecam.forge;

import com.zergatul.freecam.*;
import com.zergatul.freecam.ui.FreeCamSettingsScreen;
import net.minecraft.client.core.registries.BuiltInClientRegistries;
import net.minecraft.client.gui.components.debug.DebugScreenEntry;
import net.minecraft.core.MappedRegistry;
import net.minecraft.core.Registry;
import net.minecraftforge.client.ConfigScreenHandler;
import net.minecraftforge.client.event.RegisterKeyMappingsEvent;
import net.minecraftforge.event.TickEvent;
import net.minecraftforge.eventbus.api.bus.BusGroup;
import net.minecraftforge.fml.common.Mod;
import net.minecraftforge.fml.event.lifecycle.FMLCommonSetupEvent;
import net.minecraftforge.fml.javafmlmod.FMLJavaModLoadingContext;

@SuppressWarnings("unused")
@Mod("zergatulfreecam")
public class ModMain {

    public ModMain(FMLJavaModLoadingContext context) {
        BusGroup modBusGroup = context.getModBusGroup();

        FMLCommonSetupEvent.getBus(modBusGroup).addListener(this::setup);
        RegisterKeyMappingsEvent.BUS.addListener(this::setupKeybindings);

        context.registerExtensionPoint(
                ConfigScreenHandler.ConfigScreenFactory.class,
                () -> new ConfigScreenHandler.ConfigScreenFactory(FreeCamSettingsScreen::new));
    }

    private void setup(final FMLCommonSetupEvent event) {
        TickEvent.ClientTickEvent.Pre.BUS.addListener(_ -> FreeCam.INSTANCE.onClientTickStart());

        event.enqueueWork(() -> {
            MappedRegistry<DebugScreenEntry> registry = (MappedRegistry<DebugScreenEntry>) BuiltInClientRegistries.DEBUG_SCREEN_ENTRY;
            registry.unfreeze();
            try {
                DebugScreenExtensions.register((id, entry) -> Registry.register(registry, id, entry));
            } finally {
                registry.freeze();
            }
        });
    }

    private void setupKeybindings(final RegisterKeyMappingsEvent event) {
        event.register(KeyBindings.toggleFreeCam);
        event.register(KeyBindings.toggleCameraLock);
        event.register(KeyBindings.toggleEyeLock);
        event.register(KeyBindings.toggleFollowCam);
    }
}