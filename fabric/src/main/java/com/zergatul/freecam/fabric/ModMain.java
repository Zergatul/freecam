package com.zergatul.freecam.fabric;

import com.zergatul.freecam.*;
import net.fabricmc.api.ClientModInitializer;
import net.fabricmc.fabric.api.client.event.lifecycle.v1.ClientTickEvents;
import net.fabricmc.fabric.api.client.keymapping.v1.KeyMappingHelper;
import net.minecraft.client.core.registries.BuiltInClientRegistries;
import net.minecraft.core.Registry;

public class ModMain implements ClientModInitializer {

    @Override
    public void onInitializeClient() {
        KeyMappingHelper.registerKeyMapping(KeyBindings.toggleFreeCam);
        KeyMappingHelper.registerKeyMapping(KeyBindings.toggleCameraLock);
        KeyMappingHelper.registerKeyMapping(KeyBindings.toggleEyeLock);
        KeyMappingHelper.registerKeyMapping(KeyBindings.toggleFollowCam);

        DebugScreenExtensions.register((id, entry) -> Registry.register(BuiltInClientRegistries.DEBUG_SCREEN_ENTRY, id, entry));

        ClientTickEvents.START_CLIENT_TICK.register(_ -> FreeCam.INSTANCE.onClientTickStart());
    }
}