package com.zergatul.freecam.mixins;

import com.zergatul.freecam.FreeCam;
import net.minecraft.client.player.LocalPlayer;
import net.minecraft.client.renderer.culling.Frustum;
import net.minecraft.client.renderer.extract.LevelExtractor;
import net.minecraft.world.level.block.state.BlockState;
import org.spongepowered.asm.mixin.Mixin;
import org.spongepowered.asm.mixin.injection.At;
import org.spongepowered.asm.mixin.injection.Inject;
import org.spongepowered.asm.mixin.injection.callback.CallbackInfoReturnable;

@Mixin(LevelExtractor.class)
public abstract class MixinLevelExtractor {

    @Inject(method = "getViewBlockingState", at = @At("HEAD"), cancellable = true)
    private static void onGetViewBlockingState(LocalPlayer player, Frustum frustum, CallbackInfoReturnable<BlockState> info) {
        if (FreeCam.INSTANCE.isActive()) {
            info.cancel();
        }
    }
}