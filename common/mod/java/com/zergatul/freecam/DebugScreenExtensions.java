package com.zergatul.freecam;

import net.minecraft.client.gui.components.debug.DebugGroup;
import net.minecraft.client.gui.components.debug.DebugScreenDisplayer;
import net.minecraft.client.gui.components.debug.DebugScreenEntry;
import net.minecraft.resources.Identifier;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.chunk.LevelChunk;
import org.jspecify.annotations.NullMarked;
import org.jspecify.annotations.Nullable;

import java.util.function.BiConsumer;

@NullMarked
public class DebugScreenExtensions {

    private static final DebugGroup POSITION_GROUP = DebugGroup.Builder.titled("FreeCam Position").build();
    private static final DebugGroup LOOKING_AT_GROUP = DebugGroup.Builder.titled("FreeCam Looking At Block").build();

    private static final Identifier POSITION = Identifier.fromNamespaceAndPath("freecam", "position");
    private static final Identifier LOOKING_AT = Identifier.fromNamespaceAndPath("freecam", "looking_at");

    public static void register(BiConsumer<Identifier, DebugScreenEntry> registry) {
        registry.accept(POSITION, new FreeCamPositionDebugScreenEntry());
        registry.accept(LOOKING_AT, new FreeCamLookingAtBlockDebugScreenEntry());
    }

    private static class FreeCamPositionDebugScreenEntry implements DebugScreenEntry {
        @Override
        public void display(DebugScreenDisplayer displayer, @Nullable Level level, @Nullable LevelChunk chunk1, @Nullable LevelChunk chunk2) {
            FreeCam.INSTANCE.onShowPosition(displayer, POSITION_GROUP);
        }
    }

    private static class FreeCamLookingAtBlockDebugScreenEntry implements DebugScreenEntry {
        @Override
        public void display(DebugScreenDisplayer displayer, @Nullable Level level, @Nullable LevelChunk chunk1, @Nullable LevelChunk chunk2) {
            FreeCam.INSTANCE.onShowLookingAtBlock(displayer, LOOKING_AT_GROUP);
        }
    }
}