package com.zergatul.freecam;

import com.zergatul.freecam.ui.FreeCamSettingsScreen;
import net.minecraft.ChatFormatting;
import net.minecraft.client.*;
import net.minecraft.client.gui.components.debug.DebugGroup;
import net.minecraft.client.gui.components.debug.DebugScreenDisplayer;
import net.minecraft.client.player.ClientInput;
import net.minecraft.core.BlockPos;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.network.chat.Component;
import net.minecraft.util.Util;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.entity.player.Input;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.level.block.state.properties.Property;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.HitResult;
import net.minecraft.world.phys.Vec2;
import net.minecraft.world.phys.Vec3;
import org.joml.Quaternionf;
import org.joml.Vector3f;

import java.util.*;
import java.util.concurrent.TimeUnit;

public class FreeCam {

    public static final FreeCam INSTANCE = new FreeCam();

    private final static int REMEMBER_STATE_DELAY_MS = 400;

    private final Minecraft mc = Minecraft.getInstance();
    private final Quaternionf rotation = new Quaternionf(0.0F, 0.0F, 0.0F, 1.0F);
    private final Vector3f forwards = new Vector3f(0.0F, 0.0F, 1.0F);
    private final Vector3f up = new Vector3f(0.0F, 1.0F, 0.0F);
    private final Vector3f left = new Vector3f(1.0F, 0.0F, 0.0F);
    private final FreeCamConfig config = ConfigRepository.INSTANCE.load();
    private boolean active;
    private CameraType oldCameraType;
    private ClientInput playerInput;
    private ClientInput freeCamInput;
    private double x, y, z;
    private float yRot, xRot;
    private double forwardVelocity;
    private double leftVelocity;
    private double upVelocity;
    private long lastTime;
    private boolean freeCamHitResultPicking;
    private boolean cameraLock;
    private boolean eyeLock;
    private boolean followCamera;
    private double followDeltaX, followDeltaY, followDeltaZ;
    private boolean picking;
    private long dontMoveFreeCamBefore;
    private int openSettingsScreenTicks = -1;
    private boolean renderingPlayerInInventory;

    private FreeCam() {}

    public boolean isActive() {
        return active;
    }

    public double getX() {
        return x;
    }

    public double getY() {
        return y;
    }

    public double getZ() {
        return z;
    }

    public float getXRot() {
        return xRot;
    }

    public float getYRot() {
        return yRot;
    }

    public Vec3 getPos() {
        return new Vec3(x, y, z);
    }

    public BlockPos getBlockPos() {
        return new BlockPos((int) x, (int) y, (int) z);
    }

    public FreeCamConfig getConfig() {
        return config;
    }

    public void toggle() {
        if (active) {
            disable();
        } else {
            enable();
        }
    }

    public void toggleCameraLock() {
        assert mc.player != null;

        if (active && !followCamera) {
            cameraLock = !cameraLock;
            if (cameraLock) {
                mc.player.input = playerInput;
            } else {
                mc.player.input = freeCamInput;
            }
        }
    }

    public void toggleEyeLock() {
        if (active && !followCamera) {
            eyeLock = !eyeLock;
        }
    }

    public void toggleFollowCamera() {
        assert mc.player != null;

        if (active) {
            followCamera = !followCamera;
            if (followCamera) {
                mc.player.input = playerInput;
                cameraLock = false;
                eyeLock = false;

                Entity entity = mc.getCameraEntity();
                if (entity == null) {
                    return;
                }

                Vec3 pos = entity.getEyePosition();
                followDeltaX = x - pos.x;
                followDeltaY = y - pos.y;
                followDeltaZ = z - pos.z;
            } else {
                mc.player.input = freeCamInput;
            }
        }
    }

    public void enable() {
        if (active) {
            return;
        }

        Entity entity = mc.getCameraEntity();
        if (mc.player == null || entity == null) {
            return;
        }

        active = true;
        cameraLock = false;
        eyeLock = false;
        followCamera = false;
        playerInput = mc.player.input;
        mc.player.input = freeCamInput = createFreeCamInput(playerInput);
        switchCameraType(CameraType.THIRD_PERSON_BACK);

        if (config.rememberInputState) {
            dontMoveFreeCamBefore = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(REMEMBER_STATE_DELAY_MS);
        }

        float partialTicks = mc.getDeltaTracker().getGameTimeDeltaPartialTick(true);
        Vec3 pos = entity.getEyePosition(partialTicks);
        x = pos.x;
        y = pos.y;
        z = pos.z;
        yRot = entity.getViewYRot(partialTicks);
        xRot = entity.getViewXRot(partialTicks);

        calculateVectors();

        double distance = -2;
        x += (double)this.forwards.x() * distance;
        y += (double)this.forwards.y() * distance;
        z += (double)this.forwards.z() * distance;

        forwardVelocity = 0;
        leftVelocity = 0;
        upVelocity = 0;
        lastTime = 0;
    }

    public void disable() {
        if (!active) {
            return;
        }

        assert mc.player != null;

        active = false;
        mc.options.setCameraType(oldCameraType);
        mc.player.input = playerInput;
        switchCameraType(oldCameraType);
    }

    public void onHandleKeyBindings() {
        if (mc.player == null) {
            return;
        }
        if (mc.gui.screen() != null) {
            return;
        }
        while (KeyBindings.toggleFreeCam.consumeClick()) {
            toggle();
        }
        while (KeyBindings.toggleCameraLock.consumeClick()) {
            toggleCameraLock();
        }
        while (KeyBindings.toggleEyeLock.consumeClick()) {
            toggleEyeLock();
        }
        while (KeyBindings.toggleFollowCam.consumeClick()) {
            toggleFollowCamera();
        }
    }

    public boolean onPlayerTurn(double yRot, double xRot) {
        if (active && !cameraLock && !followCamera) {
            if (!eyeLock) {
                this.xRot += (float) xRot * 0.15F;
                this.yRot += (float) yRot * 0.15F;
                this.xRot = Math.clamp(this.xRot, -90, 90);
                calculateVectors();
            }
            return false;
        } else {
            return true;
        }
    }

    public boolean onRenderCrosshairModifyIsFirstPerson(boolean value) {
        if (active) {
            return !cameraLock && !eyeLock && !followCamera && config.target;
        } else {
            return value;
        }
    }

    public boolean onRenderItemInHandIsFirstPerson(boolean isFirstPerson) {
        if (active && config.renderHands && !cameraLock && !eyeLock && !followCamera) {
            return true;
        } else {
            return isFirstPerson;
        }
    }

    public boolean onClientChat(String message) {
        if (message == null || !message.trim().toLowerCase(Locale.ROOT).startsWith(".freecam")) {
            return false;
        }

        mc.gui.hud.getChat().addRecentChat(message);

        openSettingsScreenTicks = 4;
        return true;
    }

    public boolean shouldShowMyName() {
        return active && config.showMyName && !renderingPlayerInInventory;
    }

    public void onBeforeRenderPlayerInInventory() {
        renderingPlayerInInventory = true;
    }

    public void onAfterRenderPlayerInInventory() {
        renderingPlayerInInventory = false;
    }

    public void onRenderTickStart() {
        if (!active) {
            return;
        }

        if (lastTime == 0) {
            lastTime = System.nanoTime();
            return;
        }

        long currTime = System.nanoTime();
        float frameTime = (currTime - lastTime) / 1e9f;
        DeltaTracker delta = mc.getDeltaTracker();
        lastTime = currTime;

        if (followCamera) {
            Entity entity = mc.getCameraEntity();
            if (entity != null) {
                Vec3 pos = entity.getEyePosition(delta.getGameTimeDeltaPartialTick(true));
                x = pos.x + followDeltaX;
                y = pos.y + followDeltaY;
                z = pos.z + followDeltaZ;
            }
        } else {
            ClientInput input = playerInput;
            boolean handleKeys = !cameraLock && (!config.rememberInputState || dontMoveFreeCamBefore < currTime);
            float forwardImpulse = handleKeys ? (input.keyPresses.forward() ? 1 : 0) + (input.keyPresses.backward() ? -1 : 0) : 0;
            float leftImpulse = handleKeys ? (input.keyPresses.left() ? 1 : 0) + (input.keyPresses.right() ? -1 : 0) : 0;
            float upImpulse = handleKeys ? ((input.keyPresses.jump() ? 1 : 0) + (input.keyPresses.shift() ? -1 : 0)) : 0;
            double slowdown = Math.pow(config.slowdownFactor, frameTime);
            forwardVelocity = combineMovement(forwardVelocity, forwardImpulse, frameTime, config.acceleration, slowdown);
            leftVelocity = combineMovement(leftVelocity, leftImpulse, frameTime, config.acceleration, slowdown);
            upVelocity = combineMovement(upVelocity, upImpulse, frameTime, config.acceleration, slowdown);

            double dx = (double) this.forwards.x() * forwardVelocity + (double) this.left.x() * leftVelocity;
            double dy = (double) this.forwards.y() * forwardVelocity + upVelocity + (double) this.left.y() * leftVelocity;
            double dz = (double) this.forwards.z() * forwardVelocity + (double) this.left.z() * leftVelocity;
            dx *= frameTime;
            dy *= frameTime;
            dz *= frameTime;
            double speed = new Vec3(dx, dy, dz).length() / frameTime;
            if (speed > config.maxSpeed) {
                double factor = config.maxSpeed / speed;
                forwardVelocity *= factor;
                leftVelocity *= factor;
                upVelocity *= factor;
                dx *= factor;
                dy *= factor;
                dz *= factor;
            }

            x += dx;
            y += dy;
            z += dz;
        }

        applyEyeLock(delta.getGameTimeDeltaPartialTick(true));
    }

    public void onClientTickStart() {
        if (active) {
            disableKey(mc.options.keyTogglePerspective);

            if (mc.player != null && mc.player.input != playerInput) {
                // don't tick here, since vanilla code will run tick during LocalPlayer.aiStep
                playerInput.tick();
            }
        }

        if (openSettingsScreenTicks > 0 && --openSettingsScreenTicks == 0) {
            openSettingsScreenTicks = -1;
            mc.gui.setScreen(new FreeCamSettingsScreen());
        }
    }

    public void onLevelChange() {
        disable();
    }

    public boolean shouldOverrideCameraEntityPosition(Entity entity) {
        if (active && !cameraLock && !eyeLock && !followCamera && config.target) {
            return entity == mc.getCameraEntity() && picking || freeCamHitResultPicking;
        } else {
            return false;
        }
    }

    public void onShowPosition(DebugScreenDisplayer displayer, DebugGroup group) {
        if (active && mc.level != null) {
            displayer.addFactToGroup(
                    group,
                    "XYZ",
                    fact -> fact
                            .formattedValue("%.3f", x)
                            .text(" / ")
                            .formattedValue("%.5f", y)
                            .text(" / ")
                            .formattedValue("%.3f", z));
        }
    }

    public void onShowLookingAtBlock(DebugScreenDisplayer displayer, DebugGroup group) {
        if (!active || mc.level == null || mc.player == null) {
            return;
        }
        if (cameraLock || eyeLock || followCamera) {
            return;
        }
        if (!config.target) {
            return;
        }

        // TODO: remove and just use free cam target as normal?
        freeCamHitResultPicking = true;
        try {
            HitResult hit = mc.player.pick(20.0D, 0.0F, false);
            if (hit.getType() == HitResult.Type.BLOCK) {
                BlockPos pos = ((BlockHitResult)hit).getBlockPos();
                BlockState state = mc.level.getBlockState(pos);

                displayer.addFactToGroup(
                        group,
                        "Coordinates",
                        fact -> fact
                                .value(pos.getX())
                                .text(", ")
                                .value(pos.getY())
                                .text(", ")
                                .value(pos.getZ()));
                displayer.addFactToGroup(
                        group,
                        "Type",
                        fact -> fact
                                .value(state.typeHolder().getRegisteredName()));
                state.getValues().forEach(entry -> displayer.addFactToGroup(group, entry.property().getName(), fact -> {
                    if (Boolean.TRUE.equals(entry.value())) {
                        fact.text(Component.literal("true").withColor(-16711936));
                    } else if (Boolean.FALSE.equals(entry.value())) {
                        fact.text(Component.literal("false").withColor(-65536));
                    } else {
                        fact.value(entry.valueName());
                    }
                }));
            }
        } finally {
            freeCamHitResultPicking = false;
        }
    }

    public void onBeforePick() {
        picking = true;
    }

    public void onAfterPick() {
        picking = false;
    }

    private ClientInput createFreeCamInput(ClientInput playerInput) {
        if (config.rememberInputState) {
            return new FreeCamInput(new Input(
                    playerInput.keyPresses.forward(),
                    playerInput.keyPresses.backward(),
                    playerInput.keyPresses.left(),
                    playerInput.keyPresses.right(),
                    playerInput.keyPresses.jump(),
                    playerInput.keyPresses.shift(),
                    playerInput.keyPresses.sprint()));
        } else {
            return new ClientInput();
        }
    }

    private void applyEyeLock(float partialTicks) {
        if (!eyeLock) {
            return;
        }

        Entity entity = mc.getCameraEntity();
        if (entity == null) {
            return;
        }

        Vec3 pos = entity.getEyePosition(partialTicks);
        double dx = x - pos.x;
        double dy = y - pos.y;
        double dz = z - pos.z;
        this.xRot = (float) (Math.atan2(dy, Math.sqrt(dx * dx + dz * dz)) / Math.PI * 180);
        this.yRot = (float) (Math.atan2(dz, dx) / Math.PI * 180 + 90);
        this.xRot = Math.clamp(this.xRot, -90, 90);
        calculateVectors();
    }

    private void calculateVectors() {
        rotation.rotationYXZ(-yRot * ((float)Math.PI / 180F), (config.spectatorMovement ? 0 : xRot) * ((float)Math.PI / 180F), 0.0F);
        forwards.set(0.0F, 0.0F, 1.0F).rotate(rotation);
        up.set(0.0F, 1.0F, 0.0F).rotate(rotation);
        left.set(1.0F, 0.0F, 0.0F).rotate(rotation);
    }

    private double combineMovement(double velocity, double impulse, double frameTime, double acceleration, double slowdown) {
        if (impulse != 0) {
            if (impulse > 0 && velocity < 0) {
                velocity = 0;
            }
            if (impulse < 0 && velocity > 0) {
                velocity = 0;
            }
            velocity += acceleration * impulse * frameTime;
        } else {
            velocity *= slowdown;
        }
        return velocity;
    }

    private String getPropertyValueString(Property.Value<?> value) {
        Property<?> property = value.property();
        Object comparable = value.value();
        String s = Util.getPropertyName(property, comparable);
        if (Boolean.TRUE.equals(comparable)) {
            s = ChatFormatting.GREEN + s;
        } else if (Boolean.FALSE.equals(comparable)) {
            s = ChatFormatting.RED + s;
        }

        return property.getName() + ": " + s;
    }

    private void switchCameraType(CameraType type) {
        oldCameraType = mc.options.getCameraType();
        mc.options.setCameraType(type);
        if (oldCameraType.isFirstPerson() != mc.options.getCameraType().isFirstPerson()) {
            mc.gameRenderer.checkEntityPostEffect(mc.options.getCameraType().isFirstPerson() ? mc.getCameraEntity() : null);
        }
    }

    private void disableKey(KeyMapping key) {
        while (key.consumeClick()) {}
        key.setDown(false);
    }

    private static class FreeCamInput extends ClientInput {

        public FreeCamInput(Input input) {
            this.keyPresses = input;
            this.moveVector = new Vec2(
                    calcImpulse(input.left(), input.right()),
                    calcImpulse(input.forward(), input.backward())).normalized();
        }

        private static float calcImpulse(boolean b1, boolean b2) {
            if (b1 == b2) {
                return 0.0F;
            } else {
                return b1 ? 1.0F : -1.0F;
            }
        }
    }
}