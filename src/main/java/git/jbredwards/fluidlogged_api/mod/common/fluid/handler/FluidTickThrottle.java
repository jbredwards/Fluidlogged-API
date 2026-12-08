/*
 * Copyright (C) <2025 to Present> <jbredwards>
 *
 * All rights are reserved, except where explicitly granted by the original
 * copyright holder or where explicitly granted by the Mod Permissions License as
 * published by Jbredwards, either version 1 of the License, or (at your option)
 * any later version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT ANY
 * WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A
 * PARTICULAR PURPOSE.
 *
 * See the Mod Permissions License for more details
 * <https://www.github.com/jbredwards/mod-permissions-license>.
 */

package git.jbredwards.fluidlogged_api.mod.common.fluid.handler;

import git.jbredwards.fluidlogged_api.mod.common.config.FluidloggedAPIConfig;
import it.unimi.dsi.fastutil.ints.Int2ObjectMap;
import it.unimi.dsi.fastutil.ints.Int2ObjectOpenHashMap;
import net.minecraft.block.Block;
import net.minecraft.entity.player.EntityPlayer;
import net.minecraft.util.math.BlockPos;
import net.minecraft.world.World;

import javax.annotation.Nonnull;
import javax.annotation.Nullable;
import java.util.Arrays;
import java.util.Random;

/**
 * Postpones fluid ticks far away from players while chunks are being generated faster than the configured rate.
 * @author jbred
 *
 */
public final class FluidTickThrottle
{
    @Nonnull static final Int2ObjectMap<WorldState> STATES = new Int2ObjectOpenHashMap<>();

    static final class WorldState
    {
        @Nonnull long[] generated = new long[0];
        int next;
        long budgetTick = Long.MIN_VALUE;
        int budgetUsed;
        boolean deferring;
    }

    public static void onChunkGenerated(@Nonnull final World world) {
        if(world.isRemote || !FluidloggedAPIConfig.fluidTickThrottle) return;

        final int dimension = world.provider.getDimension();
        @Nullable WorldState state = STATES.get(dimension);
        if(state == null) STATES.put(dimension, state = new WorldState());

        final int size = FluidloggedAPIConfig.fluidTickThrottleChunks;
        if(state.generated.length != size) {
            state.generated = new long[size];
            state.next = 0;
            Arrays.fill(state.generated, Long.MIN_VALUE);
        }

        state.generated[state.next] = world.getTotalWorldTime();
        state.next = (state.next + 1) % size;
    }

    public static void onWorldUnload(@Nonnull final World world) {
        STATES.remove(world.provider.getDimension());
    }

    public static boolean shouldDefer(@Nonnull final World world, @Nonnull final BlockPos pos, @Nonnull final Block block, @Nonnull final Random rand) {
        if(world.isRemote || !FluidloggedAPIConfig.fluidTickThrottle) return false;

        @Nullable final WorldState state = STATES.get(world.provider.getDimension());
        if(state == null || state.deferring) return false;

        final long now = world.getTotalWorldTime();
        if(!isActive(state, now)) return false;

        if(state.budgetTick != now) {
            state.budgetTick = now;
            state.budgetUsed = 0;
        }

        if(state.budgetUsed < FluidloggedAPIConfig.fluidTickThrottleBudget) {
            state.budgetUsed++;
            return false;
        }

        if(isNearPlayer(world, pos, FluidloggedAPIConfig.fluidTickThrottleProtectRadius)) return false;

        final int delay = FluidloggedAPIConfig.fluidTickThrottleDelay;
        state.deferring = true;
        try { world.scheduleUpdate(pos, block, delay + rand.nextInt(delay)); }
        finally { state.deferring = false; }
        return true;
    }

    static boolean isActive(@Nonnull final WorldState state, final long now) {
        if(state.generated.length == 0) return false;

        final long oldest = state.generated[state.next];
        return oldest != Long.MIN_VALUE && now - oldest <= FluidloggedAPIConfig.fluidTickThrottleWindow;
    }

    static boolean isNearPlayer(@Nonnull final World world, @Nonnull final BlockPos pos, final int radius) {
        final double radiusSq = (double)radius * radius;
        for(@Nonnull final EntityPlayer player : world.playerEntities) {
            final double dx = player.posX - (pos.getX() + 0.5), dz = player.posZ - (pos.getZ() + 0.5);
            if(dx * dx + dz * dz <= radiusSq) return true;
        }

        return false;
    }
}
